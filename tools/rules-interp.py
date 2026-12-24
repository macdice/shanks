#!/usr/bin/env python3
"""A small interpreter for pony-0.78.2.rules, to show that the file can be
read and run without Emacs Lisp.

Usage:
  tools/rules-interp.py pony-0.78.2.rules JUDGMENT ARG...   prove one goal
  tools/rules-interp.py pony-0.78.2.rules --table pony-0.78.2.goals

A goal's arguments are s-expressions (`iso`, `^`, `nil`).  The answer is
the list of outputs, or t/nil for a predicate, as Shanks prints them.

A goals file (pony-0.78.2.goals, written by tools/rules-table.el)
lists goals with Shanks's own answers, one per line: (JUDGMENT (ARG...)
ANSWER).  This checks each.
The operations (helpers) are the host's to implement; this one supplies
only the few that the capability judgments use (series-p, series-add,
cap-members), for capabilities that are never type parameters' series.
"""

import re
import sys

# --- Reading s-expressions --------------------------------------------------

def is_line(x):
    """Whether X is a rule's line: ─── (any number of ─), or three or more hyphens."""
    return isinstance(x, Sym) and len(x) > 0 and (set(x) == {'─'} or (len(x) >= 3 and set(x) == {'-'}))


def name_first(ps):
    """The rule PS, a list from (rule ...), with its name first:
    (rule PREMISE... ─── NAME CONCLUSION) as (rule NAME PREMISE... ─── CONCLUSION),
    and (rule ─── NAME CONCLUSION) as (rule NAME CONCLUSION)."""
    if len(ps) > 1 and isinstance(ps[1], Sym) and not is_line(ps[1]):
        return ps
    for k, x in enumerate(ps):
        if is_line(x) and k + 1 < len(ps) and isinstance(ps[k + 1], Sym):
            above, name, below = ps[1:k], ps[k + 1], ps[k + 2:]
            return ['rule', name] + (above + [Sym('───')] if above else []) + below
    return ps


class Sym(str):
    """A symbol (a str subclass, so symbols compare and hash by name)."""
    def __repr__(self):
        return self

NIL = Sym('nil')
T = Sym('t')


def tokens(text):
    i, n = 0, len(text)
    while i < n:
        c = text[i]
        if c in ' \t\r\n':
            i += 1
        elif c == ';':
            while i < n and text[i] != '\n':
                i += 1
        elif c in "()'":
            yield c
            i += 1
        elif c == '.' and (i + 1 == n or text[i + 1] in ' \t\r\n()'):
            yield Sym('.')
            i += 1
        elif c == '"':
            i += 1
            out = []
            while text[i] != '"':
                if text[i] == '\\':
                    i += 1
                    out.append({'n': '\n', 't': '\t'}.get(text[i], text[i]))
                else:
                    out.append(text[i])
                i += 1
            i += 1
            yield ('str', ''.join(out))
        else:
            out = []
            while i < n and text[i] not in ' \t\r\n();"':
                if text[i] == '\\':
                    i += 1
                out.append(text[i])
                i += 1
            word = ''.join(out)
            try:
                yield int(word)
            except ValueError:
                yield Sym(word)


def parse_all(text):
    toks = list(tokens(text))
    pos = 0

    def form():
        nonlocal pos
        t = toks[pos]
        pos += 1
        if t == "'":
            return lisp_list(Sym('quote'), form())
        if t == '(':
            items, tail = [], NIL
            while toks[pos] != ')':
                if toks[pos] == Sym('.'):
                    pos += 1
                    tail = form()
                else:
                    items.append(form())
            pos += 1
            out = tail
            for x in reversed(items):
                out = Pair(x, out)
            return out
        if isinstance(t, tuple):
            return t[1]
        return t

    forms = []
    while pos < len(toks):
        forms.append(form())
    return forms

# --- Lists, as Lisp has them --------------------------------------------------

class Pair:
    __slots__ = ('car', 'cdr')

    def __init__(self, car, cdr):
        self.car, self.cdr = car, cdr

    def __eq__(self, other):
        return isinstance(other, Pair) and self.car == other.car and self.cdr == other.cdr

    def __hash__(self):
        return hash((self.car, self.cdr))

    def __repr__(self):
        return show(self)


def lisp_list(*xs):
    out = NIL
    for x in reversed(xs):
        out = Pair(x, out)
    return out


def items(x):
    out = []
    while isinstance(x, Pair):
        out.append(x.car)
        x = x.cdr
    return out


def truthy(x):
    return x is not NIL and x != NIL


def show(x):
    if isinstance(x, Pair):
        parts = []
        while isinstance(x, Pair):
            parts.append(show(x.car))
            x = x.cdr
        if x != NIL:
            parts += ['.', show(x)]
        return '(' + ' '.join(parts) + ')'
    if isinstance(x, Sym):
        return x
    if isinstance(x, str):
        return '"' + x.replace('\\', '\\\\').replace('"', '\\"') + '"'
    return str(x)

# --- The rules ----------------------------------------------------------------

TEMPLATE_VAR = re.compile(r'^[A-Z]+[0-9′₀-₉ᵢⱼ]*$')


def proper(x):
    """The elements of x if it is a proper list (nil included), else None."""
    out = []
    while isinstance(x, Pair):
        out.append(x.car)
        x = x.cdr
    return out if x == NIL else None


def fits(t, x):
    """Whether x has the shape of the vocabulary template t: a capital
    symbol matches anything, ... after an item any number of them."""
    if isinstance(t, Sym) and TEMPLATE_VAR.match(t):
        return True
    if not isinstance(t, Pair):
        return t == x
    ts, xs = items(t), proper(x)
    if xs is None:
        return False

    def go(i, j):
        if i == len(ts):
            return j == len(xs)
        if i + 1 < len(ts) and ts[i + 1] == '...':
            k = j
            while True:
                if go(i + 2, k):
                    return True
                if k < len(xs) and fits(ts[i], xs[k]):
                    k += 1
                else:
                    return False
        return j < len(xs) and fits(ts[i], xs[j]) and go(i + 1, j + 1)
    return go(0, 0)


class NoMatch(Exception):
    pass


class Rules:
    def __init__(self, forms):
        self.literals = set()
        self.vocab = set()
        self.templates = {}
        self.fitted = set()
        self.judgments = {}
        self.tables = {}
        self.operations = set()
        self.table_keys = {}
        self.format = 3
        self.stack = []
        for f in forms:
            head = f.car
            if head == 'format':
                self.format = items(f.cdr)[0]
            elif head == 'literals':
                self.literals = set(items(f.cdr))
            elif head == 'table':
                # (table NAME DOC (COLUMN...) (VALUE...)...)
                parts = items(f.cdr)
                self.tables[parts[0]] = [items(r) for r in parts[3:]]
                # Format 4: the columns before → are the key.
                cols = items(parts[2])
                if '→' in cols:
                    k = cols.index('→')
                    self.table_keys[parts[0]] = (k, cols[k + 1:])
                else:
                    self.table_keys[parts[0]] = (len(cols), [])
            elif head == 'operation':
                # (operation NAME [OTHER-NAME] DOC ...): format 4 may give a
                # non-ASCII name after the ASCII one.
                xs = items(f.cdr)
                self.operations.add(xs[0])
                if len(xs) > 1 and isinstance(xs[1], Sym):
                    self.operations.add(xs[1])
            elif head == 'vocabulary':
                for v in items(f.cdr):
                    w = items(v)[0]
                    if isinstance(w, Pair):  # format 4: ((WORD ARG...) DESCRIPTION)
                        self.templates.setdefault(w.car, []).append(w)
                        w = w.car
                    self.vocab.add(w)
            elif 'judgment' in items(f) and isinstance(head, Sym):
                # (FLAG... judgment [ASCII] (NAME IN... [→ OUT...]) [DOC] CLAUSE...)
                parts = items(f)
                k = parts.index('judgment')
                if isinstance(parts[k + 1], Sym):
                    del parts[k + 1]
                sig = items(parts[k + 1])
                name, args = sig[0], sig[1:]
                n_in = args.index('→') if '→' in args else len(args)
                decl = {'modes': ['in'] * n_in + ['out'] * (len(args) - n_in - (1 if '→' in args else 0)),
                        'flags': parts[:k]}
                rules = []
                for p in parts[k + 2:]:
                    if not isinstance(p, Pair):
                        continue  # the docstring
                    ps = items(p)
                    if ps[0] == 'rule':
                        # (rule NAME [PREMISE... ───] CONCLUSION), or with
                        # its name after its line: (rule [PREMISE...] ─── NAME CONCLUSION)
                        ps = name_first(ps)
                        body = ps[2:]
                        line = [i for i, x in enumerate(body) if is_line(x)]
                        if len(body) == 1 and not line:
                            rules.append((ps[1], [], body[0]))
                        elif len(body) >= 3 and line == [len(body) - 2]:
                            rules.append((ps[1], body[:-2], body[-1]))
                        elif len(body) == 2 and line == [0]:
                            raise RuntimeError('rule %s has no premises, so no line' % ps[1])
                        elif len(line) > 1:
                            raise RuntimeError('rule %s has %d lines; a rule has one' % (ps[1], len(line)))
                        elif not line:
                            raise RuntimeError('rule %s has premises but no line before its conclusion' % ps[1])
                        else:
                            raise RuntimeError('rule %s\'s line isn\'t just before its conclusion' % ps[1])
                    elif len(ps) > 1:
                        decl[ps[0]] = ps[1:]
                self.judgments[name] = (decl, rules)

        self.check_templates()
        self.check_pure()

    def check_templates(self):
        """Every call of a vocabulary word in a premise fits one of the
        word's templates (format 4); quoted data is not looked into."""
        def walk(x):
            if not isinstance(x, Pair) or x.car == 'quote':
                return
            premise_if = x.car == 'if' and len(items(x)) == 2  # (if P), a premise
            if x.car in self.templates and not premise_if and not any(fits(t, x) for t in self.templates[x.car]):
                raise RuntimeError('%s fits none of %s\'s forms' % (show(x), x.car))
            y = x
            while isinstance(y, Pair):
                walk(y.car)
                y = y.cdr
        for decl, rules in self.judgments.values():
            for _, premises, _ in rules:
                for p in premises:
                    walk(p)

    def check_pure(self):
        """Reject a pure judgment that calls an operation (but table-rows),
        has a do or with premise, calls a judgment that isn't pure, or is
        coinductive, as the file's header says a reader must."""
        def heads(x, out):
            if isinstance(x, Pair):
                if x.car == 'quote':
                    return
                xs = items(x)
                if isinstance(x.car, Sym):
                    out.add(x.car)
                if x.car == 'case':
                    heads(xs[1], out)
                    for c in xs[2:]:
                        for y in items(c)[1:]:
                            heads(y, out)
                    return
                if self.binder(xs):
                    heads(xs[3], out)
                    heads(xs[4], out)
                    return
                if x.car == 'fn':
                    heads(xs[2], out)
                    return
                while isinstance(x, Pair):
                    heads(x.car, out)
                    x = x.cdr
        for name, (decl, rules) in self.judgments.items():
            flags = decl.get('flags', [])
            if 'pure' not in flags:
                continue
            if 'coinductive' in flags:
                raise RuntimeError('%s: pure, but coinductive' % name)
            hs = set()
            for _, ps, concl in rules:
                for p in ps:
                    heads(p, hs)
                heads(concl, hs)
            for h in hs:
                if h in self.operations and h != 'table-rows':
                    raise RuntimeError('%s: pure, but calls the operation %s' % (name, h))
                if h in ('do', 'with', 'expect'):
                    raise RuntimeError('%s: pure, but has a %s premise' % (name, h))
                if h in self.judgments and h != name and 'pure' not in self.judgments[h][0].get('flags', []):
                    raise RuntimeError('%s: pure, but calls %s, which isn\'t' % (name, h))

    BINDERS = ('find', 'filter', 'remove', 'map', 'any', 'every')

    def binder(self, xs):
        """Whether XS, a call's elements, is format 4's (W X ∈ L E)."""
        return self.format >= 4 and len(xs) == 5 and xs[0] in self.BINDERS and xs[2] == '∈'

    def bind(self, p, v, env):
        """A binder's pattern P bound to V: always matches; a part V lacks
        is nil."""
        env = dict(env)
        while isinstance(p, Pair):
            if isinstance(p.car, Sym) and p.car != '_':
                env[p.car] = v.car if isinstance(v, Pair) else NIL
            elif isinstance(p.car, Pair):
                env = self.bind(p.car, v.car if isinstance(v, Pair) else NIL, env)
            p = p.cdr
            v = v.cdr if isinstance(v, Pair) else NIL
        if isinstance(p, Sym) and p not in ('_', NIL):
            env[p] = v
        return env

    def function(self, f, env):
        """A function value, (function W) or (fn (X...) E), as a Python one."""
        if f.car == 'function':
            w = items(f.cdr)[0]
            return lambda *vs: self.apply(w, list(vs)) if w not in self.judgments else self.call1v(w, list(vs))
        params, body = items(f.cdr)
        return lambda *vs: self.eval(body, {**env, **dict(zip(params, vs))})

    def call1v(self, name, vs):
        """A judgment used as a function: its one output, or its outputs."""
        out = self.call(name, vs)
        n = self.judgments[name][0]['modes'].count('out')
        if self.format >= 4 and n == 1:
            return out.car if isinstance(out, Pair) else NIL
        return out

    def lookup(self, name, keys):
        """Format 4's (T KEY...): the row of T whose key columns are KEYs."""
        k, outs = self.table_keys[name]
        for row in self.tables[name]:
            if row[:len(keys)] == keys:
                if not outs:
                    return T
                if len(outs) == 1:
                    return lisp_list(*row[k:]) if outs[0].endswith('...') else row[k]
                vals = [lisp_list(*row[k + i:]) if o.endswith('...') else row[k + i]
                        for i, o in enumerate(outs)]
                return lisp_list(*vals)
        return NIL

    # Patterns
    def literal(self, p):
        return p == NIL or p == T or isinstance(p, int) or \
            (isinstance(p, str) and not isinstance(p, Sym)) or p in self.literals

    def match(self, p, v, env):
        if isinstance(p, Sym) and p == '_':
            return env
        if not isinstance(p, Pair) and self.literal(p):
            if p == v:
                return env
            raise NoMatch
        if isinstance(p, Sym):
            if p in env:
                if env[p] == v:
                    return env
                raise NoMatch
            env = dict(env)
            env[p] = v
            return env
        if p.car == 'or':
            for q in items(p.cdr):
                try:
                    return self.match(q, v, env)
                except NoMatch:
                    pass
            raise NoMatch
        if p.car == '@':
            x, q = items(p.cdr)
            return self.match(q, v, self.match(x, v, env))
        if not isinstance(v, Pair):
            raise NoMatch
        return self.match(p.cdr, v.cdr, self.match(p.car, v.car, env))

    # Expressions
    def eval(self, e, env):
        if isinstance(e, Pair):
            h = e.car
            args = items(e.cdr)
            if h in self.templates and id(e) not in self.fitted:
                if not any(fits(t, e) for t in self.templates[h]):
                    raise RuntimeError('%s fits none of %s\'s forms' % (show(e), h))
                self.fitted.add(id(e))
            if h == 'quote':
                return args[0]
            if self.binder([h] + args):
                f, pat, coll, body = h, args[0], self.eval(args[2], env), args[3]
                xs = items(coll)
                val = lambda x: self.eval(body, self.bind(lisp_list(pat) if not isinstance(pat, Pair) else pat,
                                                         lisp_list(x) if not isinstance(pat, Pair) else x, env)) \
                    if isinstance(pat, Pair) else self.eval(body, {**env, pat: x})
                if f == 'find':
                    return next((x for x in xs if truthy(val(x))), NIL)
                if f == 'filter':
                    return lisp_list(*[x for x in xs if truthy(val(x))])
                if f == 'remove':
                    return lisp_list(*[x for x in xs if not truthy(val(x))])
                if f == 'map':
                    return lisp_list(*[val(x) for x in xs])
                if f == 'any':
                    for x in xs:
                        v = val(x)
                        if truthy(v):
                            return v
                    return NIL
                return T if all(truthy(val(x)) for x in xs) else NIL
            if h in ('fn', 'function'):
                return self.function(e, env)
            if h == 'case':
                x = self.eval(args[0], env)
                for clause in args[1:]:
                    keys, val = items(clause)
                    if keys == 'else' or x in items(keys):
                        return self.eval(val, env)
                return NIL
            if h == 'cond':
                for clause in args:
                    test, val = items(clause)
                    if test == 'else' or truthy(self.eval(test, env)):
                        return self.eval(val, env)
                return NIL
            if h == 'if':
                if truthy(self.eval(args[0], env)):
                    return self.eval(args[1], env)
                return self.eval(args[2], env) if len(args) > 2 else NIL
            if h == 'and':
                v = T
                for a in args:
                    v = self.eval(a, env)
                    if not truthy(v):
                        return NIL
                return v
            if h == 'or':
                for a in args:
                    v = self.eval(a, env)
                    if truthy(v):
                        return v
                return NIL
            if h in self.judgments:
                return self.call1v(h, [self.eval(a, env) for a in args])
            if self.format >= 4 and h in self.tables:
                return self.lookup(h, [self.eval(a, env) for a in args])
            vs = [self.eval(a, env) for a in args]
            if h in self.vocab:
                return self.apply(h, vs)
            # A helper comes before a literal of the same name, as the
            # spec says: (OP ARG...) is a datum only if OP is none of them.
            op = self.helper(h)
            if op in self.host:
                return self.host[op](*vs)
            if h in self.literals:
                return lisp_list(*vs)
            raise RuntimeError('operation %s is the host\'s' % h)
        if isinstance(e, Sym) and e not in (NIL, T) and e not in self.literals:
            return env[e]
        return e

    def apply(self, h, vs):
        b = lambda x: T if x else NIL
        if h == 'not':
            return b(not truthy(vs[0]))
        if h in ('eqv?', 'equal?', 'eq?'):
            return b(vs[0] == vs[1])
        if h == '≠':
            return b(vs[0] != vs[1])
        if h in ('∈', '∉'):
            return b((vs[0] in items(vs[1])) == (h == '∈'))
        if h in ('map', 'filter', 'remove', 'any', 'every'):
            f, xs = vs[0], items(vs[1])
            if h == 'map':
                return lisp_list(*[f(x) for x in xs])
            if h == 'filter':
                return lisp_list(*[x for x in xs if truthy(f(x))])
            if h == 'remove':
                return lisp_list(*[x for x in xs if not truthy(f(x))])
            if h == 'any':
                return next((f(x) for x in xs if truthy(f(x))), NIL)
            return b(all(truthy(f(x)) for x in xs))
        if h == 'concatenate':
            return lisp_list(*[y for x in items(vs[0]) for y in items(x)])
        if h == 'delete-duplicates':
            out = []
            for x in items(vs[0]):
                if x not in out:
                    out.append(x)
            return lisp_list(*out)
        if h == 'zip':
            return lisp_list(*[Pair(a, c) for a, c in zip(items(vs[0]), items(vs[1]))])
        if h in ('memv', 'member', 'memq'):
            x = vs[1]
            while isinstance(x, Pair):
                if x.car == vs[0]:
                    return x
                x = x.cdr
            return NIL
        if h == 'first' or h == 'head':
            return vs[0].car if isinstance(vs[0], Pair) else NIL
        if h == 'rest':
            return vs[0].cdr if isinstance(vs[0], Pair) else NIL
        if h == 'second':
            xs = items(vs[0])
            return xs[1] if len(xs) > 1 else NIL
        if h == 'nth':
            xs = items(vs[1])
            return xs[vs[0]] if vs[0] < len(xs) else NIL
        if h == 'length':
            return len(items(vs[0]))
        if h == 'null?':
            return b(vs[0] == NIL)
        if h == 'pair?':
            return b(isinstance(vs[0], Pair))
        if h == 'list':
            return lisp_list(*vs)
        if h == 'cons':
            return Pair(vs[0], vs[1])
        if h == 'append':
            return lisp_list(*[x for v in vs for x in items(v)])
        if h in ('<', '<=', '>', '='):
            return b({'<': vs[0] < vs[1], '<=': vs[0] <= vs[1],
                      '>': vs[0] > vs[1], '=': vs[0] == vs[1]}[h])
        if h == 'dec':
            return vs[0] - 1
        if h == 'inc':
            return vs[0] + 1
        if h == 'reverse':
            return lisp_list(*reversed(items(vs[0])))
        if h == 'symbol->string':
            return str(vs[0]) if vs[0] != NIL else 'nil'
        if h == 'string->symbol':
            return Sym(vs[0])
        if h == 'string-prefix?':
            return b(vs[1].startswith(vs[0]))
        if h == 'string-downcase':
            return vs[0].lower()
        if h == 'string-split':
            return lisp_list(*vs[0].split(vs[1]))
        if h == 'string-join':
            return vs[1].join(items(vs[0]))
        if h == 'string->number':
            return int(vs[0]) if vs[0].isdigit() and vs[0].isascii() else NIL
        raise RuntimeError('vocabulary %s is not in this little interpreter' % h)

    # Premises
    def premises(self, ps, env):
        """Yield each env in which the premises PS hold, in order."""
        if not ps:
            yield env
            return
        p, rest = ps[0], ps[1:]
        h, args = p.car, items(p.cdr)
        if h in ('if', 'when'):
            if all(truthy(self.eval(a, env)) for a in args):
                yield from self.premises(rest, env)
        elif h == 'unless':
            if not truthy(self.eval(args[0], env)):
                yield from self.premises(rest, env)
        elif h == '≡':
            try:
                env2 = self.match(args[0], self.eval(args[1], env), env)
            except NoMatch:
                return
            yield from self.premises(rest, env2)
        elif h == '¬':
            if next(self.premises(args, env), None) is None:
                yield from self.premises(rest, env)
        elif h in ('∀', '∃'):
            var, coll, body = args[0], self.eval(args[2], env), args[3:]
            if h == '∀':
                if all(next(self.premises(body, {**env, var: x}), None) is not None
                       for x in items(coll)):
                    yield from self.premises(rest, env)
            else:
                for x in items(coll):
                    env2 = next(self.premises(body, {**env, var: x}), None)
                    if env2 is not None:
                        env3 = {k: v for k, v in env2.items() if k != var}
                        yield from self.premises(rest, env3)
                        return
        elif h in self.judgments:
            decl, _ = self.judgments[h]
            modes = decl['modes']
            ins = [self.eval(a, env) for a, m in zip(args, modes) if m == 'in']
            out = self.call(h, ins)
            if not truthy(out):
                return
            if out == T:
                yield from self.premises(rest, env)
                return
            env2 = env
            try:
                for a, v in zip([a for a, m in zip(args, modes) if m == 'out'], items(out)):
                    env2 = self.match(a, v, env2)
            except NoMatch:
                return
            yield from self.premises(rest, env2)
        else:
            raise RuntimeError('premise %s needs the host' % h)

    def helper(self, h):
        """The operation that the helper H of the judgment being run names."""
        if self.stack:
            for pair in self.judgments[self.stack[-1]][0].get('helpers', []):
                short, op = items(pair)
                if short == h:
                    return op
        return h

    @property
    def host(self):
        sets = {row[0]: row[1:] for row in self.tables.get('capability-sets', [])}
        def series_p(k):
            return T if isinstance(k, Pair) and k.car == 'series' else NIL
        def cap_members(k):
            return lisp_list(*sets[k]) if k in sets else lisp_list(k)
        def series_add(s, op):
            raise RuntimeError('a type parameter\'s series needs the host')
        return {'series-p': series_p, 'cap-members': cap_members, 'series-add': series_add}

    def call(self, name, ins):
        self.stack.append(name)
        try:
            return self.call1(name, ins)
        finally:
            self.stack.pop()

    def call1(self, name, ins):
        decl, rules = self.judgments[name]
        modes = decl['modes']
        for _, ps, concl in rules:
            pats = items(concl)[1:]
            try:
                env = {}
                for p, v in zip([p for p, m in zip(pats, modes) if m == 'in'], ins):
                    env = self.match(p, v, env)
            except NoMatch:
                continue
            for env2 in self.premises(ps, env):
                outs = [self.eval(p, env2) for p, m in zip(pats, modes) if m == 'out']
                return lisp_list(*outs) if outs else T
        return NIL


def main():
    rules = Rules(parse_all(open(sys.argv[1], encoding='utf-8').read()))
    if sys.argv[2] == '--table':
        bad = n = 0
        for line in open(sys.argv[3], encoding='utf-8'):
            forms = parse_all(line)
            if not forms:
                continue
            j, args, want = items(forms[0])
            got = rules.call(j, items(args))
            n += 1
            if got != want:
                bad += 1
                if bad <= 10:
                    print('MISMATCH (%s %s): rules give %s, Shanks %s'
                          % (j, show(args)[1:-1], show(got), show(want)))
        print('%d goals, %d mismatches' % (n, bad))
        sys.exit(1 if bad else 0)
    j = Sym(sys.argv[2])
    args = [parse_all(a)[0] for a in sys.argv[3:]]
    print(show(rules.call(j, args)))


if __name__ == '__main__':
    main()
