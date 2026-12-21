#!/usr/bin/env python3
"""A small interpreter for rules/pony-0.78.rules, to show that the file can be
read and run without Emacs Lisp.

Usage:
  tools/rules-interp.py rules/pony-0.78.rules JUDGMENT ARG...   prove one goal
  tools/rules-interp.py rules/pony-0.78.rules --table rules/pony-0.78.goals

A goal's arguments are s-expressions (`iso`, `^`, `nil`).  The answer is
the list of outputs, or t/nil for a predicate, as Shanks prints them.

A goals file (rules/pony-0.78.goals, written by tools/rules-table.el)
lists goals with Shanks's own answers, one per line: (JUDGMENT (ARG...)
ANSWER).  This checks each.
The operations (helpers) are the host's to implement; this one supplies
only the few that the capability judgments use (series-p, series-add,
cap-members), for capabilities that are never type parameters' series.
"""

import sys

# --- Reading s-expressions --------------------------------------------------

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

class NoMatch(Exception):
    pass


class Rules:
    def __init__(self, forms):
        self.literals = set()
        self.vocab = set()
        self.judgments = {}
        self.tables = {}
        self.operations = set()
        self.stack = []
        for f in forms:
            head = f.car
            if head == 'literals':
                self.literals = set(items(f.cdr))
            elif head == 'table':
                # (table NAME DOC (COLUMN...) (VALUE...)...)
                parts = items(f.cdr)
                self.tables[parts[0]] = [items(r) for r in parts[3:]]
            elif head == 'operation':
                self.operations.add(items(f.cdr)[0])
            elif head == 'vocabulary':
                self.vocab = {items(v)[0] for v in items(f.cdr)}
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
                        # (rule NAME [PREMISE... ───] CONCLUSION)
                        body = ps[2:]
                        line = [i for i, x in enumerate(body) if isinstance(x, Sym) and x and set(x) == {'─'}]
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

        self.check_pure()

    def check_pure(self):
        """Reject a pure judgment that calls an operation (but table-rows),
        has a do or with premise, calls a judgment that isn't pure, or is
        coinductive, as the file's header says a reader must."""
        def heads(x, out):
            if isinstance(x, Pair):
                if x.car == 'quote':
                    return
                if isinstance(x.car, Sym):
                    out.add(x.car)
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
            if h == 'quote':
                return args[0]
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
                return self.call(h, [self.eval(a, env) for a in args])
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
        if h == 'eqv?' or h == 'equal?':
            return b(vs[0] == vs[1])
        if h in ('memv', 'member'):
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
            if truthy(self.eval(args[0], env)):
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
