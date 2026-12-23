#!/usr/bin/env python3
"""Extract the front-end test cases from ponyc's test/libponyc into a
Lisp data file, for checking Shanks's type checker against ponyc.

Usage: extract-ponyc-tests.py PONYC-SOURCE-DIR OUTPUT.el

Each case is (FILE NAME KIND PASS SOURCE ERRORS REAL [FIXTURE]), NAME the test's
(numbered #2, #3... for its second and later programs), where KIND is compile
(must be accepted), error (must be rejected) or errors (rejected with
these messages, each a substring of ponyc's, in order), and REAL says
the test uses ponyc's real builtin package rather than the small one.
FIXTURE, if the test writes directories for its use commands to load,
lists what it does: ("dir" PATH), ("file" PATH CONTENTS), ("magic"
NAME PATH) for module_add_magic_path, ("safe") for
module_add_safe(""), C FFI only for builtin, and ("output" PATH) and
("triple" TRIPLE) for the compile options it sets for C shims.  Cases that use
extra packages, a custom builtin or compare trees are left out.
"""
import os, re, sys

def strip_comments(text):
    out, i, n = [], 0, len(text)
    while i < n:
        c = text[i]
        if text.startswith('//', i):
            j = text.find('\n', i); i = n if j < 0 else j
        elif text.startswith('/*', i):
            j = text.find('*/', i + 2); i = n if j < 0 else j + 2
        elif c == '"' or c == "'":
            j = i + 1
            while j < n and text[j] != c:
                j += 2 if text[j] == '\\' else 1
            out.append(text[i:j + 1]); i = j + 1
        else:
            out.append(c); i += 1
    return ''.join(out)

ESC = {'n': '\n', 't': '\t', 'r': '\r', '\\': '\\', '"': '"', "'": "'", '0': '\0', 'a': '\a'}

def c_string(lit):
    """The value of one C string literal, with its quotes."""
    s, out, i = lit[1:-1], [], 0
    while i < len(s):
        if s[i] == '\\':
            e = s[i + 1]
            if e == 'x':
                m = re.match(r'[0-9a-fA-F]+', s[i + 2:]); out.append(chr(int(m.group(0), 16))); i += 2 + len(m.group(0))
            elif e in '01234567' and re.match(r'[0-7]{1,3}', s[i+1:]).group(0) != '0':
                m = re.match(r'[0-7]{1,3}', s[i + 1:]); out.append(chr(int(m.group(0), 8))); i += 1 + len(m.group(0))
            else:
                out.append(ESC.get(e, e)); i += 2
        else:
            out.append(s[i]); i += 1
    return ''.join(out)

STRING = r'"(?:[^"\\]|\\.)*"'

def strings_value(text):
    """Concatenate adjacent string literals in TEXT, or None."""
    parts = re.findall(STRING, text)
    rest = re.sub(STRING, '', text).strip()
    if rest not in ('',): return None
    return ''.join(c_string(p) for p in parts)

def split_args(text):
    args, depth, cur, i = [], 0, [], 0
    while i < len(text):
        c = text[i]
        if c == '"':
            m = re.match(STRING, text[i:])
            if m:
                cur.append(m.group(0)); i += len(m.group(0)); continue
        if c in '({[': depth += 1
        if c in ')}]': depth -= 1
        if c == ',' and depth == 0:
            args.append(''.join(cur).strip()); cur = []
        else:
            cur.append(c)
        i += 1
    if cur and ''.join(cur).strip(): args.append(''.join(cur).strip())
    return args

def find_call(text, start):
    """From the '(' at START, the text up to the matching ')'."""
    depth, i = 0, start
    while i < len(text):
        c = text[i]
        if c == '"':
            m = re.match(STRING, text[i:])
            if m:
                i += len(m.group(0)); continue
        if c == '(': depth += 1
        elif c == ')':
            depth -= 1
            if depth == 0: return text[start + 1:i], i + 1
        i += 1
    return None, len(text)

def macros_of(text):
    macros = {}
    for m in re.finditer(r'^#define\s+(TEST_\w+)\(([^)]*)\)((?:[^\n]*\\\n)*[^\n]*)', text, re.M):
        params = [p.strip() for p in m.group(2).split(',')]
        macros[m.group(1)] = (params, m.group(3).replace('\\\n', ' '))
    return macros

def expand(text, macros, depth=0):
    if depth > 5: return text
    for name, (params, body) in macros.items():
        while True:
            m = re.search(r'\b' + name + r'\s*\(', text)
            if not m: break
            inner, end = find_call(text, m.end() - 1)
            if inner is None: break
            args = split_args(inner)
            rep = body
            for p, a in zip(params, args):
                rep = re.sub(r'\b' + re.escape(p) + r'\b', lambda _: a, rep)
            text = text[:m.start()] + rep + text[end:]
    return text

def value(expr, env):
    expr = expr.strip()
    if expr in env: return env[expr]
    return strings_value(expr)

def lisp_string(s):
    return '"' + s.replace('\\', '\\\\').replace('"', '\\"') + '"'

def main():
    root, out = sys.argv[1], sys.argv[2]
    tdir = os.path.join(root, 'test', 'libponyc')
    cases, skipped = [], 0
    builtin = None
    util = strip_comments(open(os.path.join(tdir, 'util.cc')).read())
    m = re.search(r'_builtin\s*=\s*((?:\s*' + STRING + r')+)\s*;', util)
    builtin = strings_value(m.group(1))
    for fname in sorted(os.listdir(tdir)):
        if not fname.endswith('.cc') or fname == 'util.cc': continue
        text = strip_comments(open(os.path.join(tdir, fname)).read())
        macros = macros_of(text)
        # A fixture whose SetUp uses the real builtin package.
        real = bool(re.search(r'SetUp\s*\(\s*\)[^{]*\{[^}]*set_builtin\s*\(\s*(NULL|nullptr)\s*\)', text))
        for t in re.finditer(r'TEST_F\s*\(\s*(\w+)\s*,\s*(\w+)\s*\)\s*\{', text):
            # the body, by matching braces
            depth, i = 1, t.end()
            while i < len(text) and depth:
                c = text[i]
                if c == '"':
                    mm = re.match(STRING, text[i:]); i += len(mm.group(0)); continue
                depth += {'{': 1, '}': -1}.get(c, 0); i += 1
            body = text[t.end():i - 1]
            name = t.group(1) + '.' + t.group(2)
            if re.search(r'add_package|set_builtin|test_compile_resume|test_equiv|TEST_EQUIV|_frames|IR\b|test_ir|TOKEN|lexer|ast_|program', body):
                skipped += 1; continue
            body = expand(body, macros)
            # UseTest's handler for the test: scheme takes an alias, a
            # guard, and gives success, as the test sets it up: said in
            # a comment ending the program, for the checker to act as
            # ponyc's test does.
            handler = ''
            if fname == 'use.cc':
                alias, guard, ret = 'false', 'true', 'true'
                h = re.search(r'use_test_handler\s*\(\s*handler\s*,\s*(\w+)\s*,\s*(\w+)\s*\)', body)
                if h: alias, guard = h.group(1), h.group(2)
                if re.search(r'return_value\s*=\s*false', body): ret = 'false'
                handler = '\n// ponyc test use handler: alias %s guard %s return %s\n' % (alias, guard, ret)
            env = {}
            for v in re.finditer(r'const\s+char\s*\*\s*(\w+)\s*=\s*((?:\s*' + STRING + r')+)\s*;', body):
                env[v.group(1)] = strings_value(v.group(2))
            for v in re.finditer(r'const\s+char\s*\*\s*(\w+)\s*\[\s*\]\s*=\s*\{((?:\s*(?:' + STRING + r'|NULL|,))*)\s*\}', body):
                env[v.group(1)] = [strings_value(a) for a in split_args(v.group(2)) if a != 'NULL']
            # Directories the test writes for its use commands to load
            # (CShimTest's write_fixture, SourceTest's make_dir, add_module's
            # source), where
            # module_add_magic_path points package names, and whether
            # module_add_safe("") restricts C FFI to builtin.
            for v in re.finditer(r'snprintf\s*\(\s*(\w+)\s*,[^,]*,\s*(' + STRING + r')\s*,\s*(\w+)\s*\)', body):
                fmt, arg = strings_value(v.group(2)), env.get(v.group(3))
                if fmt is not None and isinstance(arg, str):
                    env[v.group(1)] = fmt.replace('%s', arg, 1)
            fixture = []
            for v in re.finditer(r'\b(write_fixture|write_file|make_dir|module_add_magic_path|module_add_safe|add_module)\s*\(', body):
                inner, _ = find_call(body, v.end() - 1)
                args = [value(a, env) for a in split_args(inner)]
                if v.group(1) == 'write_fixture' and isinstance(args[0], str) \
                   and isinstance(args[1], list) and isinstance(args[2], list):
                    fixture.append(['dir', args[0]])
                    fixture += [['file', args[0] + '/' + n, c] for n, c in zip(args[1], args[2])]
                elif v.group(1) == 'write_file' and all(isinstance(a, str) for a in args[:2]):
                    fixture.append(['file', args[0], args[1]])
                elif v.group(1) == 'make_dir' and isinstance(args[0], str):
                    fixture.append(['dir', args[0]])
                elif v.group(1) == 'module_add_magic_path' and all(isinstance(a, str) for a in args[:2]):
                    fixture.append(['magic', args[0], args[1]])
                elif v.group(1) == 'add_module' and all(isinstance(a, str) for a in args[:2]):
                    # A package given as source (module_add_magic_src):
                    # written to its own directory, which the magic
                    # path names.
                    d = 'module-' + re.sub(r'[^A-Za-z0-9_]', '_', args[0])
                    fixture.append(['file', d + '/' + d + '.pony', args[1]])
                    fixture.append(['magic', args[0], d])
                elif v.group(1) == 'module_add_safe' and args[0] == '':
                    fixture.append(['safe'])
            # The compile options a test sets for its C shims: an output
            # path (a static buffer of FILENAME_MAX + N 'x's, Linux's
            # FILENAME_MAX being 4096) and a target triple.
            o = re.search(r'opt\.output\s*=\s*(\w+)\s*;', body)
            if o:
                size = re.search(r'char\s+' + o.group(1) + r'\s*\[\s*FILENAME_MAX\s*\+\s*(\d+)\s*\]', body)
                if size and re.search(r"memset\s*\(\s*" + o.group(1) + r"\s*,\s*'x'", body):
                    fixture.append(['output', 'x' * (4096 + int(size.group(1)) - 1)])
            tr = re.search(r'opt\.triple\s*=\s*LLVMCreateMessage\s*\(\s*(' + STRING + r')\s*\)', body)
            if tr:
                fixture.append(['triple', strings_value(tr.group(1))])
            found = False
            first = len(cases)
            for c in re.finditer(r'\b(test_compile|test_error|test_expected_errors)\s*\(', body):
                inner, _ = find_call(body, c.end() - 1)
                args = split_args(inner)
                src = value(args[0], env)
                pss = value(args[1], env) if len(args) > 1 else None
                if src is None or pss is None:
                    continue
                src += handler
                if c.group(1) == 'test_compile':
                    cases.append((fname, name, 'compile', pss, src, [], real, fixture))
                elif c.group(1) == 'test_error':
                    cases.append((fname, name, 'error', pss, src, [], real, fixture))
                else:
                    errs = env.get(args[2].strip()) if len(args) > 2 else None
                    if errs is None:
                        a = args[2].strip()
                        if a.startswith('{'):
                            errs = [strings_value(x) for x in split_args(a[1:-1]) if x != 'NULL']
                    if errs is None or any(e is None for e in errs):
                        continue
                    cases.append((fname, name, 'errors', pss, src, errs, real, fixture))
                found = True
            # A test with several programs: each case its own name, the
            # second and later numbered (Test.Name#2).
            for k in range(first + 1, len(cases)):
                c = cases[k]
                cases[k] = (c[0], '%s#%d' % (c[1], k - first + 1)) + c[2:]
            if not found: skipped += 1
    with open(out, 'w') as f:
        f.write(';; Test cases extracted from ponyc test/libponyc by tools/extract-ponyc-tests.py\n')
        f.write('(setq shanks-oracle-builtin %s)\n' % lisp_string(builtin))
        f.write('(setq shanks-oracle-cases (list\n')
        for fn, nm, kind, pss, src, errs, real, fixture in cases:
            fx = ''
            if fixture:
                fx = ' (list %s)' % ' '.join(
                    '(list %s)' % ' '.join(lisp_string(x) for x in item) for item in fixture)
            f.write(' (list %s %s \'%s %s %s (list %s) %s%s)\n' % (
                lisp_string(fn), lisp_string(nm), kind, lisp_string(pss), lisp_string(src),
                ' '.join(lisp_string(e) for e in errs), 't' if real else 'nil', fx))
        f.write('))\n')
    kinds = {}
    for c in cases: kinds[c[2]] = kinds.get(c[2], 0) + 1
    print('%d cases (%s), %d tests skipped' % (len(cases), kinds, skipped))

main()
