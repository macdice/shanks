#!/usr/bin/env python3
"""For each error message ponyc's tests expect: how often Shanks gives it,
whether Shanks has a rule for it, and where ponyc raises it.  Usage:
  tools/message-table.py PONYC-CHECKOUT ORACLE-DUMP.json > messages.csv
where the dump comes from tools/message-dump.el."""
import json, re, os, glob, collections, sys, csv
cases = json.load(open(sys.argv[2]))
# --- ponyc string literals, joined when adjacent
lits = []
root = os.path.join(sys.argv[1], 'src', 'libponyc')
strtok = re.compile(r'"((?:[^"\\]|\\.)*)"')
for path in glob.glob(root + '/**/*.c', recursive=True):
    text = open(path, errors='replace').read()
    pos = 0; toks = []
    for m in strtok.finditer(text):
        toks.append((m.start(), m.end(), m.group(1)))
    i = 0
    while i < len(toks):
        s, e, v = toks[i]; j = i
        while j + 1 < len(toks) and text[toks[j][1]:toks[j+1][0]].strip() == '':
            j += 1; v += toks[j][2]
        line = text.count('\n', 0, s) + 1
        # only literals in an error call
        ctx = text[max(0, s-300):s]
        if re.search(r'(ast_error|ast_error_frame|ast_error_continue|errorf)\s*\([^;]*$', ctx):
            lits.append((os.path.relpath(path, root), line, v.replace('\\"', '"')))
        i = j + 1
def lit_rx(v):
    parts = re.split(r'%[-0-9.]*(?:zu|ld|lu|[a-z])', v)
    return '.*?'.join(re.escape(p) for p in parts)
def find_site(msg):
    for f, l, v in lits:
        if msg in v: return f, l
    for f, l, v in lits:
        rx = lit_rx(v)
        if len(v) >= 10 and (re.fullmatch(rx, msg) or re.match(rx + '$', msg)): return f, l
    for f, l, v in lits:
        pre = v.split('%')[0]
        if len(pre) >= 12 and msg.startswith(pre): return f, l
    for f, l, v in lits:
        rx = lit_rx(v)
        if len(v) >= 12:
            try:
                if re.match(rx, msg): return f, l
            except re.error: pass
    return None
shanks_src = ''.join(open(p).read() for p in glob.glob(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', '*.el')))
def shanks_has(msg):
    key = re.split(r"[%'\"]", msg)[0].strip()
    if len(key) < 8: key = msg[:20]
    return key[:24] in shanks_src
expect = collections.Counter(); gives = collections.Counter(); passes = collections.defaultdict(set)
false = collections.Counter(); first_false = collections.Counter()
for c in cases:
    got = c['got']
    if c['kind'] == 'errors':
        for m in set(c['expected']):
            expect[m] += 1; passes[m].add(c['pass'])
            if any(m in g for g in got): gives[m] += 1
    else:
        for g in set(got):
            false[g] += 1
        if got: first_false[got[0]] += 1
# map false-alarm messages onto expected messages where possible
rows = []
for m, n in expect.items():
    fa = sum(v for g, v in false.items() if m in g)
    site = find_site(m)
    rows.append({'msg': m, 'expect': n, 'gives': gives[m], 'missed': n - gives[m],
                 'false': fa, 'has': shanks_has(m) or gives[m] > 0,
                 'passes': ', '.join(sorted(passes[m])),
                 'site': f'{site[0]}:{site[1]}' if site else ''})
rows.sort(key=lambda r: (-r['missed'], -r['expect']))
# Shanks-only false alarms not matching any expected message
extra = [(g, v) for g, v in false.items() if not any(m in g for m in expect)]

# --- group by ponyc's message as written (template), with every site raising it
def find_lit(msg):
    for k in range(4):
        for f, l, v in lits:
            rx = lit_rx(v)
            ok = False
            if k == 0: ok = msg == v
            elif k == 1: ok = len(v) >= 10 and re.fullmatch(rx, msg) is not None
            elif k == 2: ok = msg in v
            else:
                pre = v.split('%')[0]
                ok = len(pre) >= 12 and msg.startswith(pre)
            if ok: return v
    return None
sites_of = collections.defaultdict(list)
for f, l, v in lits: sites_of[v].append(f'{f}:{l}')
groups = collections.OrderedDict()
for c in cases:
    pass
G = {}
for r in rows:
    v = find_lit(r['msg']) or r['msg']
    g = G.setdefault(v, {'template': v, 'examples': set(), 'expect': 0, 'gives': 0, 'false': 0,
                         'has': False, 'passes': set(), 'sites': sites_of.get(v, [])})
    g['examples'].add(r['msg']); g['expect'] += r['expect']; g['gives'] += r['gives']
    g['false'] += r['false']; g['has'] |= r['has']; g['passes'] |= set(r['passes'].split(', '))
out = []
for g in G.values():
    s = g['sites']
    out.append({'template': g['template'], 'expect': g['expect'], 'gives': g['gives'],
                'missed': g['expect'] - g['gives'], 'false': g['false'], 'has': g['has'],
                'passes': ', '.join(sorted(p for p in g['passes'] if p)),
                'sites': ', '.join(s[:3]) + (f' (+{len(s)-3})' if len(s) > 3 else ''),
                'area': (s[0].split('/')[0] + '/' + os.path.splitext(os.path.basename(s[0].split(':')[0]))[0]) if s else ''})
out.sort(key=lambda r: (-r['missed'], -r['expect']))
w = csv.writer(sys.stdout)
w.writerow(["Message (as ponyc writes it)", "Tests expecting", "Shanks gives it", "Shanks misses it",
            "Shanks false alarms", "Shanks has a rule", "Area", "ponyc source", "Test passes"])
for r in out:
    w.writerow([r['template'], r['expect'], r['gives'], r['missed'], r['false'],
                'yes' if r['has'] else 'no', r['area'], r['sites'], r['passes']])
