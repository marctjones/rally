#!/usr/bin/env python3
# sum.py FIGURES.jsonl... [--json OUT]: for each measure and version the median over the rounds of each round's median, with the least and the most round
import sys, json, statistics as st
from collections import defaultdict
files = sys.argv[1:]; out = None
if '--json' in files: i = files.index('--json'); out = files[i + 1]; del files[i:i + 2]
by = defaultdict(lambda: defaultdict(lambda: defaultdict(list))); failed = []
for f in files:
    for l in open(f):
        d = json.loads(l); v = d['version']; r = (f, d['round']); w = d['what']
        if 'failed' in d: failed.append((v, w, d['failed'][-160:])); continue
        def put(name, x): by[name][v][r].append(x)
        if w in ('small', 'gallery', 'grid'):
            put(w + ' first ms', d['first']); put(w + ' allocated MB', d['allocated']); put(w + ' rest MB', d['at_rest']['private']); put(w + ' peak MB', d['at_rest']['peak'])
        elif w == 'keys': put(f"key to pixels {d['lines']} ms", d['median'])
        else:
            put(d['step'] + ' ms', d['median'])
            if 'kb' in d: put(d['step'] + ' p95 ms', d['p95']); put(d['step'] + ' KB', d['kb'])
key = lambda v: [int(x) for x in v.split('.')]
versions = sorted({v for m in by.values() for v in m}, key=key); table = {}
for name in sorted(by):
    row = {}
    for v in versions:
        rounds = [st.median(x) for x in by[name][v].values()]
        if rounds: row[v] = [round(st.median(rounds), 3), round(min(rounds), 3), round(max(rounds), 3), len(rounds)]
    table[name] = row
if out: json.dump(dict(versions=versions, table=table), open(out, 'w'))
print(' ' * 28 + ''.join(f'{v:>8}' for v in versions))
for name, row in table.items():
    f = lambda x: f'{x:8.0f}' if x >= 100 else f'{x:8.1f}' if x >= 10 else f'{x:8.2f}'
    print(f'{name:28}' + ''.join(f(row[v][0]) if v in row else '       -' for v in versions))
    if name.endswith(' ms') or name.endswith('MB'): print(f'{"  spread, %":28}' + ''.join(f'{100 * (row[v][2] - row[v][1]) / row[v][0] if row[v][0] else 0:8.0f}' if v in row else '       -' for v in versions))
for x in failed: print('FAILED', *x)
