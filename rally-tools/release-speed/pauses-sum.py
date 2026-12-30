#!/usr/bin/env python3
# pauses-sum.py FILES: for each version, of its rounds: the longest letter, and how many took 100 ms or more
import sys, json, statistics as S
R = [json.loads(l) for f in sys.argv[1:] for l in open(f)]
for kind in ('on', 'again'):
    for v in sorted({r['version'] for r in R}, key=lambda s: [int(x) for x in s.split('.')]):
        rs = [r for r in R if r['version'] == v and r['kind'] == kind and 'keys' in r]
        if not rs: continue
        def part(r):
            ks = [k for k in r['keys'] if k[4] < 2990]; first = ks[0][3]
            return ([k[4] for k in ks if k[3] - first < 15000], [k[4] for k in ks if k[3] - first >= 15000]) if kind == 'on' else ([k[4] for k in ks if k[2] < 10 and k[1] > 0], [k[4] for k in ks if k[2] >= 10])
        a, b = zip(*[part(r) for r in rs])
        print(kind, v, 'first15s/again longest', [round(max(x)) for x in a], 'rest', [round(max(x)) for x in b], '>=100ms', [sum(t >= 100 for t in x + y) for x, y in zip(a, b)],
              'median', [round(S.median(x + y), 1) for x, y in zip(a, b)], 'peak', [r['peak'] // 1024 for r in rs], 'lost', [sum(k[4] >= 2990 for k in r['keys']) for r in rs])
