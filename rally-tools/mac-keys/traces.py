# traces.py FILE.marks N   what happened round the last N keys, ms after each key's own event
import re, sys
ms = []
for line in open(sys.argv[1]):
    m = re.match(r'\((\S+) (.*)\)', line.strip()); ms.append((m[1], [float(x) for x in m[2].split()]))
ms.sort(key=lambda m: m[1][0]); keys = [m for m in ms if m[0] == 'key'][-int(sys.argv[2]):]
for k in keys:
    t = k[1][1]; print(' '.join(f"{n}@{1e3*(v[0]-t):.1f}" + (f"({v[1]:.0f},{v[2]:.1f})" if n == 'frame' else '') for n, v in ms if t <= v[0] < t + .06))
