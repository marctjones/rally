#!/usr/bin/env python3
# pauses.py NUMBER OUT FOLDER VERSION...: one round of the longest letters while typing in long.rkt; every version in turn, a line of JSON for each run.
# on: 4,000 letters; typing begins 2 s after the document is open and goes on without a stop. again: bursts of 60 letters with pauses of 1.2 to 4.5 s between them.
import sys, subprocess, json, re, os, time
n, out, folder, versions = int(sys.argv[1]), sys.argv[2], sys.argv[3], sys.argv[4:]
here = os.path.dirname(os.path.abspath(__file__)); k = (n * 3) % len(versions); order = versions[k:] + versions[:k]
if n % 2: order.reverse()
runs = dict(on=['4000,10,2000'], again=['60,10,%d' % p for p in (2000, 1200, 2300, 1600, 3000, 1100, 4500, 1400, 2000, 1800, 1200, 2600)])
for v in order:
    for kind, plan in runs.items():
        try: o = subprocess.run([here + '/pauses.sh', f'{folder}/{v}', os.environ.get('MB', '200')] + plan, capture_output=True, text=True, timeout=330).stdout
        except subprocess.TimeoutExpired: o = ''
        keys = [(m[1], int(m[2]), int(m[3]), float(m[4]), float(m[5])) for m in re.finditer(r'^(key|enter) (\d+) (\d+) (\d+) ([\d.]+)$', o, re.M)]
        d = dict(round=n, version=v, kind=kind, at=time.time(), load=os.getloadavg()[0])
        if len(keys) < 700: d['failed'] = o[-500:]
        else: d.update(keys=keys, peak=int(re.search(r'VmHWM:\s+(\d+)', o)[1]), open=int(re.search(r'open (\d+)', o)[1]), full=re.findall(r'(\d+)ms @ (\d+)', o))
        with open(out, 'a') as f: f.write(json.dumps(d) + '\n')
