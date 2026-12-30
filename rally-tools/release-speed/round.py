#!/usr/bin/env python3
# round.py NUMBER OUT FOLDER VERSION...: one round. Every version in turn, in an order that turns with the round's number; a line of JSON for each launch
import sys, subprocess, json, re, os, time
n, out, folder, versions = int(sys.argv[1]), sys.argv[2], sys.argv[3], sys.argv[4:]
here = os.path.dirname(os.path.abspath(__file__)); mac = sys.platform == 'darwin'
only = os.environ.get('ONLY', 'small,grid,gallery,work,rich,keys').split(',')
k = (n * 5) % len(versions); order = versions[k:] + versions[:k]
if n % 2: order.reverse()
def say(v, what, **d):
    with open(out, 'a') as f: f.write(json.dumps(dict(round=n, version=v, what=what, load=os.getloadavg()[0], at=time.time(), **d)) + '\n')
def run(cmd, **env):
    try: r = subprocess.run(cmd, capture_output=True, text=True, timeout=240, env=dict(os.environ, **env), cwd='/tmp'); return r.stdout, r.stderr
    except subprocess.TimeoutExpired: return '', 'timed out'
num = r'(-?[\d.]+(?:e-?\d+)?)'
def pairs(s): return {a: float(b) for a, b in re.findall(r'([a-z]+) ' + num, s)}
def launch(v, what, stay, program):
    o, e = run([here + '/one.sh', f'{folder}/{v}', str(stay), program])
    m = re.search(r'\(first (.*?) first-memory \((.*?)\) rest-memory \((.*?)\)\)', o)
    if m: say(v, what, **pairs('first ' + m[1]), at_first=pairs(m[2]), at_rest=pairs(m[3]))
    else: say(v, what, failed=(o + e)[-600:])
for v in order:
    R = f'{folder}/{v}'; new = os.path.exists(R + '/rally/main.rkt')
    env = dict(PLTADDONDIR=os.environ.get('ADDONS', '/tmp/addons') + '/' + v, LANG='C.UTF-8', RALLY_HOST='headless')
    for i in range(2):
        if 'small' in only: launch(v, 'small', 4, 'zz/small.rkt')
        if 'gallery' in only: launch(v, 'gallery', 4, 'rally-demo/gallery.rkt' if new else 'demo/gallery.rkt')
    if 'grid' in only: launch(v, 'grid', 10, 'zz/grid.rkt')
    if 'work' in only:
        steps = os.environ.get('STEPS'); o, e = run(['racket', R + '/zz/work.rkt'] + (['--only', steps] if steps else []), **env); got = 0
        for m in re.finditer(r'^\((\S+) ' + ' '.join([num] * 5) + r' \((.*)\)\)$', o, re.M):
            got += 1; say(v, 'work', step=m[1], median=float(m[2]), p95=float(m[3]), least=float(m[4]), kb=float(m[5]), opened=float(m[6]), proof=m[7])
        if got < (len(steps.split(',')) if steps else 15): say(v, 'work', failed=e[-600:])
    if 'rich' in only and v != '0.8':
        o, e = run(['racket', R + ('/rally-tools' if new else '/tools') + '/editor-bench.rkt', '--only', 'rich,rich-cell', '--keys', '60', '--report'], **env); got = 0
        for m in re.finditer(r'\(scenario (\S+)\) \(key-p50 ' + num + r'\) \(key-p95 ' + num, o): got += 1; say(v, 'rich', step=m[1], median=float(m[2]), p95=float(m[3]))
        if got < 2: say(v, 'rich', failed=(o + e)[-600:])
    if 'keys' in only and not mac:
        for lines in (30, 60000):
            o, e = run([here + '/keys.sh', R, str(lines), '50'])
            m = re.search(r'(\d+) of (\d+) letters seen; median ' + num + r' ms, a tenth under ' + num + r', nine tenths under ' + num, o)
            if m: say(v, 'keys', lines=lines, seen=int(m[1]), median=float(m[3]), low=float(m[4]), high=float(m[5]))
            else: say(v, 'keys', lines=lines, failed=(o + e)[-600:])
