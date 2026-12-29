# sum.py FOLDER-OF-ROUNDS...   medians in ms of each app and variant, and the parts of a key within Rally
import csv, glob, os, re, sys, statistics as st, collections
def med(l): return f"{st.median(l):6.2f}" if l else "     -"
def p90(l): return f"{sorted(l)[int(.9*len(l))]:6.1f}" if l else "     -"
data = collections.defaultdict(lambda: collections.defaultdict(list)); rounds = collections.defaultdict(list)
def marks(f):
    out = []
    if os.path.exists(f):
        for line in open(f):
            m = re.match(r'\((\S+) (.*)\)', line.strip())
            if m: out.append((m[1], [float(x) for x in m[2].split()]))
    return sorted(out, key=lambda m: m[1][0])
for d in sys.argv[1:]:
    for f in sorted(glob.glob(d + '/*.csv')):
        name = os.path.basename(f)[:-4]; k = data[name]; ms = marks(f[:-4] + '.marks'); mine = []
        for row in csv.DictReader(open(f)):
            sent, shown, seen = (float(row[c]) for c in ('sent', 'shown', 'seen'))
            k['shown'].append(1e3 * (shown - sent)); k['seen'].append(1e3 * (seen - sent)); mine.append(1e3 * (shown - sent))
            at, prev = {}, None
            inside = [m for m in ms if sent <= m[1][0] <= sent + .1]
            for n, v in inside:
                if n not in at and (n == 'key' or 'key' in at): at[n] = v
            if 'contents' not in at: continue
            def step(name, a, b):
                if a in at and b in at: k[name].append(1e3 * (at[b][0] - at[a][0]))
            k['polls'].append(at['frame'][1] if len(at['frame']) > 1 else 0); k['poll-ms'].append(at['frame'][2] if len(at['frame']) > 1 else 0)
            step('dispatch', 'key', 'dispatched'); step('typed', 'dispatched', 'edited'); step('to-frame', 'edited', 'frame')
            step('to-turn', 'send', 'turn'); step('turn', 'turn', 'turned'); step('answer', 'turned', 'answered')
            k['arrive'].append(1e3 * (at['key'][0] - sent))
            step('edit', 'key', 'frame'); step('layout', 'frame', 'laid'); step('paint', 'laid', 'painted')
            step('encode', 'painted', 'committed'); step('wait', 'committed', 'copied'); step('put', 'copied' if 'copied' in at else 'painted', 'contents'); step('to-sleep', 'contents', 'sleep')
            k['inside'].append(1e3 * (at['contents'][0] - sent)); k['after'].append(1e3 * (shown - at['contents'][0]))
            if 'copied' in at and at['copied'][3] > 0: k['gpu-ran'].append(1e3 * (at['copied'][3] - at['copied'][2]))
        rounds[name].append(med(mine).strip())
cols = ['arrive', 'dispatch', 'typed', 'to-turn', 'turn', 'answer', 'to-frame', 'polls', 'poll-ms', 'layout', 'paint', 'encode', 'wait', 'gpu-ran', 'put', 'to-sleep', 'inside', 'after']
print(f"{'':22}{'n':>4} {'shown':>6} {'90%':>6} {'seen':>6} | " + ' '.join(f'{c[:8]:>8}' for c in cols) + ' | medians of the rounds')
for name in sorted(data):
    k = data[name]
    print(f"{name:22}{len(k['shown']):4} {med(k['shown'])} {p90(k['shown'])} {med(k['seen'])} | " + ' '.join(f'{med(k[c]):>8}' for c in cols) + ' | ' + ' '.join(rounds[name]))
