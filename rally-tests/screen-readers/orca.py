# Has Orca read the window of window.rkt and writes what it says after each key. It types real keys (xdotool), so it needs a
# display of its own; orca.sh starts all of that. Arguments: Orca's debug file, and where to write.
import re, subprocess, sys, time
debug, out = sys.argv[1], open(sys.argv[2], 'w')

def said():
    text = open(debug, encoding='utf-8', errors='replace').read()
    return re.findall(r"SPEECH OUTPUT: '(.*?)'(?: |$)", text, re.M | re.S)

def quiet(seconds=2.5, most=15):
    last, since, end = len(said()), time.time(), time.time() + most
    while time.time() < end and time.time() - since < seconds:
        time.sleep(0.1)
        n = len(said())
        if n != last:
            last, since = n, time.time()

def step(what, *keys):
    before = len(said())
    for k in keys:
        subprocess.run(['xdotool', 'key', k], check=True)
        quiet(0.8, 4)
    quiet()
    out.write(f"{what}\n")
    for s in said()[before:]:
        out.write(f"    {s}\n")
    out.flush()

TAB = 'Tab'
quiet(2)
out.write('The window opens\n' + ''.join(f'    {s}\n' for s in said()))
steps = [l.rstrip('\n').split('\t') for l in open(sys.argv[3])]
for s in steps:
    if s and s[0] and not s[0].startswith('#'):
        step(s[0] + ('  [' + ' '.join(s[1:]) + ']'), *s[1:])
