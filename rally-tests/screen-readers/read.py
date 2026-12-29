# Has a screen reader read the window of window.rkt: types real keys, one step of steps.txt after another, and writes what the
# reader says after each. orca.sh, voiceover.sh and nvda.ps1 start all that it needs, on a display or a machine of their own.
# Arguments: orca, voiceover or nvda; the file in which what is spoken arrives; steps.txt; where to write.
import re, subprocess, sys, time
reader, heard, steps, out = sys.argv[1], sys.argv[2], sys.argv[3], open(sys.argv[4], 'w', encoding='utf-8')

def log():
    try:
        return open(heard, encoding='utf-8', errors='replace').read()
    except FileNotFoundError:
        return ''

# ---- what was said, from the beginning, a list of phrases
def orca_said():
    return re.findall(r"SPEECH OUTPUT: '(.*?)' (?:\{|$)", log(), re.M | re.S)

def voiceover_said():       # voiceover.sh writes a line for each new last phrase
    return [l for l in log().split('\n') if l.strip()]

def nvda_said():            # NVDA's log says "Speaking [...]": texts, and commands to the voice, which are left out
    texts = lambda s: [a or b for a, b in re.findall(r"'((?:[^'\\]|\\.)*)'|\"((?:[^\"\\]|\\.)*)\"", s)]
    return [' | '.join(texts(s)) for s in re.findall(r"^Speaking (\[.*\])\r?$", log(), re.M)]

# ---- a key: its name as in steps.txt, with ctrl+ or shift+ before it
def orca_press(key):
    subprocess.run(['xdotool', 'key', key], check=True)

MAC = {'Tab': 48, 'space': 49, 'Return': 36, 'Escape': 53, 'Left': 123, 'Right': 124, 'Down': 125, 'Up': 126, 'Home': 115, 'End': 119, 'a': 0, 'x': 7}
def voiceover_press(key):
    *mods, name = key.split('+')
    if (mods, name) == (['ctrl'], 'Home'):      # the top of a text has another key there
        mods, name = ['cmd'], 'Up'
    using = {'ctrl': 'control down', 'shift': 'shift down', 'cmd': 'command down', 'alt': 'option down'}
    held = ' using {' + ', '.join(using[m] for m in mods) + '}' if mods else ''
    subprocess.run(['osascript', '-e', f'tell application "System Events" to key code {MAC[name]}{held}'], check=True)

WIN = {'Tab': 9, 'space': 32, 'Return': 13, 'Escape': 27, 'Left': 37, 'Up': 38, 'Right': 39, 'Down': 40, 'End': 35, 'Home': 36, 'a': 65, 'x': 88, 'ctrl': 17, 'shift': 16}
EXTENDED = {'Left', 'Up', 'Right', 'Down', 'End', 'Home'}
def nvda_press(key):
    import ctypes
    names = key.split('+')
    for up, order in ((0, names), (2, names[::-1])):
        for n in order:
            ctypes.windll.user32.keybd_event(WIN[n], ctypes.windll.user32.MapVirtualKeyW(WIN[n], 0), up | (1 if n in EXTENDED else 0), 0)
            time.sleep(0.03)

said, press = globals()[reader + '_said'], globals()[reader + '_press']

def quiet(seconds, most):       # until nothing new was said for so long
    last, since, end = len(said()), time.time(), time.time() + most
    while time.time() < end and time.time() - since < seconds:
        time.sleep(0.1)
        n = len(said())
        if n != last:
            last, since = n, time.time()

def write(what, phrases):
    text = what + '\n' + ''.join(f'    {p}\n' for p in phrases)
    out.write(text); out.flush()
    sys.stdout.buffer.write(text.encode('utf-8')); sys.stdout.flush()

quiet(3, 20)
write('The window opens', said())
for line in open(steps, encoding='utf-8'):
    what, *keys = line.rstrip('\n').split('\t')
    if keys and not what.startswith('#'):
        before = len(said())
        for k in keys:
            press(k)
            quiet(0.8, 4)
        quiet(1.5, 15)
        write(f"{what}  [{' '.join(keys)}]", said()[before:])
