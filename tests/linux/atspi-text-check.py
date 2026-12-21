# Reads what AccessKit gives AT-SPI beyond names and roles: text, caret and selection, relations and a
# live region's announcements. Argument: the application's process id. Prints "listening" once it can
# hear announcements, then what it heard when the caller writes a line to its stdin (the caller changes
# the live text in between).
import sys, threading, gi
gi.require_version('Atspi', '2.0')
from gi.repository import Atspi, GLib
pid = int(sys.argv[1])
desk = Atspi.get_desktop(0)
app = next((a for a in (desk.get_child_at_index(i) for i in range(desk.get_child_count()))
            if a.get_process_id() == pid), None)
if app is None:
    print('no application with pid', pid); sys.exit(1)
def walk(a):
    yield a
    for i in range(a.get_child_count()):
        yield from walk(a.get_child_at_index(i))
frame = next(a for a in walk(app) if a.get_name() == 'Rally GTK text checks')
for a in walk(frame):
    print(f"node {a.get_role_name()} {a.get_name()!r}")
    for r in a.get_relation_set():
        print(f"  relation {r.get_relation_type().value_nick} {[r.get_target(i).get_name() for i in range(r.get_n_targets())]}")
    if a.get_role_name() == 'entry':
        t = a.get_text_iface()
        n = Atspi.Text.get_character_count(t)
        print(f"  text {Atspi.Text.get_text(t, 0, n)!r} characters {n} caret {Atspi.Text.get_caret_offset(t)}")
        for i in range(Atspi.Text.get_n_selections(t)):
            s = Atspi.Text.get_selection(t, i)
            print(f"  selection {s.start_offset} {s.end_offset}")
        # ask the application to move its selection, as a screen reader would
        if Atspi.Text.get_n_selections(t):
            Atspi.Text.set_selection(t, 0, 0, 2)
        else:
            Atspi.Text.add_selection(t, 0, 2)
loop = GLib.MainLoop()
heard = []
def on_announcement(e):
    heard.append(e.any_data)
listener = Atspi.EventListener.new(on_announcement)
listener.register('object:announcement')
def done():
    sys.stdin.readline()
    GLib.timeout_add(1000, loop.quit)
threading.Thread(target=done, daemon=True).start()
print('listening', flush=True)
loop.run()
print('announced', heard)
