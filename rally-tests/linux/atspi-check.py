# Reads the AT-SPI tree of the application named on the command line's process id and presses the
# button labelled OK through its AT-SPI action. Prints the tree, one node a line: role 'name' [states].
import sys, time, gi
gi.require_version('Atspi', '2.0')
from gi.repository import Atspi
pid = int(sys.argv[1])
desk = Atspi.get_desktop(0)
apps = [desk.get_child_at_index(i) for i in range(desk.get_child_count())]
app = next((a for a in apps if a.get_process_id() == pid), None)
if app is None:
    print('no application with pid', pid, [a.get_name() for a in apps]); sys.exit(1)
def walk(a, d=0):
    st = a.get_state_set()
    flags = [n for n in ('focused', 'checked', 'enabled', 'focusable') if st.contains(getattr(Atspi.StateType, n.upper()))]
    print('  ' * d + f"{a.get_role_name()} {a.get_name()!r} {flags}")
    for i in range(a.get_child_count()):
        walk(a.get_child_at_index(i), d + 1)
walk(app)
def find(a):
    if a.get_role_name() == 'push button' and a.get_name() == 'OK':
        return a
    for i in range(a.get_child_count()):
        r = find(a.get_child_at_index(i))
        if r: return r
b = find(app)
if b is None:
    print('no OK button'); sys.exit(1)
b.get_action_iface().do_action(0)
time.sleep(0.3)
