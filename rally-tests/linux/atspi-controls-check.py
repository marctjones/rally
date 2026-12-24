# Reads what AT-SPI says of the window named "Rally GTK control checks": each node's role, name, states,
# value and text. Arguments: the application's process id.
import sys, gi
gi.require_version('Atspi', '2.0')
from gi.repository import Atspi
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
frame = next(a for a in walk(app) if a.get_name() == 'Rally GTK control checks')
for a in walk(frame):
    st = a.get_state_set()
    flags = [n for n in ('checked', 'pressed', 'busy', 'horizontal', 'vertical', 'read_only') if st.contains(getattr(Atspi.StateType, n.upper()))]
    line = f"node {a.get_role_name()} {a.get_name()!r} {flags}"
    v = a.get_value_iface()
    if v:
        line += f" value {Atspi.Value.get_current_value(v):g} of {Atspi.Value.get_minimum_value(v):g}..{Atspi.Value.get_maximum_value(v):g} step {Atspi.Value.get_minimum_increment(v):g}"
    t = a.get_text_iface()
    if t:
        line += f" text {Atspi.Text.get_text(t, 0, Atspi.Text.get_character_count(t))!r}"
    if a.get_description():
        line += f" description {a.get_description()!r}"
    print(line)
# set the first slider, as a screen reader would
volume = next(a for a in walk(frame) if a.get_name() == 'Volume')
Atspi.Value.set_current_value(volume.get_value_iface(), 55)
