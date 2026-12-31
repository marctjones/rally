# Reads what AT-SPI says of the window named "Rally GTK control checks": each node's role, name, states,
# value and text. Arguments: the application's process id.
import sys, time, gi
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
    flags = [n for n in ('checked', 'pressed', 'busy', 'horizontal', 'vertical', 'read_only', 'multiselectable', 'indeterminate', 'required') if st.contains(getattr(Atspi.StateType, n.upper()))]
    line = f"node {a.get_role_name()} {a.get_name()!r} {flags}"
    v = a.get_value_iface()
    if v:
        line += f" value {Atspi.Value.get_current_value(v):g} of {Atspi.Value.get_minimum_value(v):g}..{Atspi.Value.get_maximum_value(v):g} step {Atspi.Value.get_minimum_increment(v):g}"
    t = a.get_text_iface()
    if t:
        line += f" text {Atspi.Text.get_text(t, 0, Atspi.Text.get_character_count(t))!r}"
    level = (a.get_attributes() or {}).get('level')
    if level:
        line += f" level {level}"
    if a.get_description():
        line += f" description {a.get_description()!r}"
    print(line)
# set the first slider, as a screen reader would
volume = next(a for a in walk(frame) if a.get_name() == 'Volume')
Atspi.Value.set_current_value(volume.get_value_iface(), 55)
# choose three rows and let go of the first
files = next(a for a in walk(frame) if a.get_name() == 'Files')
def settled(n):
    for _ in range(100):
        if files.get_selection_iface().get_n_selected_children() == n:
            return
        time.sleep(0.05)
    print('selected', files.get_selection_iface().get_n_selected_children(), 'and not', n)
for i in range(3):
    files.get_selection_iface().select_child(i)
    settled(i + 1)
files.get_selection_iface().deselect_selected_child(0)
settled(2)
# a reader goes from row to row of a list that shows a few of them: each one is found in the list, and scrolls into view
def row(n):
    for _ in range(200):
        for k in (many.get_child_at_index(i) for i in range(many.get_child_count())):
            if k and k.get_name() == f'Row {n}':
                return k
        time.sleep(0.01)
        many.clear_cache()
many = next(a for a in walk(frame) if a.get_name() == 'Many')
for n in range(1, 101):
    k = row(n)
    if k is None:
        print('no row', n); break
    k.get_component_iface().scroll_to(Atspi.ScrollType.ANYWHERE)
else:
    print('walked to row', n)
# close the tab
next(a for a in walk(frame) if a.get_name() == 'Close Tab').get_action_iface().do_action(0)
