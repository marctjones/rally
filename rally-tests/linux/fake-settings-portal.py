# A stand-in for xdg-desktop-portal's Settings interface: color-scheme from argv, flipped on SIGUSR1. SIGUSR2 asks for
# more contrast and a violet accent, and the next one for neither.
import sys, signal
from gi.repository import Gio, GLib
XML = """<node><interface name='org.freedesktop.portal.Settings'>
<method name='Read'><arg type='s' direction='in'/><arg type='s' direction='in'/><arg type='v' direction='out'/></method>
<method name='ReadOne'><arg type='s' direction='in'/><arg type='s' direction='in'/><arg type='v' direction='out'/></method>
<signal name='SettingChanged'><arg type='s'/><arg type='s'/><arg type='v'/></signal></interface></node>"""
APPEARANCE = 'org.freedesktop.appearance'
state = {'color-scheme': GLib.Variant('u', int(sys.argv[1])), 'contrast': GLib.Variant('u', 0),
         'accent-color': GLib.Variant('(ddd)', (-1.0, -1.0, -1.0))}   # out of range: none
node = Gio.DBusNodeInfo.new_for_xml(XML)
conn = None
def call(c, sender, path, iface, method, params, inv):
    ns, key = params.unpack()
    if ns == APPEARANCE and key in state:
        v = state[key]
        inv.return_value(GLib.Variant('(v)', (GLib.Variant('v', v) if method == 'Read' else v,)))
    else:
        inv.return_dbus_error('org.freedesktop.portal.Error.NotFound', 'no such setting')
def acquired(c, name):
    global conn; conn = c
    c.register_object('/org/freedesktop/portal/desktop', node.interfaces[0], call, None, None)
def change(key, value):
    state[key] = value
    conn.emit_signal(None, '/org/freedesktop/portal/desktop', 'org.freedesktop.portal.Settings', 'SettingChanged',
                     GLib.Variant('(ssv)', (APPEARANCE, key, value)))
def flip():
    change('color-scheme', GLib.Variant('u', 2 if state['color-scheme'].unpack() == 1 else 1))
def stand_out():
    on = state['contrast'].unpack() == 0
    change('accent-color', GLib.Variant('(ddd)', (0.6, 0.2, 0.8) if on else (-1.0, -1.0, -1.0)))
    change('contrast', GLib.Variant('u', 1 if on else 0))
GLib.unix_signal_add(GLib.PRIORITY_DEFAULT, signal.SIGUSR1, lambda: (flip(), True)[1])
GLib.unix_signal_add(GLib.PRIORITY_DEFAULT, signal.SIGUSR2, lambda: (stand_out(), True)[1])
Gio.bus_own_name(Gio.BusType.SESSION, 'org.freedesktop.portal.Desktop', 0, None, acquired, None)
GLib.MainLoop().run()
