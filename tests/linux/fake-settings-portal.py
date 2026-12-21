# A stand-in for xdg-desktop-portal's Settings interface: color-scheme from argv, flipped on SIGUSR1.
import sys, signal
from gi.repository import Gio, GLib
XML = """<node><interface name='org.freedesktop.portal.Settings'>
<method name='Read'><arg type='s' direction='in'/><arg type='s' direction='in'/><arg type='v' direction='out'/></method>
<method name='ReadOne'><arg type='s' direction='in'/><arg type='s' direction='in'/><arg type='v' direction='out'/></method>
<signal name='SettingChanged'><arg type='s'/><arg type='s'/><arg type='v'/></signal></interface></node>"""
state = {'scheme': int(sys.argv[1])}
node = Gio.DBusNodeInfo.new_for_xml(XML)
conn = None
def call(c, sender, path, iface, method, params, inv):
    ns, key = params.unpack()
    if ns == 'org.freedesktop.appearance' and key == 'color-scheme':
        v = GLib.Variant('u', state['scheme'])
        inv.return_value(GLib.Variant('(v)', (GLib.Variant('v', v) if method == 'Read' else v,)))
    else:
        inv.return_dbus_error('org.freedesktop.portal.Error.NotFound', 'no such setting')
def acquired(c, name):
    global conn; conn = c
    c.register_object('/org/freedesktop/portal/desktop', node.interfaces[0], call, None, None)
def flip():
    state['scheme'] = 2 if state['scheme'] == 1 else 1
    conn.emit_signal(None, '/org/freedesktop/portal/desktop', 'org.freedesktop.portal.Settings', 'SettingChanged',
                     GLib.Variant('(ssv)', ('org.freedesktop.appearance', 'color-scheme', GLib.Variant('u', state['scheme']))))
    return False
GLib.unix_signal_add(GLib.PRIORITY_DEFAULT, signal.SIGUSR1, lambda: (flip(), True)[1])
Gio.bus_own_name(Gio.BusType.SESSION, 'org.freedesktop.portal.Desktop', 0, None, acquired, None)
GLib.MainLoop().run()
