# A stand-in for what a Linux desktop answers on the session bus, for service-checks.rkt. Its arguments say which of these it is:
#   portal        xdg-desktop-portal's Notification and Inhibit
#   server        the notification server, org.freedesktop.Notifications
#   screensaver   org.freedesktop.ScreenSaver
# It writes each call it gets as a line on its output, and does what a line on its input says:
#   press KEY ACTION     the person presses a notification's button
import sys, json
from gi.repository import Gio, GLib
kinds = sys.argv[1:]
conn = Gio.bus_get_sync(Gio.BusType.SESSION, None)
XML = """<node>
<interface name='org.freedesktop.portal.Notification'>
<method name='AddNotification'><arg type='s' direction='in'/><arg type='a{sv}' direction='in'/></method>
<method name='RemoveNotification'><arg type='s' direction='in'/></method>
<signal name='ActionInvoked'><arg type='s'/><arg type='s'/><arg type='av'/></signal>
<property name='version' type='u' access='read'/></interface>
<interface name='org.freedesktop.portal.Inhibit'>
<method name='Inhibit'><arg type='s' direction='in'/><arg type='u' direction='in'/><arg type='a{sv}' direction='in'/><arg type='o' direction='out'/></method>
<property name='version' type='u' access='read'/></interface>
<interface name='org.freedesktop.portal.Request'><method name='Close'/></interface>
<interface name='org.freedesktop.Notifications'>
<method name='GetCapabilities'><arg type='as' direction='out'/></method>
<method name='Notify'><arg type='s' direction='in'/><arg type='u' direction='in'/><arg type='s' direction='in'/><arg type='s' direction='in'/>
<arg type='s' direction='in'/><arg type='as' direction='in'/><arg type='a{sv}' direction='in'/><arg type='i' direction='in'/><arg type='u' direction='out'/></method>
<method name='CloseNotification'><arg type='u' direction='in'/></method></interface>
<interface name='org.freedesktop.ScreenSaver'>
<method name='Inhibit'><arg type='s' direction='in'/><arg type='s' direction='in'/><arg type='u' direction='out'/></method>
<method name='UnInhibit'><arg type='u' direction='in'/></method></interface>
</node>"""
node = Gio.DBusNodeInfo.new_for_xml(XML)
requests = 0
def say(*what):
    print(json.dumps(what), flush=True)
def call(c, sender, path, interface, method, arguments, invocation):
    global requests
    say(method, *arguments.unpack())
    if interface == 'org.freedesktop.portal.Inhibit':
        requests += 1
        handle = '/org/freedesktop/portal/desktop/request/%d' % requests
        c.register_object(handle, node.lookup_interface('org.freedesktop.portal.Request'), call, None, None)
        answer = GLib.Variant('(o)', (handle,))
    elif method == 'GetCapabilities': answer = GLib.Variant('(as)', (['actions', 'body'],))
    elif method in ('Notify', 'Inhibit'): answer = GLib.Variant('(u)', (7,))
    else: answer = None
    invocation.return_value(answer)
def serve(name, path, *interfaces):
    for i in interfaces:
        conn.register_object(path, node.lookup_interface(i), call, lambda *_: GLib.Variant('u', 2), None)
    Gio.bus_own_name_on_connection(conn, name, 0, None, None)
DESKTOP = '/org/freedesktop/portal/desktop'
if 'portal' in kinds: serve('org.freedesktop.portal.Desktop', DESKTOP, 'org.freedesktop.portal.Notification', 'org.freedesktop.portal.Inhibit')
if 'server' in kinds: serve('org.freedesktop.Notifications', '/org/freedesktop/Notifications', 'org.freedesktop.Notifications')
if 'screensaver' in kinds: serve('org.freedesktop.ScreenSaver', '/org/freedesktop/ScreenSaver', 'org.freedesktop.ScreenSaver')
loop = GLib.MainLoop()
def told(channel, condition):
    line = sys.stdin.readline().split()
    if not line: loop.quit(); return False
    if line[0] == 'press':
        conn.emit_signal(None, DESKTOP, 'org.freedesktop.portal.Notification', 'ActionInvoked', GLib.Variant('(ssav)', (line[1], line[2], [])))
    return True
GLib.io_add_watch(GLib.IOChannel.unix_new(0), GLib.PRIORITY_DEFAULT, GLib.IO_IN | GLib.IO_HUP, told)
def ready():
    # the names are owned once the bus has answered a call that came after
    conn.call_sync('org.freedesktop.DBus', '/', 'org.freedesktop.DBus', 'GetId', None, None, 0, -1, None)
    say('ready')
GLib.idle_add(ready)
loop.run()
