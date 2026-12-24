# Asks an X11 window to close, as a window manager does for its close button (WM_DELETE_WINDOW). Argument: the window's id.
import ctypes, sys
from ctypes import byref, c_char_p, c_int, c_long, c_ulong, c_void_p
class ClientMessage(ctypes.Structure):
    _fields_ = [('type', c_int), ('serial', c_ulong), ('send_event', c_int), ('display', c_void_p), ('window', c_ulong),
                ('message_type', c_ulong), ('format', c_int), ('data', c_long * 5)]
class Event(ctypes.Union):
    _fields_ = [('client', ClientMessage), ('pad', c_long * 24)]
x = ctypes.CDLL('libX11.so.6')
x.XOpenDisplay.restype = c_void_p
x.XOpenDisplay.argtypes = [c_char_p]
x.XInternAtom.restype = c_ulong
x.XInternAtom.argtypes = [c_void_p, c_char_p, c_int]
x.XSendEvent.argtypes = [c_void_p, c_ulong, c_int, c_long, c_void_p]
x.XCloseDisplay.argtypes = [c_void_p]
display, window = x.XOpenDisplay(None), int(sys.argv[1])
event = Event()
event.client = ClientMessage(type=33, window=window, message_type=x.XInternAtom(display, b'WM_PROTOCOLS', 0), format=32)
event.client.data[0] = x.XInternAtom(display, b'WM_DELETE_WINDOW', 0)
x.XSendEvent(display, window, 0, 0, byref(event))
x.XCloseDisplay(display)
