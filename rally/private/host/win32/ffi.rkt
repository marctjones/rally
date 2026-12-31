#lang racket/base
;; The Win32 calls the Windows backend makes (layer 3), through Racket's FFI: user32 (windows,
;; messages, menus, the clipboard), gdi32 (the window's pixels), imm32 (input methods), comdlg32
;; (file dialogs), comctl32's task dialog (alerts), ole32 and shell32 (the folder dialog), dwmapi (the
;; dark title bar, the compositor's refresh), advapi32 (the light/dark setting) and kernel32. 64-bit
;; Windows only (x64 and ARM64): handles are pointers, WPARAM and LPARAM pointer-sized integers.
;;
;; On another OS the libraries are absent and every binding raises when called, so the module
;; still loads (the layering test and `raco make` read it everywhere).
(require "../../../platform/private/system-library.rkt" ffi/unsafe ffi/unsafe/define "../native/callback.rkt")
(provide (all-defined-out) define-abi-fact c-type)

(define windows? (eq? (system-type 'os) 'windows))
(define (lib name) (and windows? (system-library name)))
(define user32 (lib "user32"))
(define gdi32 (lib "gdi32"))
(define kernel32 (lib "kernel32"))
(define imm32 (lib "imm32"))
(define comdlg32 (lib "comdlg32"))
(define ole32 (lib "ole32"))
(define shell32 (lib "shell32"))
(define dwmapi (lib "dwmapi"))
(define shcore (lib "shcore"))
(define advapi32 (lib "advapi32"))
(define-ffi-definer define-user32 user32 #:default-make-fail make-not-available)
(define-ffi-definer define-gdi32 gdi32 #:default-make-fail make-not-available)
(define-ffi-definer define-kernel32 kernel32 #:default-make-fail make-not-available)
(define-ffi-definer define-imm32 imm32 #:default-make-fail make-not-available)
(define-ffi-definer define-comdlg32 comdlg32 #:default-make-fail make-not-available)
(define-ffi-definer define-ole32 ole32 #:default-make-fail make-not-available)
(define-ffi-definer define-shell32 shell32 #:default-make-fail make-not-available)
(define-ffi-definer define-dwmapi dwmapi #:default-make-fail make-not-available)
(define-ffi-definer define-shcore shcore #:default-make-fail make-not-available)
(define-ffi-definer define-advapi32 advapi32 #:default-make-fail make-not-available)

;; Structures are allocated where the collector never moves them ('atomic-interior): a call that
;; sends a message runs the window procedure, which may collect, while Windows holds the pointer.
;; For the same reason, strings handed to such calls are wide-string's, not _string/utf-16.
;; A call that waits (a dialog, a refresh) is made on an OS thread of its own (dialogs.rkt, backend.rkt) and
;; is #:blocking?, so the collector does not wait for it.

;; ---- types ------------------------------------------------------------------------------------------
;; 64-bit Windows has one calling convention; Chez rejects __stdcall there
(define-syntax-rule (_wfun arg ...) (_fun arg ...))
(define _HANDLE _pointer)
(define _HWND _pointer) (define _HDC _pointer) (define _HMENU _pointer) (define _HBITMAP _pointer)
(define _HGDIOBJ _pointer) (define _HINSTANCE _pointer) (define _HIMC _pointer) (define _HGLOBAL _pointer)
(define _UINT _uint32) (define _DWORD _uint32) (define _WORD _uint16) (define _LONG _int32)
(define _BOOL _int) (define _ATOM _uint16) (define _HRESULT _int32) (define _ULONG _uint32)
(define _WPARAM _uintptr) (define _LPARAM _intptr) (define _LRESULT _intptr)
(define _LPCWSTR _string/utf-16)

(define-cstruct _POINT ([x _LONG] [y _LONG]) #:malloc-mode 'atomic-interior)
(define-cstruct _RECT ([left _LONG] [top _LONG] [right _LONG] [bottom _LONG]) #:malloc-mode 'atomic-interior)
(define-cstruct _MSG ([hwnd _HWND] [message _UINT] [wParam _WPARAM] [lParam _LPARAM] [time _DWORD]
                      [pt _POINT]) #:malloc-mode 'atomic-interior)
;; the types of callbacks, each with what one answers when it raises (host/native/callback.rkt)
(define wndproc-type (callback-type (c-type "WNDPROC" (_wfun #:atomic? #t _HWND _UINT _WPARAM _LPARAM -> _LRESULT)) 0))
(define-cstruct _WNDCLASSEXW ([cbSize _UINT] [style _UINT] [lpfnWndProc _fpointer] [cbClsExtra _int]
                              [cbWndExtra _int] [hInstance _HINSTANCE] [hIcon _pointer] [hCursor _pointer]
                              [hbrBackground _pointer] [lpszMenuName _pointer] [lpszClassName _pointer]
                              [hIconSm _pointer]) #:malloc-mode 'atomic-interior)
(define-cstruct _PAINTSTRUCT ([hdc _HDC] [fErase _BOOL] [rcPaint _RECT] [fRestore _BOOL] [fIncUpdate _BOOL]
                              [rgbReserved (_array _byte 32)]) #:malloc-mode 'atomic-interior)
(define-cstruct _BITMAPINFOHEADER ([biSize _DWORD] [biWidth _LONG] [biHeight _LONG] [biPlanes _WORD]
                                   [biBitCount _WORD] [biCompression _DWORD] [biSizeImage _DWORD]
                                   [biXPelsPerMeter _LONG] [biYPelsPerMeter _LONG] [biClrUsed _DWORD]
                                   [biClrImportant _DWORD]) #:malloc-mode 'atomic-interior)
(define-cstruct _MINMAXINFO ([ptReserved _POINT] [ptMaxSize _POINT] [ptMaxPosition _POINT] [ptMinTrackSize _POINT]
                             [ptMaxTrackSize _POINT]) #:malloc-mode 'atomic-interior)
(define-cstruct _WINDOWPLACEMENT ([length _UINT] [flags _UINT] [showCmd _UINT] [ptMinPosition _POINT] [ptMaxPosition _POINT]
                                  [rcNormalPosition _RECT]) #:malloc-mode 'atomic-interior)
(define-cstruct _ICONINFO ([fIcon _BOOL] [xHotspot _DWORD] [yHotspot _DWORD] [hbmMask _HBITMAP] [hbmColor _HBITMAP])
  #:malloc-mode 'atomic-interior)
(define-cstruct _TRACKMOUSEEVENT ([cbSize _DWORD] [dwFlags _DWORD] [hwndTrack _HWND] [dwHoverTime _DWORD]) #:malloc-mode 'atomic-interior)
;; What a data object is asked for and gives (drag.rkt, promised.rkt). hGlobal: or a stream or a storage, as tymed says
(define-cstruct _FORMATETC ([cfFormat _uint16] [ptd _pointer] [dwAspect _DWORD] [lindex _LONG] [tymed _DWORD]) #:malloc-mode 'atomic-interior)
(define-cstruct _STGMEDIUM ([tymed _DWORD] [hGlobal _pointer] [pUnkForRelease _pointer]) #:malloc-mode 'atomic-interior)
(define-cstruct _COMPOSITIONFORM ([dwStyle _DWORD] [ptCurrentPos _POINT] [rcArea _RECT]) #:malloc-mode 'atomic-interior)
(define-cstruct _CANDIDATEFORM ([dwIndex _DWORD] [dwStyle _DWORD] [ptCurrentPos _POINT] [rcArea _RECT]) #:malloc-mode 'atomic-interior)
(define-cstruct _MENUITEMINFOW ([cbSize _UINT] [fMask _UINT] [fType _UINT] [fState _UINT] [wID _UINT]
                                [hSubMenu _HMENU] [hbmpChecked _pointer] [hbmpUnchecked _pointer]
                                [dwItemData _uintptr] [dwTypeData _pointer] [cch _UINT] [hbmpItem _pointer]) #:malloc-mode 'atomic-interior)
(define-cstruct _OPENFILENAMEW ([lStructSize _DWORD] [hwndOwner _HWND] [hInstance _HINSTANCE]
                                [lpstrFilter _pointer] [lpstrCustomFilter _pointer] [nMaxCustFilter _DWORD]
                                [nFilterIndex _DWORD] [lpstrFile _pointer] [nMaxFile _DWORD]
                                [lpstrFileTitle _pointer] [nMaxFileTitle _DWORD] [lpstrInitialDir _pointer]
                                [lpstrTitle _pointer] [Flags _DWORD] [nFileOffset _WORD] [nFileExtension _WORD]
                                [lpstrDefExt _pointer] [lCustData _LPARAM] [lpfnHook _pointer]
                                [lpTemplateName _pointer] [pvReserved _pointer] [dwReserved _DWORD]
                                [FlagsEx _DWORD]) #:malloc-mode 'atomic-interior)
;; commctrl.h declares the task dialog's structures inside pshpack1.h: byte-packed
(define-cstruct _TASKDIALOG_BUTTON ([nButtonID _int] [pszButtonText _pointer]) #:alignment 1 #:malloc-mode 'atomic-interior)
(define-cstruct _TASKDIALOGCONFIG ([cbSize _UINT] [hwndParent _HWND] [hInstance _HINSTANCE] [dwFlags _int]
                                   [dwCommonButtons _int] [pszWindowTitle _pointer] [hMainIcon _pointer]
                                   [pszMainInstruction _pointer] [pszContent _pointer] [cButtons _UINT]
                                   [pButtons _pointer] [nDefaultButton _int] [cRadioButtons _UINT]
                                   [pRadioButtons _pointer] [nDefaultRadioButton _int]
                                   [pszVerificationText _pointer] [pszExpandedInformation _pointer]
                                   [pszExpandedControlText _pointer] [pszCollapsedControlText _pointer]
                                   [hFooterIcon _pointer] [pszFooter _pointer] [pfCallback _pointer]
                                   [lpCallbackData _intptr] [cxWidth _UINT])
  #:alignment 1 #:malloc-mode 'atomic-interior)
(define-cstruct _ACTCTXW ([cbSize _ULONG] [dwFlags _DWORD] [lpSource _pointer] [wProcessorArchitecture _uint16]
                          [wLangId _uint16] [lpAssemblyDirectory _pointer] [lpResourceName _pointer]
                          [lpApplicationName _pointer] [hModule _pointer]) #:malloc-mode 'atomic-interior)

;; ---- constants --------------------------------------------------------------------------------------
(define WM_CREATE #x0001) (define WM_DESTROY #x0002) (define WM_MOVE #x0003) (define WM_SIZE #x0005) (define WM_SETFOCUS #x0007)
(define WM_KILLFOCUS #x0008) (define WM_PAINT #x000F) (define WM_CLOSE #x0010) (define WM_ERASEBKGND #x0014)
(define WM_GETMINMAXINFO #x0024) (define WM_SETICON #x0080) (define ICON_SMALL 0) (define ICON_BIG 1)
(define WM_SETTINGCHANGE #x001A) (define WM_SYSCOLORCHANGE #x0015) (define WM_THEMECHANGED #x031A) (define WM_DWMCOLORIZATIONCOLORCHANGED #x0320) (define WM_SETCURSOR #x0020) (define WM_GETOBJECT #x003D)
(define WM_KEYDOWN #x0100) (define WM_KEYUP #x0101) (define WM_CHAR #x0102) (define WM_DEADCHAR #x0103)
(define WM_SYSKEYDOWN #x0104) (define WM_SYSKEYUP #x0105) (define WM_SYSCHAR #x0106)
(define WM_IME_STARTCOMPOSITION #x010D) (define WM_IME_ENDCOMPOSITION #x010E) (define WM_IME_COMPOSITION #x010F)
(define WM_TIMER #x0113)
(define WM_MOUSEMOVE #x0200) (define WM_LBUTTONDOWN #x0201) (define WM_LBUTTONUP #x0202)
(define WM_RBUTTONDOWN #x0204) (define WM_RBUTTONUP #x0205) (define WM_MBUTTONDOWN #x0207)
(define WM_MBUTTONUP #x0208) (define WM_MOUSEWHEEL #x020A) (define WM_MOUSEHWHEEL #x020E)
(define WM_MOUSEACTIVATE #x0021) (define MA_NOACTIVATE 3) (define WM_NCLBUTTONDOWN #x00A1)
(define WM_POINTERUPDATE #x0245) (define WM_POINTERDOWN #x0246) (define WM_POINTERUP #x0247)
(define WM_POINTERLEAVE #x024A) (define WM_POINTERACTIVATE #x024B) (define WM_POINTERCAPTURECHANGED #x024C) (define PA_NOACTIVATE 3)
(define PT_TOUCH 2) (define PT_PEN 3)
(define WM_ENTERSIZEMOVE #x0231) (define WM_EXITSIZEMOVE #x0232)
(define WM_ENTERMENULOOP #x0211) (define WM_EXITMENULOOP #x0212)
(define WM_IME_SETCONTEXT #x0281) (define WM_MOUSELEAVE #x02A3) (define WM_DPICHANGED #x02E0)
(define SIZE_MINIMIZED 1)
(define WM_APP #x8000)
(define WS_OVERLAPPEDWINDOW #x00CF0000) (define WS_EX_APPWINDOW #x00040000)
(define WS_EX_TOOLWINDOW #x00000080) (define WS_EX_LAYERED #x00080000) (define WS_EX_NOACTIVATE #x08000000)
(define WS_THICKFRAME #x00040000) (define WS_MINIMIZEBOX #x00020000) (define WS_MAXIMIZEBOX #x00010000)
(define CW_USEDEFAULT (- (expt 2 31)))
(define CS_HREDRAW 2) (define CS_VREDRAW 1) (define CS_OWNDC #x20)
(define SW_SHOWNORMAL 1) (define SW_SHOWMAXIMIZED 3) (define SW_RESTORE 9) (define SW_SHOWNOACTIVATE 4)
(define SWP_NOZORDER 4) (define SWP_NOACTIVATE #x10) (define SWP_NOMOVE 2) (define SWP_NOSIZE 1) (define SWP_NOOWNERZORDER #x200)
(define PM_REMOVE 1) (define QS_ALLINPUT #x1CFF)   ; fingers and pens too, since Windows 8
(define SRCCOPY #x00CC0020) (define BI_RGB 0) (define DIB_RGB_COLORS 0)
(define TME_LEAVE 2)
(define MK_SHIFT 4) (define MK_CONTROL 8) (define MK_LBUTTON 1) (define MK_RBUTTON 2) (define MK_MBUTTON #x10)
(define VK_LBUTTON 1) (define VK_SHIFT #x10) (define VK_CONTROL #x11) (define VK_MENU #x12) (define VK_LWIN #x5B) (define VK_RWIN #x5C)
(define VK_PROCESSKEY #xE5) (define VK_F4 #x73) (define VK_F10 #x79) (define VK_RMENU #xA5)
(define MAPVK_VK_TO_CHAR 2)
(define GCS_COMPSTR #x0008) (define GCS_COMPATTR #x0010) (define GCS_CURSORPOS #x0080) (define GCS_RESULTSTR #x0800)
(define ATTR_TARGET_CONVERTED 1) (define ATTR_TARGET_NOTCONVERTED 3)
(define CFS_POINT 2) (define CFS_EXCLUDE #x80) (define IACE_DEFAULT #x10)
(define ISC_SHOWUICOMPOSITIONWINDOW #x80000000)
(define CF_UNICODETEXT 13) (define CF_DIB 8) (define CF_HDROP 15) (define GMEM_MOVEABLE 2)
(define MF_STRING 0) (define MF_GRAYED 1) (define MF_CHECKED 8) (define MF_POPUP #x10)
(define MF_SEPARATOR #x800) (define MIIM_BITMAP #x80) (define MFT_STRING 0)
(define GR_GDIOBJECTS 0) (define GR_USEROBJECTS 1)
(define OFN_OVERWRITEPROMPT 2) (define OFN_HIDEREADONLY 4) (define OFN_NOCHANGEDIR 8)
(define OFN_ALLOWMULTISELECT #x200) (define OFN_PATHMUSTEXIST #x800) (define OFN_FILEMUSTEXIST #x1000)
(define OFN_EXPLORER #x80000)
(define TDF_ALLOW_DIALOG_CANCELLATION 8) (define TDF_POSITION_RELATIVE_TO_WINDOW #x1000) (define IDCANCEL 2)
(define DWMWA_USE_IMMERSIVE_DARK_MODE 20)
(define HKEY_CURRENT_USER #x-7FFFFFFF)        ; (HKEY)(LONG)0x80000001, sign-extended
(define RRF_RT_REG_DWORD #x10)
(define DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2 -4)
(define ACTCTX_FLAG_RESOURCE_NAME_VALID 8)
(define IDC_ARROW 32512) (define IDC_IBEAM 32513) (define IDC_CROSS 32515) (define IDC_SIZEALL 32646)
(define IDC_SIZEWE 32644) (define IDC_SIZENS 32645) (define IDC_NO 32648) (define IDC_HAND 32649) (define HTCLIENT 1) (define HTERROR -2)
(define HWND_MESSAGE -3)

;; ---- user32 -----------------------------------------------------------------------------------------
(define-user32 RegisterClassExW (_wfun _WNDCLASSEXW-pointer -> _ATOM))
(define-user32 CreateWindowExW (_wfun _DWORD _pointer _pointer _DWORD _int _int _int _int _intptr _HMENU _HINSTANCE _pointer -> _HWND))
(define-user32 DestroyWindow (_wfun _HWND -> _BOOL))
(define-user32 DefWindowProcW (_wfun _HWND _UINT _WPARAM _LPARAM -> _LRESULT))
(define-user32 ShowWindow (_wfun _HWND _int -> _BOOL))
(define-user32 IsWindowVisible (_wfun _HWND -> _BOOL))
(define-user32 FindWindowExW (_wfun _HWND _HWND _pointer _pointer -> _HWND))   ; parent, after, class, title
(define-user32 GetWindowThreadProcessId (_wfun _HWND _pointer -> _DWORD))
(define-user32 SetWindowTextW (_wfun _HWND _pointer -> _BOOL))
(define-user32 SetWindowPos (_wfun _HWND _intptr _int _int _int _int _UINT -> _BOOL))
(define-user32 GetClientRect (_wfun _HWND _RECT-pointer -> _BOOL))
;; displays and full screen
(define-cstruct _MONITORINFO ([cbSize _DWORD] [rcMonitor _RECT] [rcWork _RECT] [dwFlags _DWORD]) #:malloc-mode 'atomic-interior)
(define MONITORINFOF_PRIMARY 1)
(define-user32 MonitorFromRect (_wfun _RECT-pointer _DWORD -> _pointer))
(define-user32 MonitorFromWindow (_wfun _HWND _DWORD -> _pointer))
(define MONITOR_DEFAULTTONEAREST 2)
;; the monitor's effective DPI, or #f
(define-shcore GetDpiForMonitor (_wfun _pointer (_int = 0) (x : (_ptr o _UINT atomic-interior)) (y : (_ptr o _UINT atomic-interior))
                                       -> (r : _HRESULT) -> (and (zero? r) x)))
(define-user32 GetWindowPlacement (_wfun _HWND _WINDOWPLACEMENT-pointer -> _BOOL))
(define-user32 IsZoomed (_wfun _HWND -> _BOOL))
(define-user32 IsIconic (_wfun _HWND -> _BOOL))
(define-user32 EnableWindow (_wfun _HWND _BOOL -> _BOOL))
(define-user32 IsWindowEnabled (_wfun _HWND -> _BOOL))
(define-user32 SetForegroundWindow (_wfun _HWND -> _BOOL))
(define-user32 CreateIconIndirect (_wfun _ICONINFO-pointer -> _pointer))
(define-user32 DestroyIcon (_wfun _pointer -> _BOOL))
(define monitor-enum-type (callback-type (c-type "MONITORENUMPROC" (_wfun #:atomic? #t _pointer _pointer _pointer _LPARAM -> _BOOL)) 1))
(define-user32 EnumDisplayMonitors (_wfun _pointer _pointer _fpointer _LPARAM -> _BOOL))
(define-user32 GetMonitorInfoW (_wfun _pointer _MONITORINFO-pointer -> _BOOL))
(define-user32 GetWindowRect (_wfun _HWND _RECT-pointer -> _BOOL))
(define-user32 GetWindowLongPtrW (_wfun _HWND _int -> _intptr))
(define-user32 SetWindowLongPtrW (_wfun _HWND _int _intptr -> _intptr))
(define GWL_STYLE -16) (define WS_POPUP #x80000000) (define WS_VISIBLE #x10000000)
(define SWP_FRAMECHANGED #x20) (define HWND_TOP 0)
(define-user32 AdjustWindowRectExForDpi (_wfun _RECT-pointer _DWORD _BOOL _DWORD _UINT -> _BOOL))
(define-user32 GetDpiForWindow (_wfun _HWND -> _UINT))
(define-user32 GetDpiForSystem (_wfun -> _UINT))
(define-user32 SetProcessDpiAwarenessContext (_wfun _intptr -> _BOOL))
(define-user32 SetThreadDpiAwarenessContext (_wfun _intptr -> _intptr))
(define-user32 GetThreadDpiAwarenessContext (_wfun -> _intptr))
(define-user32 GetAwarenessFromDpiAwarenessContext (_wfun _intptr -> _int))
(define-user32 InvalidateRect (_wfun _HWND _RECT-pointer/null _BOOL -> _BOOL))
(define-user32 UpdateWindow (_wfun _HWND -> _BOOL))
(define-user32 BeginPaint (_wfun _HWND _PAINTSTRUCT-pointer -> _HDC))
(define-user32 EndPaint (_wfun _HWND _PAINTSTRUCT-pointer -> _BOOL))
(define-user32 PeekMessageW (_wfun _MSG-pointer _HWND _UINT _UINT _UINT -> _BOOL))
(define-user32 TranslateMessage (_wfun _MSG-pointer -> _BOOL))
(define-user32 DispatchMessageW (_wfun _MSG-pointer -> _LRESULT))
(define-user32 GetQueueStatus (_wfun _UINT -> _DWORD))
(define-user32 PostMessageW (_wfun _HWND _UINT _WPARAM _LPARAM -> _BOOL))
(define-user32 PostThreadMessageW (_wfun _DWORD _UINT _WPARAM _LPARAM -> _BOOL))
(define-user32 PostQuitMessage (_wfun _int -> _void))
(define WM_QUIT #x0012) (define PM_NOREMOVE 0)
(define-user32 SendMessageW (_wfun _HWND _UINT _WPARAM _LPARAM -> _LRESULT))
;; no callback: the timer's WM_TIMER comes to the window
(define-user32 SetTimer (_wfun _HWND _uintptr _UINT _pointer -> _uintptr))
(define-user32 KillTimer (_wfun _HWND _uintptr -> _BOOL))
(define-user32 GetKeyState (_wfun _int -> _int16))
(define-user32 MapVirtualKeyW (_wfun _UINT _UINT -> _UINT))
(define-user32 ToUnicode (_wfun _UINT _UINT _bytes _pointer _int _UINT -> _int))
(define-user32 SetCapture (_wfun _HWND -> _HWND))
(define-user32 ReleaseCapture (_wfun -> _BOOL))
(define-user32 GetCapture (_wfun -> _HWND))
(define-user32 TrackMouseEvent (_wfun _TRACKMOUSEEVENT-pointer -> _BOOL))
(define-user32 ScreenToClient (_wfun _HWND _POINT-pointer -> _BOOL))
(define-user32 ClientToScreen (_wfun _HWND _POINT-pointer -> _BOOL))
(define-user32 GetCursorPos (_wfun _POINT-pointer -> _BOOL))
(define-user32 WindowFromPoint (_wfun _POINT -> _HWND))
;; a pointer's number, and where what is known of it goes
(define-user32 GetPointerType (_wfun _DWORD _pointer -> _BOOL))
(define-user32 GetPointerPenInfo (_wfun _DWORD _pointer -> _BOOL))
(define-user32 GetPointerTouchInfo (_wfun _DWORD _pointer -> _BOOL))
;; window, screen context, corner, size (a SIZE is two longs, as a POINT), what to show: context and corner; colour, BLENDFUNCTION, flags
(define-user32 UpdateLayeredWindow (_wfun _HWND _HDC _POINT-pointer _POINT-pointer _HDC _POINT-pointer _DWORD _pointer _DWORD -> _BOOL))
(define ULW_ALPHA 2)
(define-user32 SetFocus (_wfun _HWND -> _HWND))
(define-user32 GetFocus (_wfun -> _HWND))
(define-user32 GetDoubleClickTime (_wfun -> _UINT))
(define-user32 GetSystemMetricsForDpi (_wfun _int _UINT -> _int))
(define-user32 LoadCursorW (_wfun _pointer _intptr -> _pointer))
(define-user32 SetCursor (_wfun _pointer -> _pointer))
(define-user32 GetGuiResources (_wfun _HANDLE _DWORD -> _DWORD))
(define-user32 CreatePopupMenu (_wfun -> _HMENU))
(define-user32 DestroyMenu (_wfun _HMENU -> _BOOL))
(define-user32 GetSystemMetrics (_wfun _int -> _int))
(define-user32 GetSysColor (_wfun _int -> _DWORD))
(define-user32 SystemParametersInfoW (_wfun _UINT _UINT _pointer _UINT -> _BOOL))
(define-user32 AppendMenuW (_wfun _HMENU _UINT _uintptr _LPCWSTR -> _BOOL))
(define-user32 GetMenuItemCount (_wfun _HMENU -> _int))
(define-user32 SetMenuItemInfoW (_wfun _HMENU _UINT _BOOL _MENUITEMINFOW-pointer -> _BOOL))
(define-user32 OpenClipboard (_wfun _HWND -> _BOOL))
(define-user32 CloseClipboard (_wfun -> _BOOL))
(define-user32 EmptyClipboard (_wfun -> _BOOL))
(define-user32 GetClipboardData (_wfun _UINT -> _HANDLE))
(define-user32 SetClipboardData (_wfun _UINT _HANDLE -> _HANDLE))
(define-user32 IsClipboardFormatAvailable (_wfun _UINT -> _BOOL))
(define-user32 EnumClipboardFormats (_wfun _UINT -> _UINT))
(define-user32 RegisterClipboardFormatW (_wfun _LPCWSTR -> _UINT))
(define-user32 GetClipboardFormatNameW (_wfun _UINT _pointer _int -> _int))
(define-shell32 DragQueryFileW (_wfun _HANDLE _UINT _pointer _UINT -> _UINT))
(define-user32 MessageBoxW (_wfun #:blocking? #t _HWND _pointer _pointer _UINT -> _int))

;; ---- gdi32 ------------------------------------------------------------------------------------------
(define-gdi32 CreateCompatibleDC (_wfun _HDC -> _HDC))
(define-gdi32 DeleteDC (_wfun _HDC -> _BOOL))
(define-gdi32 CreateDIBSection (_wfun _HDC _BITMAPINFOHEADER-pointer _UINT (bits : (_ptr o _pointer atomic-interior)) _HANDLE _DWORD
                                     -> (bm : _HBITMAP) -> (values bm bits)))
(define-gdi32 CreateBitmap (_wfun _int _int _UINT _UINT _pointer -> _HBITMAP))
(define-gdi32 SelectObject (_wfun _HDC _HGDIOBJ -> _HGDIOBJ))
(define-gdi32 DeleteObject (_wfun _HGDIOBJ -> _BOOL))
(define-gdi32 BitBlt (_wfun _HDC _int _int _int _int _HDC _int _int _DWORD -> _BOOL))
(define-gdi32 GdiFlush (_wfun -> _BOOL))
(define-gdi32 GetPixel (_wfun _HDC _int _int -> _DWORD))

;; ---- kernel32 ---------------------------------------------------------------------------------------
(define-kernel32 GetModuleHandleW (_wfun _pointer -> _HINSTANCE))
(define-kernel32 GetCurrentProcess (_wfun -> _HANDLE))
(define-kernel32 GetProcessHandleCount (_wfun _HANDLE (n : (_ptr o _DWORD atomic-interior)) -> (ok : _BOOL) -> (and (not (zero? ok)) n)))
(define-kernel32 GlobalAlloc (_wfun _UINT _size -> _HGLOBAL))
(define-kernel32 GlobalFree (_wfun _HGLOBAL -> _HGLOBAL))
(define-kernel32 GlobalSize (_wfun _HGLOBAL -> _size))
(define-kernel32 GlobalLock (_wfun _HGLOBAL -> _pointer))
(define-kernel32 GlobalUnlock (_wfun _HGLOBAL -> _BOOL))
(define-kernel32 CreateActCtxW (_fun #:save-errno 'windows _ACTCTXW-pointer -> _HANDLE))
(define-kernel32 ActivateActCtx (_wfun _HANDLE (cookie : (_ptr o _uintptr atomic-interior)) -> (ok : _BOOL) -> (and (not (zero? ok)) cookie)))
(define-kernel32 DeactivateActCtx (_wfun _DWORD _uintptr -> _BOOL))
(define-kernel32 LoadLibraryW (_wfun _LPCWSTR -> _pointer))
(define-kernel32 GetProcAddress (_wfun _pointer _string/utf-8 -> _pointer))
(define-kernel32 GetLastError (_wfun -> _DWORD))

;; ---- imm32 ------------------------------------------------------------------------------------------
(define-imm32 ImmGetContext (_wfun _HWND -> _HIMC))
(define-imm32 ImmReleaseContext (_wfun _HWND _HIMC -> _BOOL))
(define-imm32 ImmGetCompositionStringW (_wfun _HIMC _DWORD _pointer _DWORD -> _LONG))
(define-imm32 ImmSetCompositionWindow (_wfun _HIMC _COMPOSITIONFORM-pointer -> _BOOL))
(define-imm32 ImmSetCandidateWindow (_wfun _HIMC _CANDIDATEFORM-pointer -> _BOOL))
(define-imm32 ImmAssociateContext (_wfun _HWND _HIMC -> _HIMC))
(define-imm32 ImmAssociateContextEx (_wfun _HWND _HIMC _DWORD -> _BOOL))
(define-imm32 ImmNotifyIME (_wfun _HIMC _DWORD _DWORD _DWORD -> _BOOL))

;; ---- comdlg32, dwmapi, advapi32 ---------------------------------------------------------------------
(define-comdlg32 GetOpenFileNameW (_wfun #:blocking? #t _OPENFILENAMEW-pointer -> _BOOL))
(define-comdlg32 GetSaveFileNameW (_wfun #:blocking? #t _OPENFILENAMEW-pointer -> _BOOL))
(define-comdlg32 CommDlgExtendedError (_wfun -> _DWORD))
;; returns when the compositor has shown its next frame
(define-dwmapi DwmFlush (_wfun #:blocking? #t -> _HRESULT))
(define-kernel32 GetCurrentThreadId (_wfun -> _DWORD))
(define-kernel32 Sleep (_wfun #:blocking? #t _DWORD -> _void))
(define-ole32 CoInitializeEx (_wfun _pointer _DWORD -> _HRESULT))
(define-ole32 CoUninitialize (_wfun -> _void))
(define COINIT_APARTMENTTHREADED 2)
;; class, outer object, context, interface, where the object goes ('raw)
(define-ole32 CoCreateInstance (_wfun #:blocking? #t _pointer _pointer _DWORD _pointer _pointer -> _HRESULT))
(define-ole32 CoTaskMemFree (_wfun _pointer -> _void))
(define CLSCTX_INPROC_SERVER 1)
;; path (backslashes), binding context, interface, where the item goes ('raw)
(define-shell32 SHCreateItemFromParsingName (_wfun #:blocking? #t _pointer _pointer _pointer _pointer -> _HRESULT))
(define-dwmapi DwmSetWindowAttribute (_wfun _HWND _DWORD _pointer _DWORD -> _HRESULT))
(define-advapi32 RegGetValueW (_wfun _intptr _LPCWSTR _LPCWSTR _DWORD _pointer _pointer _pointer -> _LONG))

;; ---- helpers ----------------------------------------------------------------------------------------
(define (LOWORD v) (bitwise-and v #xFFFF))
(define (HIWORD v) (bitwise-and (arithmetic-shift v -16) #xFFFF))
(define (signed16 v) (let ([w (bitwise-and v #xFFFF)]) (if (>= w #x8000) (- w #x10000) w)))
(define (GET_X_LPARAM lp) (signed16 lp))
(define (GET_Y_LPARAM lp) (signed16 (arithmetic-shift lp -16)))
(define (key-down? vk) (negative? (GetKeyState vk)))

;; A Racket string as a NUL-terminated UTF-16 string in memory the collector never moves: 'raw
;; (the caller frees it) or 'atomic-interior (collected once unreachable).
(define (wide-string s [mode 'raw])
  (define b (string->bytes/utf-16 s))
  (define p (malloc (+ (bytes-length b) 2) mode))
  (memcpy p b (bytes-length b))
  (ptr-set! p _uint16 (quotient (bytes-length b) 2) 0)
  p)
;; n UTF-16 units at p as a Racket string (lone surrogates become U+FFFD)
(define (wide->string p units)
  (define b (make-bytes (* 2 units)))
  (memcpy b p (* 2 units))
  (bytes->string/utf-16 b))
(define (string->bytes/utf-16 s)
  (define out (open-output-bytes))
  (for ([c (in-string s)])
    (define n (char->integer c))
    (define (unit u) (write-bytes (bytes (bitwise-and u #xFF) (arithmetic-shift u -8)) out))
    (cond [(< n #x10000) (unit n)]
          [else (define m (- n #x10000))
                (unit (+ #xD800 (arithmetic-shift m -10)))
                (unit (+ #xDC00 (bitwise-and m #x3FF)))]))
  (get-output-bytes out))
(define (bytes->string/utf-16 b)
  (define n (quotient (bytes-length b) 2))
  (define (unit i) (+ (bytes-ref b (* 2 i)) (arithmetic-shift (bytes-ref b (add1 (* 2 i))) 8)))
  (define out (open-output-string))
  (let loop ([i 0])
    (when (< i n)
      (define u (unit i))
      (cond
        [(and (<= #xD800 u #xDBFF) (< (add1 i) n) (<= #xDC00 (unit (add1 i)) #xDFFF))
         (write-char (integer->char (+ #x10000 (arithmetic-shift (- u #xD800) 10) (- (unit (add1 i)) #xDC00))) out)
         (loop (+ i 2))]
        [(<= #xD800 u #xDFFF) (write-char #\uFFFD out) (loop (add1 i))]
        [else (write-char (integer->char u) out) (loop (add1 i))])))
  (get-output-string out))
;; the NUL-terminated UTF-16 string at p
(define (wide-z->string p)
  (let loop ([n 0]) (if (zero? (ptr-ref p _uint16 n)) (wide->string p n) (loop (add1 n)))))
