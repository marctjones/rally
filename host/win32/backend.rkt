#lang racket/base
;; The Win32 backend (layer 3; host/native/backend.rkt): Windows 10 and 11, through user32 and
;; gdi32 with no racket/gui. Each window is one top-level HWND of Rally's own window class; the
;; driver's frame is copied into a 32-bit top-down DIB section the window owns, and WM_PAINT copies
;; that DIB to the screen (BitBlt), so Windows can repaint the window at any moment (another window
;; moved off it, a modal loop running) without Racket.
;;
;;   win32-backend           the backend value (Windows starts on the first window)
;;   (win32-available?)      #t, or a string saying why not
;;   (win32-handle-counts)   the process's GDI, USER and kernel handle counts, as a hash
;;   tests: win32-window-hwnd, win32-window-presented-argb, win32-window-menu-state,
;;          win32-window-composition, win32-window-scale-of
;;
;; Every handle's lifetime is explicit: a window owns its HWND, its HMENU bar and popups (menu.rkt),
;; one memory DC and one DIB section (replaced only when the window's pixel size changes), its icon, and its
;; AccessKit adapter; close! frees them all, in that order's reverse. The process owns one window
;; class, one message-only window (the clipboard's owner) and the task dialog's activation context.
;; tests/windows/win32-host-checks.rkt holds the counts to a budget.
;;
;; DPI: the process, and the thread that makes the windows, ask to be per-monitor aware (v2). Sizes Rally sees are points (pixels at
;; 96 DPI); the scale is the window's DPI / 96 (1.25, 1.5, ...), and WM_DPICHANGED moves the window
;; to the size Windows suggests and reports the new scale.
;;
;; The message loop: the backend's evt is ready while the thread's queue holds messages (the Racket
;; scheduler sleeps in MsgWaitForMultipleObjects, through unsafe-poll-ctx-eventmask-wakeup, as
;; racket/gui does). The pump, a Racket thread of its own, waits for it and peeks, translates and
;; dispatches every message in atomic mode; the window procedure only translates and queues host events,
;; which the driver's thread takes with pump!. A window being dragged or sized, or a native menu that is
;; open, has Windows loop inside that dispatch: a timer then sends WM_TIMER, from which the pump gives
;; Racket's other threads turns (native/turns.rkt). A sizing step waits for the driver's frame of the new
;; size. Dialogs have OS threads of their own (dialogs.rkt).
;;
;; Frames are paced to the compositor (native/frame-clock.rkt): an OS thread waits for its next refresh
;; and posts a message.
;;
;; Keys: Alt alone is Rally's key 'alt while the window has no native menu bar (Rally draws its own,
;; rally #37), and neither it nor F10 opens Windows' menu loop then. A named key (arrows, Enter,
;; F5, ...) or a key with Control, Alt or the Windows key is
;; Rally's key-down at WM_KEYDOWN (after the menu bar's shortcuts, which win); the character
;; TranslateMessage makes for it is removed. Any other key types: its WM_CHAR is Rally's key-down
;; with the character (AltGr's characters too, without Control and Alt). Input methods: IMM32.
;; WM_IME_COMPOSITION's composition string is Rally's 'compose, its result string 'commit; Windows'
;; own composition window is hidden (Rally draws the composition inline) and its candidate window
;; is placed beside the caret.
(require (rename-in racket/contract/base [-> c:->]) racket/list racket/class racket/math racket/string
         ffi/unsafe ffi/unsafe/atomic ffi/unsafe/os-thread ffi/unsafe/schedule racket/draw/unsafe/cairo-lib
         "../native/backend.rkt" "../native/placement.rkt" "../native/callback.rkt" "../native/accesskit.rkt" "../native/turns.rkt" "../native/frame-clock.rkt" "../../geom.rkt" "../../system-look.rkt" (only-in "../../keys.rkt" sign?) (only-in "../../input.rkt" wheel-notch)
         "ffi.rkt" "menu.rkt" "dialogs.rkt" "ime.rkt" "icon.rkt" (only-in "../../private/interface-thread.rkt" host-custodian))
(provide (contract-out [win32-backend backend?]
                       [win32-available? (c:-> (or/c #t string?))]
                       [win32-handle-counts (c:-> (hash/c symbol? exact-nonnegative-integer?))]
                       [win32-window-hwnd (c:-> any/c any/c)]
                       [win32-window-scale-of (c:-> any/c real?)]
                       [win32-window-presented-argb (c:-> any/c exact-nonnegative-integer? exact-nonnegative-integer?
                                                          (or/c #f (listof byte?)))]
                       [win32-window-menu-state (c:-> any/c any/c)]
                       [win32-window-composition (c:-> any/c (or/c #f string?))]
                       [win32-window-input-enabled? (c:-> any/c boolean?)]
                       [win32-task-dialog-available? (c:-> boolean?)]
                       [win32-dpi-aware? (c:-> boolean?)]))

(define cairo_surface_flush (get-ffi-obj "cairo_surface_flush" cairo-lib (_fun _pointer -> _void)))
(define cairo_image_surface_get_data (get-ffi-obj "cairo_image_surface_get_data" cairo-lib (_fun _pointer -> _pointer)))
(define cairo_image_surface_get_stride (get-ffi-obj "cairo_image_surface_get_stride" cairo-lib (_fun _pointer -> _int)))
(define cairo_image_surface_get_width (get-ffi-obj "cairo_image_surface_get_width" cairo-lib (_fun _pointer -> _int)))
(define cairo_image_surface_get_height (get-ffi-obj "cairo_image_surface_get_height" cairo-lib (_fun _pointer -> _int)))

;; ---- the queue the window procedure fills -------------------------------------------------------
(define queue '())                       ; newest first; changed in atomic mode only
(define queue-sema (make-semaphore 0))   ; posted when the queue becomes non-empty
(define (post! e)
  (start-atomic)
  (when (null? queue) (semaphore-post queue-sema))
  (set! queue (cons e queue))
  (end-atomic))
(define (take-queued!)
  (start-atomic)
  (define es (reverse queue))
  (set! queue '())
  (semaphore-try-wait? queue-sema)
  (end-atomic)
  es)

;; ---- the message loop as a Racket evt ------------------------------------------------------------
(define (messages-waiting?) (not (zero? (HIWORD (GetQueueStatus QS_ALLINPUT)))))
(struct message-evt ()
  #:property prop:evt
  (unsafe-poller (lambda (self ctx)
                   (cond [(messages-waiting?) (values (list self) #f)]
                         [ctx (unsafe-poll-ctx-eventmask-wakeup ctx QS_ALLINPUT) (values #f self)]
                         [else (values #f self)]))))
(define the-message-evt (message-evt))

(define msg (and windows? (let ([p (malloc _MSG 'raw)]) (cpointer-push-tag! p MSG-tag) p)))   ; the pump's
;; PeekMessageW is inside too: it delivers the messages other threads and programs send
(define (dispatch-one!)
  (call-dispatching
   (lambda ()
     (and (not (zero? (PeekMessageW msg #f 0 0 PM_REMOVE)))
          (begin (TranslateMessage msg) (DispatchMessageW msg) #t)))))
;; The pump's thread lives as long as the process: no program's custodian ends it.
(define (start-pump!)
  (parameterize ([current-custodian host-custodian])
    (thread (lambda ()
              (let loop ()
                (sync the-message-evt)
                (let ready () (when (dispatch-one!) (ready)))
                (loop))))))

;; While Windows loops by itself in a window's drag, resize or menu, the pump's turns come from this timer
(define turn-timer 1)
(define turn-interval 10)   ; ms, the shortest SetTimer takes
(define slowest-frame 100)  ; ms a sizing step waits for the content to follow
(define (start-turns! hwnd) (SetTimer hwnd turn-timer turn-interval #f))
(define (stop-turns! hwnd) (KillTimer hwnd turn-timer))

;; ---- starting -------------------------------------------------------------------------------------
(define started? #f)
(define hinstance #f)
(define class-name #f)        ; the window class's name, kept for the process
(define message-window #f)    ; owns the clipboard, and hears from the host's own OS threads
(define dpi-aware? #f)
(define (win32-dpi-aware?) dpi-aware?)

(define (win32-available?)
  (if windows? #t "not Windows"))

(define WM_RALLY_ACCESSKIT (+ WM_APP 1))
(define WM_RALLY_TICK (+ WM_APP 2))      ; to the message window: the compositor's refresh
(define WM_RALLY_DIALOG (+ WM_APP 3))    ; to the message window: a dialog closed; wParam its number

(define (start!)
  (unless started?
    (unless windows? (error 'win32-backend "the Win32 host needs Windows"))
    (call-as-atomic
     (lambda ()
       ;; fails (harmlessly) when the program's manifest already chose an awareness, as racket.exe's
       ;; does (system aware); the thread's awareness, which its windows take, is set either way
       (SetProcessDpiAwarenessContext DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2)
       (SetThreadDpiAwarenessContext DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2)
       ;; DPI_AWARENESS_PER_MONITOR_AWARE is 2; anything less and Windows stretches the window's pixels
       (set! dpi-aware? (= 2 (GetAwarenessFromDpiAwarenessContext (GetThreadDpiAwarenessContext))))
       (unless dpi-aware? (log-warning "rally win32: the process is not per-monitor DPI aware; Windows will scale its windows"))
       (set! hinstance (GetModuleHandleW #f))
       (set! class-name (wide-string "RallyWindow"))
       (define wc (make-WNDCLASSEXW (ctype-sizeof _WNDCLASSEXW) 0 the-wndproc 0 0 hinstance #f
                                    (LoadCursorW #f IDC_ARROW) #f #f class-name #f))
       (when (zero? (RegisterClassExW wc)) (error 'win32-backend "RegisterClassExW failed: ~a" (GetLastError)))
       (set! message-window (CreateWindowExW 0 class-name (wide-string "" 'atomic-interior) 0 0 0 0 0 HWND_MESSAGE #f hinstance #f))
       (set! look (read-appearance))))
    (start-refresh-thread! message-window)
    (start-pump!)
    (set! started? #t)))

;; ---- the frame clock -------------------------------------------------------------------------------
(define refresh-wanted (make-os-semaphore))
;; Foreign calls only: it is no Racket thread. Where the compositor does not answer, 60 to a second.
(define (start-refresh-thread! window)
  (call-in-os-thread
   (lambda ()
     (let loop ()
       (os-semaphore-wait refresh-wanted)
       (when (negative? (DwmFlush)) (Sleep 16))
       (PostMessageW window WM_RALLY_TICK 0 0)
       (loop)))))
(define clock (make-frame-clock (lambda () (os-semaphore-post refresh-wanted)) (lambda (w) (post! (host-frame w)))))

;; ---- windows ------------------------------------------------------------------------------------
(struct wwin (hwnd [title #:mutable] menu
              [memdc #:mutable] [dib #:mutable] [old-bitmap #:mutable] [bits #:mutable] [pw #:mutable] [ph #:mutable]
              [shown? #:mutable] [closed? #:mutable] [sizing? #:mutable]
              [input? #:mutable] [input-rect #:mutable] [composition #:mutable]
              [tracking? #:mutable] [high-surrogate #:mutable] [last-down #:mutable]
              [ak #:mutable] [ak-pump #:mutable]
              [cursor #:mutable]             ; the pointer's shape over the client area, a cursor.rkt name
              options                        ; the window-options it was opened with
              [icon #:mutable]               ; its HICON, or #f
              [waits #:mutable]              ; how many modal windows it waits for, disabled meanwhile
              [secure? #:auto #:mutable])    ; a password field has the focus: no input method then
  #:authentic)
(define (win32-window-hwnd w) (wwin-hwnd w))
(define (win32-window-menu-state w) (wwin-menu w))
(define (win32-window-composition w) (wwin-composition w))
;; Whether keys go through the input method: a text field has the focus, and it is not for a password.
(define (win32-window-input-enabled? w) (and (wwin-input? w) (not (wwin-secure? w))))

(define windows (make-hash))   ; HWND address -> wwin
(define (hwnd-key h) (cast h _pointer _intptr))

(define (dpi-of w) (let ([d (GetDpiForWindow (wwin-hwnd w))]) (if (zero? d) 96 d)))
(define (scale-of w) (/ (dpi-of w) 96))
(define (win32-window-scale-of w) (scale-of w))

(define (client-pixels hwnd)
  (define r (make-RECT 0 0 0 0))
  (GetClientRect hwnd r)
  (values (- (RECT-right r) (RECT-left r)) (- (RECT-bottom r) (RECT-top r))))
(define (window-size w)
  (define-values (pw ph) (call-as-atomic (lambda () (client-pixels (wwin-hwnd w)))))
  (define s (scale-of w))
  (values (/ pw s) (/ ph s)))

;; The frame's styles. One that belongs to another is not in the task bar and goes with it.
(define (style-of o)
  (bitwise-and WS_OVERLAPPEDWINDOW
               (bitwise-not (bitwise-ior (if (window-options-resizable? o) 0 (bitwise-ior WS_THICKFRAME WS_MAXIMIZEBOX))
                                         (if (window-options-owner o) WS_MINIMIZEBOX 0)))))
(define (ex-style-of o) (if (window-options-owner o) 0 WS_EX_APPWINDOW))
;; What the frame adds around a content, in pixels at dpi: on the left, on top, and to the width and height
(define (frame-extents o dpi)
  (define r (make-RECT 0 0 0 0))
  (AdjustWindowRectExForDpi r (style-of o) 0 (ex-style-of o) dpi)
  (values (- (RECT-left r)) (- (RECT-top r)) (- (RECT-right r) (RECT-left r)) (- (RECT-bottom r) (RECT-top r))))

;; The frame's corner in pixels, the content's size in points
(define (points->pixels v dpi) (exact-round (* v (/ dpi 96))))
(define (set-frame! ww o x y w h dpi flags)
  (define-values (_l _t fw fh) (frame-extents o dpi))
  (SetWindowPos (wwin-hwnd ww) 0 x y (+ (points->pixels w dpi) fw) (+ (points->pixels h dpi) fh)
                (bitwise-ior flags SWP_NOZORDER SWP_NOACTIVATE)))
;; Where and how large o says, brought into the display's work area.
(define (place! ww o)
  (define m (list-ref (monitors) (or (window-options-screen o) 0)))
  (define-values (dpi k) (values (monitor-dpi m) (/ (monitor-dpi m) 96)))
  (define-values (left top _fw _fh) (frame-extents o dpi))
  (define-values (x y w h)
    (fit-window (window-options-x o) (window-options-y o) (window-options-width o) (window-options-height o)
                (host-screen-work (monitor->screen m)) #:frame-height (/ top k)
                #:min-width (window-options-min-width o) #:min-height (window-options-min-height o)))
  (define-values (px py) (values (- (+ (RECT-left (monitor-area m)) (points->pixels x dpi)) left)
                                 (+ (RECT-top (monitor-area m)) (points->pixels y dpi))))
  ;; twice: moved to a display of another scale, Windows has the window resize itself on the way (WM_DPICHANGED)
  (set-frame! ww o px py w h dpi 0)
  (set-frame! ww o px py w h dpi 0))
;; Its corner stays, unless the window would leave the display's work area.
(define (resize! ww w h)
  (unless (wwin-closed? ww)
    (define o (wwin-options ww))
    (define p (window-place ww))
    (define i (index-where (screens) (lambda (s) (and (= (host-screen-x s) (rect-x (placement-screen p)))
                                                      (= (host-screen-y s) (rect-y (placement-screen p)))))))
    (define to
      (make-window-options (window-options-title o) w h #:x (placement-x p) #:y (placement-y p) #:screen (or i 0)
                           #:min-width (window-options-min-width o) #:min-height (window-options-min-height o)
                           #:resizable? (window-options-resizable? o) #:owner (window-options-owner o)))
    (call-as-atomic (lambda () (place! ww to)))))

(define (open-window o)
  (start!)
  (define title (window-options-title o))
  (define the-owner (window-options-owner o))
  (define hwnd
    (call-as-atomic
     (lambda ()
       (CreateWindowExW (ex-style-of o) class-name (wide-string title 'atomic-interior) (style-of o)
                        CW_USEDEFAULT CW_USEDEFAULT CW_USEDEFAULT CW_USEDEFAULT
                        (if the-owner (hwnd-key (wwin-hwnd the-owner)) 0) #f hinstance #f))))
  (unless hwnd (error 'win32-backend "CreateWindowExW failed: ~a" (GetLastError)))
  (define ww (wwin hwnd title (make-menu-state) #f #f #f #f 0 0 #f #f #f #f #f #f #f #f #f #f #f 'default
                   o (and (window-options-icon o) (bitmap->icon (window-options-icon o))) 0))
  (hash-set! windows (hwnd-key hwnd) ww)
  (call-as-atomic
   (lambda ()
     (if (window-options-place? o)
         (place! ww o)
         (set-frame! ww o 0 0 (window-options-width o) (window-options-height o) (dpi-of ww) SWP_NOMOVE))
     (when (wwin-icon ww)
       (for ([size (in-list (list ICON_SMALL ICON_BIG))]) (SendMessageW hwnd WM_SETICON size (cast (wwin-icon ww) _pointer _intptr))))
     (when (window-options-modal? o)
       (set-wwin-waits! the-owner (add1 (wwin-waits the-owner)))
       (EnableWindow (wwin-hwnd the-owner) 0))
     (set-dark-title-bar! hwnd)
     ;; no input method until a text field has the focus
     (ImmAssociateContext hwnd #f)))
  ;; shown at its first present: no blank frame first, and AccessKit subclasses a hidden window
  ww)

(define (show! w)
  (unless (wwin-shown? w)
    (set-wwin-shown?! w #t)
    (ShowWindow (wwin-hwnd w) (cond [(window-options-maximized? (wwin-options w)) SW_SHOWMAXIMIZED]
                                    [(getenv "RALLY_NO_ACTIVATE") SW_SHOWNOACTIVATE]
                                    [else SW_SHOWNORMAL]))))
(define (to-front! w)
  (when (and (wwin-shown? w) (not (wwin-closed? w)))   ; one not shown yet comes to the front as it is
    (call-as-atomic
     (lambda ()
       (unless (zero? (IsIconic (wwin-hwnd w))) (ShowWindow (wwin-hwnd w) SW_RESTORE))
       (SetForegroundWindow (wwin-hwnd w))))))

(define (set-dark-title-bar! hwnd)
  (define b (malloc 4 'raw))
  (ptr-set! b _int (if (eq? (system-look-scheme look) 'dark) 1 0))
  (DwmSetWindowAttribute hwnd DWMWA_USE_IMMERSIVE_DARK_MODE b 4)
  (free b))

;; ---- presenting -------------------------------------------------------------------------------------
;; The window's DIB at pw x ph device pixels, made (or remade) as needed
(define (ensure-dib! w pw ph)
  (unless (and (wwin-dib w) (= pw (wwin-pw w)) (= ph (wwin-ph w)))
    (free-dib! w)
    (define hdr (make-BITMAPINFOHEADER (ctype-sizeof _BITMAPINFOHEADER) pw (- ph) 1 32 BI_RGB 0 0 0 0 0))
    (define-values (dib bits) (CreateDIBSection #f hdr DIB_RGB_COLORS #f 0))
    (unless dib (error 'win32-backend "CreateDIBSection failed: ~a" (GetLastError)))
    (define dc (CreateCompatibleDC #f))
    (set-wwin-old-bitmap! w (SelectObject dc dib))
    (set-wwin-memdc! w dc) (set-wwin-dib! w dib) (set-wwin-bits! w bits)
    (set-wwin-pw! w pw) (set-wwin-ph! w ph)))
(define (free-dib! w)
  (when (wwin-dib w)
    (SelectObject (wwin-memdc w) (wwin-old-bitmap w))
    (DeleteObject (wwin-dib w))
    (DeleteDC (wwin-memdc w))
    (set-wwin-dib! w #f) (set-wwin-memdc! w #f) (set-wwin-bits! w #f) (set-wwin-old-bitmap! w #f)))

;; Copies the damaged part of bm (racket/draw, ARGB32 at its backing scale) into the window's DIB,
;; then has Windows repaint that part.
(define (present! w bm damage)
  (unless (wwin-closed? w)
    (define s (send bm get-backing-scale))
    (define cs (send bm get-handle))
    (call-as-atomic
     (lambda ()
       (cairo_surface_flush cs)
       (define pw (cairo_image_surface_get_width cs)) (define ph (cairo_image_surface_get_height cs))
       (define src (cairo_image_surface_get_data cs))
       (define stride (cairo_image_surface_get_stride cs))
       (define whole? (not (and (wwin-dib w) (= pw (wwin-pw w)) (= ph (wwin-ph w)))))
       (ensure-dib! w pw ph)
       (define dst (wwin-bits w))
       (define rects
         (for/list ([d (in-list (if whole? (list (rect 0 0 (/ pw s) (/ ph s))) damage))])
           (define x0 (max 0 (exact-floor (* s (rect-x d))))) (define y0 (max 0 (exact-floor (* s (rect-y d)))))
           (define x1 (min pw (exact-ceiling (* s (+ (rect-x d) (rect-w d))))))
           (define y1 (min ph (exact-ceiling (* s (+ (rect-y d) (rect-h d))))))
           (for ([y (in-range y0 y1)])
             (memcpy dst (+ (* y pw 4) (* x0 4)) src (+ (* y stride) (* x0 4)) (* 4 (max 0 (- x1 x0)))))
           (make-RECT x0 y0 x1 y1)))
       (GdiFlush)
       (show! w)
       (for ([r (in-list rects)]) (InvalidateRect (wwin-hwnd w) r 0))
       (UpdateWindow (wwin-hwnd w))))))

(define (paint! w)
  (define ps (ptr-ref (malloc _PAINTSTRUCT 'atomic-interior) _PAINTSTRUCT))
  (define hdc (BeginPaint (wwin-hwnd w) ps))
  (when (and hdc (wwin-memdc w))
    (define r (PAINTSTRUCT-rcPaint ps))
    (BitBlt hdc (RECT-left r) (RECT-top r) (- (RECT-right r) (RECT-left r)) (- (RECT-bottom r) (RECT-top r))
            (wwin-memdc w) (RECT-left r) (RECT-top r) SRCCOPY))
  (EndPaint (wwin-hwnd w) ps))

;; The pixel the window shows at device pixel (x, y), as (list a r g b), or #f (tests)
(define (win32-window-presented-argb w x y)
  (and (wwin-bits w) (< x (wwin-pw w)) (< y (wwin-ph w))
       (let* ([off (+ (* y (wwin-pw w) 4) (* x 4))]
              [bgra (for/list ([i 4]) (ptr-ref (wwin-bits w) _uint8 (+ off i)))])
         (list 255 (list-ref bgra 2) (list-ref bgra 1) (list-ref bgra 0)))))

(define (request-frame! w)
  (unless (wwin-closed? w) (clock-request! clock w)))

(define (close! w)
  (unless (wwin-closed? w)
    (set-wwin-closed?! w #t)
    (clock-forget! clock w)
    (call-as-atomic
     (lambda ()
       (define hwnd (wwin-hwnd w))
       ;; AccessKit's subclass comes off before the window goes
       (when (wwin-ak w) (accesskit-close! (wwin-ak w)) (set-wwin-ak! w #f))
       (destroy-window-menu-bar! hwnd (wwin-menu w))
       (hash-remove! windows (hwnd-key hwnd))
       ;; before this window goes: Windows then gives the keyboard to the owner, and to another program's window if
       ;; the owner is disabled still
       (when (window-options-modal? (wwin-options w))
         (define o (window-options-owner (wwin-options w)))
         (set-wwin-waits! o (sub1 (wwin-waits o)))
         (when (and (zero? (wwin-waits o)) (not (wwin-closed? o))) (EnableWindow (wwin-hwnd o) 1)))
       (DestroyWindow hwnd)
       (when (wwin-icon w) (DestroyIcon (wwin-icon w)) (set-wwin-icon! w #f))
       (free-dib! w)))))

(define (set-title! w s)
  (set-wwin-title! w s)
  (call-as-atomic (lambda () (SetWindowTextW (wwin-hwnd w) (wide-string s 'atomic-interior)))))

;; ---- the window procedure -----------------------------------------------------------------------------
(define (wndproc hwnd m wp lp)
  (define w (hash-ref windows (hwnd-key hwnd) #f))
  (define r
    (cond [w (guarded #f (handle w hwnd m wp lp))]
          [(= m WM_RALLY_TICK) (guarded 0 (clock-tick! clock) 0)]
          [(= m WM_RALLY_DIALOG) (guarded 0 (dialog-closed! wp) 0)]
          [else #f]))   ; a message that failed gets Windows' own handling
  (or r (DefWindowProcW hwnd m wp lp)))
(define the-wndproc (foreign-callback wndproc wndproc-type))

(define (point-of w lp)
  (define s (scale-of w))
  (values (/ (GET_X_LPARAM lp) s) (/ (GET_Y_LPARAM lp) s)))
(define (pointer-mods)
  (append (if (key-down? VK_SHIFT) '(shift) '()) (if (key-down? VK_CONTROL) '(control) '())
          (if (key-down? VK_MENU) '(alt) '()) (if (or (key-down? VK_LWIN) (key-down? VK_RWIN)) '(meta) '())))

;; clicks: Windows' double-click time and distance, counted here so a third click is 3
(define (click-count! w button x y)
  (define now (current-inexact-milliseconds))
  (define last (wwin-last-down w))
  (define slop (/ (GetSystemMetricsForDpi 36 (dpi-of w)) 2 (scale-of w)))   ; SM_CXDOUBLECLK, in points
  (define n (if (and last (eq? (vector-ref last 0) button) (< (- now (vector-ref last 1)) (GetDoubleClickTime))
                     (<= (abs (- x (vector-ref last 2))) slop) (<= (abs (- y (vector-ref last 3))) slop))
                (add1 (vector-ref last 4))
                1))
  (set-wwin-last-down! w (vector button now x y n))
  n)

(define (button-down! w hwnd button lp)
  (define-values (x y) (point-of w lp))
  (SetCapture hwnd)
  (post! (make-host-pointer w 'pointer-down x y #:button button #:clicks (click-count! w button x y) #:mods (pointer-mods)))
  0)
(define (button-up! w button wp lp)
  (define-values (x y) (point-of w lp))
  (when (zero? (bitwise-and wp (bitwise-ior MK_LBUTTON MK_RBUTTON MK_MBUTTON))) (ReleaseCapture))
  (define last (wwin-last-down w))
  (post! (make-host-pointer w 'pointer-up x y #:button button #:clicks (if last (vector-ref last 4) 1) #:mods (pointer-mods)))
  0)

(define (wheel! w hwnd wp lp horizontal?)
  (define p (make-POINT (GET_X_LPARAM lp) (GET_Y_LPARAM lp)))   ; screen coordinates
  (ScreenToClient hwnd p)
  (define s (scale-of w))
  ;; WHEEL_DELTA (120) a notch, a precision touchpad's messages parts of one; up (away) is negative
  (define notches (/ (signed16 (HIWORD wp)) 120.0))
  (post! (if horizontal?
             (make-host-wheel w (/ (POINT-x p) s) (/ (POINT-y p) s) #:dx (* wheel-notch notches) #:mods (pointer-mods))
             (make-host-wheel w (/ (POINT-x p) s) (/ (POINT-y p) s) #:dy (* -1 wheel-notch notches) #:mods (pointer-mods))))
  0)

(define (handle w hwnd m wp lp)
  (cond
    [(= m WM_PAINT) (paint! w) 0]
    [(= m WM_ERASEBKGND) 1]
    [(= m WM_RALLY_ACCESSKIT) (let ([p (wwin-ak-pump w)]) (when p (p))) 0]
    [(= m WM_SIZE)
     (unless (= wp 1)   ; SIZE_MINIMIZED
       (define s (scale-of w))
       (post! (host-resize w (/ (LOWORD lp) s) (/ (HIWORD lp) s) s))
       ;; the person is dragging the edge: Windows shows the new size when this returns, so the driver
       ;; gets the time to draw the content for it. No tick can be dispatched meanwhile
       (when (and (wwin-sizing? w) (wwin-shown? w) (turns-open?))
         ;; the frame for this size, in pixels: the driver rounds up to whole points
         (define (frame-pixels px) (exact-ceiling (* s (ceiling (/ px s)))))
         (define-values (pw ph) (values (frame-pixels (LOWORD lp)) (frame-pixels (HIWORD lp))))
         (call-with-frames-at-once
          clock w
          (lambda ()
            (give-turns #:until (lambda () (or (wwin-closed? w) (and (= pw (wwin-pw w)) (= ph (wwin-ph w)))))
                        #:most slowest-frame)))))
     0]
    [(= m WM_MOVE) (post! (host-move w)) 0]
    [(= m WM_ENTERSIZEMOVE) (set-wwin-sizing?! w #t) (start-turns! hwnd) #f]
    [(= m WM_EXITSIZEMOVE) (set-wwin-sizing?! w #f) (stop-turns! hwnd) #f]
    [(= m WM_ENTERMENULOOP) (start-turns! hwnd) #f]
    [(= m WM_EXITMENULOOP) (stop-turns! hwnd) #f]
    [(and (= m WM_TIMER) (= wp turn-timer)) (give-turns) 0]
    [(= m WM_DPICHANGED)
     (define r (ptr-ref (cast lp _intptr _pointer) _RECT))
     (SetWindowPos hwnd 0 (RECT-left r) (RECT-top r) (- (RECT-right r) (RECT-left r)) (- (RECT-bottom r) (RECT-top r))
                   (bitwise-ior SWP_NOZORDER SWP_NOACTIVATE))
     (define-values (pw ph) (client-pixels hwnd))
     (define s (/ (LOWORD wp) 96))
     (post! (host-resize w (/ pw s) (/ ph s) s))
     0]
    ;; the smallest size the person can give it, frame and all
    [(= m WM_GETMINMAXINFO)
     (define o (wwin-options w))
     (define dpi (dpi-of w))
     (define-values (_l _t fw fh) (frame-extents o dpi))
     (define (pixels least frame) (+ frame (exact-ceiling (* least (/ dpi 96)))))
     (define p (MINMAXINFO-ptMinTrackSize (ptr-ref (cast lp _intptr _pointer) _MINMAXINFO)))
     (set-POINT-x! p (max (POINT-x p) (pixels (window-options-min-width o) fw)))
     (set-POINT-y! p (max (POINT-y p) (pixels (window-options-min-height o) fh)))
     0]
    [(= m WM_CLOSE) (post! (host-close w)) 0]
    [(= m WM_SETFOCUS) (post! (host-focus w #t)) #f]
    [(= m WM_KILLFOCUS) (post! (host-focus w #f)) #f]
    [(= m WM_SETTINGCHANGE)
     (define p (cast lp _intptr _pointer))
     (when (and p (equal? (wide-z->string p) "ImmersiveColorSet")) (appearance-changed!))
     #f]
    [(= m WM_DWMCOLORIZATIONCOLORCHANGED) (appearance-changed!) #f]
    ;; ---- the pointer
    [(= m WM_MOUSEMOVE)
     (unless (wwin-tracking? w)
       (set-wwin-tracking?! w #t)
       (TrackMouseEvent (make-TRACKMOUSEEVENT (ctype-sizeof _TRACKMOUSEEVENT) TME_LEAVE hwnd 0)))
     (define-values (x y) (point-of w lp))
     (post! (make-host-pointer w 'pointer-move x y #:mods (pointer-mods)))
     0]
    ;; asked at every move: over the client area the shape is Rally's, over the frame Windows' own
    [(and (= m WM_SETCURSOR) (= (LOWORD lp) HTCLIENT)) (SetCursor (win-cursor (wwin-cursor w))) 1]
    ;; a press on a window that waits for a modal one comes only as this. The driver brings the modal one forward
    [(and (= m WM_SETCURSOR) (positive? (wwin-waits w)) (= (signed16 (LOWORD lp)) HTERROR)
          (memv (HIWORD lp) (list WM_LBUTTONDOWN WM_RBUTTONDOWN WM_MBUTTONDOWN)))
     (post! (make-host-pointer w 'pointer-down 0 0 #:button 'left))
     #f]
    [(= m WM_MOUSELEAVE) (set-wwin-tracking?! w #f) (post! (make-host-pointer w 'pointer-leave 0 0)) 0]
    [(= m WM_LBUTTONDOWN) (button-down! w hwnd 'left lp)]
    [(= m WM_RBUTTONDOWN) (button-down! w hwnd 'right lp)]
    [(= m WM_MBUTTONDOWN) (button-down! w hwnd 'middle lp)]
    [(= m WM_LBUTTONUP) (button-up! w 'left wp lp)]
    [(= m WM_RBUTTONUP) (button-up! w 'right wp lp)]
    [(= m WM_MBUTTONUP) (button-up! w 'middle wp lp)]
    [(= m WM_MOUSEWHEEL) (wheel! w hwnd wp lp #f)]
    [(= m WM_MOUSEHWHEEL) (wheel! w hwnd wp lp #t)]
    ;; ---- keys
    [(or (= m WM_KEYDOWN) (= m WM_SYSKEYDOWN)) (key-down! w hwnd wp lp (= m WM_SYSKEYDOWN))]
    [(or (= m WM_KEYUP) (= m WM_SYSKEYUP)) (key-up! w wp (= m WM_SYSKEYUP))]
    [(or (= m WM_CHAR) (= m WM_SYSCHAR)) (char! w wp)]
    [(= m WM_COMMAND)
     (define a (and (zero? (HIWORD wp)) (zero? lp) (menu-command-action (wwin-menu w) (LOWORD wp))))
     (when a (post! (host-menu w a)))
     0]
    ;; ---- the input method
    [(= m WM_IME_SETCONTEXT)
     ;; Rally draws the composition inline: not Windows' composition window
     (DefWindowProcW hwnd m wp (bitwise-and lp (bitwise-not ISC_SHOWUICOMPOSITIONWINDOW)))]
    [(= m WM_IME_STARTCOMPOSITION) (place-input-method! w) 0]
    [(= m WM_IME_COMPOSITION) (composition! w hwnd lp) 0]
    [(= m WM_IME_ENDCOMPOSITION)
     (when (wwin-composition w) (set-wwin-composition! w #f) (post! (host-text w 'compose "" 0 0)))
     0]
    [else #f]))

;; ---- keys ---------------------------------------------------------------------------------------------
(define named-keys
  (hasheqv #x0D 'enter #x08 'backspace #x09 'tab #x1B 'escape #x2E 'delete #x2D 'insert #x24 'home #x23 'end
           #x25 'left #x26 'up #x27 'right #x28 'down #x21 'page-up #x22 'page-down #x5D 'menu))
(define (vk->named vk)
  (cond [(hash-ref named-keys vk #f)]
        [(<= #x70 vk #x87) (string->symbol (format "f~a" (+ 1 (- vk #x70))))]
        [else #f]))
(define (modifier-vk? vk) (or (memv vk (list VK_SHIFT VK_CONTROL VK_MENU VK_LWIN VK_RWIN)) (<= #xA0 vk #xA5)))
;; AltGr: Windows reports it as Control and (right) Alt
(define (altgr?) (and (key-down? VK_RMENU) (key-down? VK_CONTROL)))
;; the character a key makes with no modifiers, lowercase, or #f; while Shift is held, the sign that the key makes with it
(define (vk->char vk)
  (define c (bitwise-and (MapVirtualKeyW vk MAPVK_VK_TO_CHAR) #x7FFFFFFF))
  (or (and (key-down? VK_SHIFT) (shifted-sign vk))
      (and (positive? c) (>= c #x20) (char-downcase (integer->char c)))))
(define (shifted-sign vk)
  (define keys (make-bytes 256 0))
  (bytes-set! keys VK_SHIFT #x80)
  (define units (malloc 'atomic-interior 4 _uint16))
  ;; 4: a dead key that waits for its letter is left waiting (Windows 10 1607 and later)
  (define c (and (= 1 (ToUnicode vk (MapVirtualKeyW vk 0) keys units 4 4)) (ptr-ref units _uint16)))
  (and c (> c #x20) (not (<= #xD800 c #xDFFF)) (let ([ch (integer->char c)]) (and (sign? ch) ch))))

;; drops the character TranslateMessage queued for the key being handled
(define (drop-translated-char! hwnd)
  (define m (make-MSG #f 0 0 0 0 (make-POINT 0 0) 0))
  (or (not (zero? (PeekMessageW m hwnd WM_CHAR WM_DEADCHAR PM_REMOVE)))
      (PeekMessageW m hwnd WM_SYSCHAR (+ WM_SYSCHAR 1) PM_REMOVE)))

(define (deliver-key! w hwnd k mods)
  (define a (menu-shortcut-action (wwin-menu w) mods k))
  (post! (if a (host-menu w a) (host-key w 'key-down k mods))))

(define (alt-vk? vk) (memv vk (list VK_MENU #xA4 VK_RMENU)))
;; With no native menu bar, Rally draws its own (rally #37): Alt alone is a key it hears, and
;; neither Alt nor F10 may become SC_KEYMENU (Windows' menu loop on a bar that is not there)
(define (drawn-bar? w) (null? (menu-state-handles (wwin-menu w))))

(define (key-down! w hwnd vk lp sys?)
  (define mods (pointer-mods))
  (define named (vk->named vk))
  (cond
    [(and (alt-vk? vk) (drawn-bar? w))
     (unless (altgr?) (post! (host-key w 'key-down 'alt (remq 'alt mods))))
     0]
    [(or (modifier-vk? vk) (= vk VK_PROCESSKEY)) #f]       ; a modifier alone; the input method's key
    ;; Alt-F4 closes the window, as everywhere on Windows (WM_CLOSE, so the program hears it)
    [(and (eqv? named 'f4) (equal? mods '(alt)) (not (menu-shortcut-action (wwin-menu w) mods named))) #f]
    [named (drop-translated-char! hwnd) (deliver-key! w hwnd named mods) 0]
    [(and (or (memq 'control mods) (memq 'alt mods) (memq 'meta mods)) (not (altgr?)))
     (define c (vk->char vk))
     (cond [c (drop-translated-char! hwnd) (deliver-key! w hwnd c mods) 0]
           [else #f])]
    [else 0]))                                              ; it types: its WM_CHAR follows

(define (key-up! w vk sys?)
  (define named (vk->named vk))
  (cond
    [(and (alt-vk? vk) (drawn-bar? w)) (post! (host-key w 'key-up 'alt (remq 'alt (pointer-mods)))) 0]
    [(modifier-vk? vk) #f]                                   ; with a native bar, Alt's release opens it
    [else (define k (or named (vk->char vk)))
          (when k (post! (host-key w 'key-up k (pointer-mods))))
          0]))

(define (char! w code)
  (cond
    [(<= #xD800 code #xDBFF) (set-wwin-high-surrogate! w code) 0]
    [else
     (define c (cond [(and (<= #xDC00 code #xDFFF) (wwin-high-surrogate w))
                      (begin0 (integer->char (+ #x10000 (arithmetic-shift (- (wwin-high-surrogate w) #xD800) 10) (- code #xDC00)))
                              (set-wwin-high-surrogate! w #f))]
                     [(<= #xD800 code #xDFFF) #f]
                     [(or (< code #x20) (= code #x7F)) #f]      ; control characters: their keys went as keys
                     [else (integer->char code)]))
     (when c (post! (host-key w 'key-down c (if (key-down? VK_SHIFT) '(shift) '()))))
     0]))

;; ---- the input method (IMM32) ----------------------------------------------------------------------
(define (ime-string himc kind)
  (define bytes (ImmGetCompositionStringW himc kind #f 0))
  (cond
    [(<= bytes 0) ""]
    [else (define p (malloc bytes 'raw))
          (ImmGetCompositionStringW himc kind p bytes)
          (begin0 (wide->string p (quotient bytes 2)) (free p))]))
(define (ime-attrs himc)
  (define n (ImmGetCompositionStringW himc GCS_COMPATTR #f 0))
  (and (> n 0)
       (let ([p (malloc n 'raw)])
         (ImmGetCompositionStringW himc GCS_COMPATTR p n)
         (begin0 (let ([b (make-bytes n)]) (memcpy b p n) b) (free p)))))

(define (composition! w hwnd lp)
  (define himc (ImmGetContext hwnd))
  (when himc
    (when (positive? (bitwise-and lp GCS_RESULTSTR))
      (define s (ime-string himc GCS_RESULTSTR))
      (set-wwin-composition! w #f)
      (post! (host-text w 'commit s 0 0)))
    (when (positive? (bitwise-and lp GCS_COMPSTR))
      (define s (ime-string himc GCS_COMPSTR))
      (define cursor (if (positive? (bitwise-and lp GCS_CURSORPOS)) (ImmGetCompositionStringW himc GCS_CURSORPOS #f 0) -1))
      (define-values (start len) (composition-selection s cursor (and (positive? (bitwise-and lp GCS_COMPATTR)) (ime-attrs himc))))
      (set-wwin-composition! w (and (positive? (string-length s)) s))
      (post! (host-text w 'compose s start len)))
    (ImmReleaseContext hwnd himc)))

;; the composition at the caret, the candidate window under it (device pixels)
(define (place-input-method! w)
  (define r (wwin-input-rect w))
  (when r
    (define hwnd (wwin-hwnd w))
    (define himc (ImmGetContext hwnd))
    (when himc
      (define s (scale-of w))
      (define-values (x y x1 y1) (values (exact-round (* s (rect-x r))) (exact-round (* s (rect-y r)))
                                         (exact-round (* s (+ (rect-x r) (max 1 (rect-w r)))))
                                         (exact-round (* s (+ (rect-y r) (rect-h r))))))
      (ImmSetCompositionWindow himc (make-COMPOSITIONFORM CFS_POINT (make-POINT x y) (make-RECT 0 0 0 0)))
      (ImmSetCandidateWindow himc (make-CANDIDATEFORM 0 CFS_EXCLUDE (make-POINT x y1) (make-RECT x y x1 y1)))
      (ImmReleaseContext hwnd himc))))

(define (set-input-rect! w r)
  (unless (equal? r (wwin-input-rect w))
    (set-wwin-input-rect! w r)
    (when (win32-window-input-enabled? w) (call-as-atomic (lambda () (place-input-method! w)))))
  (void))

(define (set-input-enabled! w on?) (change-input! w (lambda () (set-wwin-input?! w on?))))
;; An input method learns and suggests what is typed: a password field's window has none (rally #339), as Windows' own
;; password boxes have none. The keys still type.
(define (set-secure-input! w on?)
  (unless (wwin-closed? w) (change-input! w (lambda () (set-wwin-secure?! w on?)))))
(define (change-input! w change!)
  (define was? (win32-window-input-enabled? w))
  (change!)
  (define on? (win32-window-input-enabled? w))
  (unless (eq? on? was?)
    (call-as-atomic
     (lambda ()
       (cond [on? (ImmAssociateContextEx (wwin-hwnd w) #f IACE_DEFAULT) (place-input-method! w)]
             [else (ImmAssociateContext (wwin-hwnd w) #f)
                   (when (wwin-composition w) (set-wwin-composition! w #f) (post! (host-text w 'compose "" 0 0)))]))))
  (void))

;; ---- the clipboard ------------------------------------------------------------------------------------
;; another program may hold it for a moment: a few tries
(define (with-clipboard f)
  (let loop ([n 0])
    (cond
      [(not (zero? (call-as-atomic (lambda () (OpenClipboard message-window)))))
       (dynamic-wind void (lambda () (call-as-atomic f)) (lambda () (call-as-atomic CloseClipboard)))]
      [(< n 10) (sleep 0.01) (loop (add1 n))]
      [else (log-warning "rally win32: the clipboard stayed busy") #f])))

(define (clipboard-text)
  (start!)
  (with-clipboard
    (lambda ()
      (define h (GetClipboardData CF_UNICODETEXT))
      (define p (and h (GlobalLock h)))
      (and p (begin0 (string-replace (wide-z->string p) "\r\n" "\n") (GlobalUnlock h))))))

(define (set-clipboard-text! s)
  (start!)
  (define b (string->bytes/utf-16 (string-replace (string-replace s "\r\n" "\n") "\n" "\r\n")))
  (with-clipboard
    (lambda ()
      (define h (GlobalAlloc GMEM_MOVEABLE (+ 2 (bytes-length b))))
      (define p (and h (GlobalLock h)))
      (cond
        [p
         (memcpy p b (bytes-length b))
         (ptr-set! p _uint16 (quotient (bytes-length b) 2) 0)
         (GlobalUnlock h)
         (EmptyClipboard)
         ;; the clipboard owns the memory once SetClipboardData takes it; else it is ours to free
         (unless (SetClipboardData CF_UNICODETEXT h) (GlobalFree h))]
        [else   ; no memory: the clipboard keeps what it had
         (when h (GlobalFree h))
         (log-error "rally win32: no memory for ~a bytes of clipboard text" (bytes-length b))])))
  (void))

;; ---- dialogs: each on an OS thread of its own, whose end comes as a message ----------------------------
(define dialogs (make-hasheqv))   ; number -> (cons dialog answer->event), those that are open
(define dialog-count 0)
(define (show-dialog! d event)
  (start!)
  (define n (add1 dialog-count))
  (set! dialog-count n)
  (hash-set! dialogs n (cons d event))
  (define window message-window)
  (open-dialog! d (lambda () (PostMessageW window WM_RALLY_DIALOG n 0))))
(define (dialog-closed! n)
  (define d (hash-ref dialogs n))
  (hash-remove! dialogs n)
  ;; whatever goes wrong in reading the answer, the program hears one: it may be waiting
  (post! ((cdr d) (guarded #f (dialog-answer! (car d))))))
(define (owner w) (and w (not (wwin-closed? w)) (wwin-hwnd w)))
(define (choose-file! w mode title dir name filters multiple? token)
  (show-dialog! (file-dialog (owner w) mode title dir name filters multiple?)
                (lambda (paths) (host-file-chosen w token paths))))
(define (ask-choice! w message detail buttons default title token)
  (show-dialog! (alert-dialog (owner w) message detail buttons default title)
                (lambda (i) (host-choice-made w token i))))
(define (win32-task-dialog-available?) (task-dialog-available?))

;; ---- what Windows says of looks ------------------------------------------------------------------------------------
(define look (make-system-look))
;; A number the person's settings hold, or #f.
(define (user-setting path name)
  (define v (malloc 4 'raw)) (define n (malloc 4 'raw))
  (ptr-set! n _uint32 4)
  (define r (RegGetValueW HKEY_CURRENT_USER (string-append "Software\\Microsoft\\" path) name RRF_RT_REG_DWORD #f v n))
  (begin0 (and (zero? r) (ptr-ref v _uint32)) (free v) (free n)))
;; High contrast and reduced motion are not read yet, nor another interface font.
(define (read-appearance)
  (define accent (user-setting "Windows\\DWM" "AccentColor"))                    ; #xAABBGGRR
  (define (channel shift) (/ (bitwise-and (arithmetic-shift accent shift) 255) 255))
  (define percent (user-setting "Accessibility" "TextScaleFactor"))              ; 100 to 225
  (make-system-look #:scheme (if (eqv? 0 (user-setting "Windows\\CurrentVersion\\Themes\\Personalize" "AppsUseLightTheme")) 'dark 'light)
                    #:accent (and accent (unit-rgb->hex (channel 0) (channel -8) (channel -16)))
                    #:text-scale (if (and percent (<= 100 percent 225)) (/ percent 100) 1)))
(define (appearance-changed!)
  (define now (read-appearance))
  (unless (equal? now look)
    (set! look now)
    (for ([w (in-hash-values windows)]) (set-dark-title-bar! (wwin-hwnd w)))
    (post! (host-appearance now))))

;; ---- accessibility: AccessKit's UI Automation adapter, one per window ------------------------------------
(define (attach-accessibility w full)
  (cond
    [(eq? (accesskit-available?) #t)
     (define-values (adapter evt pump! a)
       (make-accesskit-adapter (lambda (id action arg) (post! (host-accessibility-action w id action arg)))
                               #:window-name (lambda () (wwin-title w))
                               #:hwnd (wwin-hwnd w) #:wake-message WM_RALLY_ACCESSKIT))
     (set-wwin-ak! w a)
     (set-wwin-ak-pump! w pump!)
     adapter]
    [else (log-info "rally win32: no accessibility bridge: ~a" (accesskit-available?)) #f]))

;; ---- handles ---------------------------------------------------------------------------------------------
(define (win32-handle-counts)
  (define p (GetCurrentProcess))
  (hasheq 'gdi (GetGuiResources p GR_GDIOBJECTS) 'user (GetGuiResources p GR_USEROBJECTS)
          'kernel (or (GetProcessHandleCount p) 0)))

;; ---- displays and full screen -----------------------------------------------------------------------

;; The monitors, the primary one first: its rectangle and what the task bar leaves of it, in desktop pixels (the
;; process is per-monitor DPI aware), and its DPI, by which a screen's points are its pixels.
(struct monitor (handle area work dpi primary?))
(define (monitors)
  (define found '())
  (define each
    (foreign-callback
     (lambda (hmon hdc rect data)
       (define mi (make-MONITORINFO (ctype-sizeof _MONITORINFO) (make-RECT 0 0 0 0) (make-RECT 0 0 0 0) 0))
       (when (not (zero? (GetMonitorInfoW hmon mi)))
         (set! found (cons (monitor hmon (MONITORINFO-rcMonitor mi) (MONITORINFO-rcWork mi) (or (GetDpiForMonitor hmon) 96)
                                    (not (zero? (bitwise-and (MONITORINFO-dwFlags mi) MONITORINFOF_PRIMARY))))
                           found)))
       1)
     monitor-enum-type))
  (call-as-atomic (lambda () (EnumDisplayMonitors #f #f each 0)))
  (void/reference-sink each)
  (define all (reverse found))
  (append (filter monitor-primary? all) (filter-not monitor-primary? all)))

;; Displays of different scales share no desktop in points: a screen's corner is in its own, so its size and what is in
;; it are exact, and corners tell the displays apart and in what order they lie.
(define (monitor->screen m)
  (define k (/ (monitor-dpi m) 96))
  (define a (monitor-area m)) (define w (monitor-work m))
  (define (extent from to) (/ (- to from) k))
  (host-screen (/ (RECT-left a) k) (/ (RECT-top a) k) (extent (RECT-left a) (RECT-right a)) (extent (RECT-top a) (RECT-bottom a)) k
               (rect (extent (RECT-left a) (RECT-left w)) (extent (RECT-top a) (RECT-top w))
                     (extent (RECT-left w) (RECT-right w)) (extent (RECT-top w) (RECT-bottom w)))))
(define (screens) (map monitor->screen (monitors)))
(define (monitor-of r)   ; the one that holds most of r, or is nearest
  (define h (call-as-atomic (lambda () (MonitorFromRect r MONITOR_DEFAULTTONEAREST))))
  (define all (monitors))
  (or (findf (lambda (m) (ptr-equal? h (monitor-handle m))) all) (car all)))

;; ---- where a window is ------------------------------------------------------------------------------

;; Its frame's rectangle, or the one it goes back to, in desktop pixels
(define (normal-rect w)
  (define hwnd (wwin-hwnd w))
  (define r (make-RECT 0 0 0 0))
  (cond
    [(and (zero? (IsZoomed hwnd)) (zero? (IsIconic hwnd))) (GetWindowRect hwnd r) r]
    [else
     (define p (make-WINDOWPLACEMENT (ctype-sizeof _WINDOWPLACEMENT) 0 0 (make-POINT 0 0) (make-POINT 0 0) r))
     (GetWindowPlacement hwnd p)
     (define n (WINDOWPLACEMENT-rcNormalPosition p))
     ;; measured from the work area, not the monitor: a task bar on the left or on top is not counted
     (define m (monitor-of n))
     (define dx (- (RECT-left (monitor-work m)) (RECT-left (monitor-area m))))
     (define dy (- (RECT-top (monitor-work m)) (RECT-top (monitor-area m))))
     (make-RECT (+ (RECT-left n) dx) (+ (RECT-top n) dy) (+ (RECT-right n) dx) (+ (RECT-bottom n) dy))]))

;; x is the content's left edge: the frame beside it is a sizing border that Windows 10 and 11 do not draw, so a window
;; at the display's left edge is at 0. y is the title bar's top.
(define (window-place w)
  (define o (wwin-options w))
  (define saved (hash-ref restore w #f))
  (define r (if saved (full-normal saved) (call-as-atomic (lambda () (normal-rect w)))))
  (define m (monitor-of r))
  (define k (/ (monitor-dpi m) 96))
  (define-values (left _t fw fh) (frame-extents o (monitor-dpi m)))
  (define s (monitor->screen m))
  (define (points v) (/ v k))
  (placement (rect (host-screen-x s) (host-screen-y s) (host-screen-w s) (host-screen-h s))
             (points (- (+ (RECT-left r) left) (RECT-left (monitor-area m))))
             (points (- (RECT-top r) (RECT-top (monitor-area m))))
             (max 1 (points (- (RECT-right r) (RECT-left r) fw))) (max 1 (points (- (RECT-bottom r) (RECT-top r) fh)))
             (cond [saved 'fullscreen]
                   ;; not shown yet, it will be
                   [(if (wwin-shown? w) (not (zero? (IsZoomed (wwin-hwnd w)))) (window-options-maximized? o)) 'maximized]
                   [else 'normal])))

;; Full screen as Windows programs do it: the window loses its frame and covers the monitor; leaving
;; gives back its style and place. window -> full, while full screen: normal is what it goes back to when it was
;; maximized before.
(struct full (style rect normal))
(define restore (make-weak-hasheq))
(define (set-fullscreen! w i)
  (unless (wwin-closed? w)
    (define hwnd (wwin-hwnd w))
    (call-as-atomic
     (lambda ()
       (cond
         [i
          (unless (hash-ref restore w #f)
            (define r (make-RECT 0 0 0 0))
            (GetWindowRect hwnd r)
            (hash-set! restore w (full (GetWindowLongPtrW hwnd GWL_STYLE) r (normal-rect w))))
          (define m (monitor-area (list-ref (monitors) i)))
          (SetWindowLongPtrW hwnd GWL_STYLE (bitwise-ior WS_POPUP WS_VISIBLE))
          (SetWindowPos hwnd HWND_TOP (RECT-left m) (RECT-top m) (- (RECT-right m) (RECT-left m))
                        (- (RECT-bottom m) (RECT-top m)) SWP_FRAMECHANGED)]
         [(hash-ref restore w #f)
          => (lambda (saved)
               (define r (full-rect saved))
               (hash-remove! restore w)
               (SetWindowLongPtrW hwnd GWL_STYLE (full-style saved))
               (SetWindowPos hwnd HWND_TOP (RECT-left r) (RECT-top r) (- (RECT-right r) (RECT-left r))
                             (- (RECT-bottom r) (RECT-top r)) (bitwise-ior SWP_FRAMECHANGED SWP_NOZORDER)))])))))

;; The pointer's shape: kept for the next WM_SETCURSOR, and shown at once while the pointer is over the window.
(define (set-cursor! w shape)
  (set-wwin-cursor! w shape)
  (when (and (not (wwin-closed? w)) (wwin-tracking? w))
    (call-as-atomic (lambda () (SetCursor (win-cursor shape))))))
;; Windows has no open or closed hand of its own: grab is the link's hand, grabbing the four arrows.
(define (win-cursor shape)
  (LoadCursorW #f (case shape
                    [(text) IDC_IBEAM] [(pointer grab) IDC_HAND] [(col-resize) IDC_SIZEWE] [(row-resize) IDC_SIZENS]
                    [(crosshair) IDC_CROSS] [(grabbing) IDC_SIZEALL] [(not-allowed) IDC_NO] [else IDC_ARROW])))

;; ---- the backend ------------------------------------------------------------------------------------
(define win32-backend
  (backend 'win32 start!
           (lambda () (semaphore-peek-evt queue-sema))
           take-queued!
           open-window present! window-size scale-of set-title!
           close! request-frame! set-input-rect! set-input-enabled!
           (lambda (w mb) (unless (wwin-closed? w) (call-as-atomic (lambda () (set-window-menu-bar! (wwin-hwnd w) (wwin-menu w) mb)))))
           attach-accessibility
           set-clipboard-text!
           (lambda () (start!) look)
           choose-file! ask-choice!
           screens set-fullscreen! set-cursor!
           ;; the system answers at once
           (lambda (on-text) (on-text (clipboard-text)))
           window-place to-front!
           ;; dragging to and from other applications: rally #311
           (lambda (w data actions picture) #f) void
           #f #f #f resize! set-secure-input!))
