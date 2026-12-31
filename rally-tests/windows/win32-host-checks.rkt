#lang racket/base
;; The Win32 host's checks (Windows, RALLY_HOST=win32, a process of its own:
;; run it by itself, with raco test). Input is sent to the window as Windows sends it
;; (SendMessageW for one message, PostMessageW for the message loop's own path, with the thread's
;; keyboard state set for modifiers); dialogs are answered by a Racket thread, which runs while they are
;; up; UI Automation is asked from another process (Windows PowerShell's
;; UIAutomationClient), as a screen reader asks. Every check that allocates handles runs under a
;; budget: the process's GDI, USER and kernel handle counts after many windows, frames and menu
;; updates must come back to where they were (rackmac #704, #725, #752).
;; What this cannot check on a CI runner: typing with a real input method (it is given its text here), a DPI
;; change between monitors, Narrator speaking. They are listed in rally #54.
(require "../temp.rkt" rackunit racket/class racket/list racket/file racket/port racket/match racket/system racket/string
         ffi/unsafe
         "../../rally/private/base/geom.rkt" "../../rally/private/tree/element-author.rkt" "../../rally/private/mechanisms/layout.rkt" "../../rally/private/runtime/root.rkt" "../../rally/private/mechanisms/menu-bar.rkt"
         "../host-contract.rkt" "../missing.rkt" "../pixels.rkt" "../../rally/private/controls/simple.rkt" "../../rally/private/controls/choice.rkt" "../../rally/private/elements/text-field.rkt" "../../rally/private/elements/text.rkt" "../../rally/private/tree/drag.rkt" compiler/find-exe "../../rally/private/theme/default.rkt" "../../rally/private/drawing/system-look.rkt"
         "../../rally/private/host/headless.rkt" "../../rally/private/windows/window.rkt"
         (only-in "../../rally/private/host/native/driver.rkt" native-window-handle native-window-frame-times open-windows))

(define here (let-values ([(d n _) (split-path (variable-reference->module-source (#%variable-reference)))]) d))
(require (only-in "../../rally/private/tree/signal.rkt" signal signal-set!) (only-in "../../rally/private/tree/keep-awake.rkt" awake? keep-awake! let-sleep!) (only-in "../../rally/private/tree/semantics.rkt" semantics) (only-in "../../rally/private/tree/service.rkt" program-id program-name set-program!)
         (only-in "../../rally/private/host/native/driver.rkt" native-window-root) (only-in "../../rally/private/drawing/print-page.rkt" print-page) (only-in "../../rally/private/drawing/gfx.rkt" fill-rect!) (only-in "../../rally/private/drawing/text-layout.rkt" draw-text-layout! lay-out-text styled-run) (only-in "../../rally/private/drawing/font.rkt" font))
(define win32 (build-path here 'up 'up "rally" "private" "host" "win32"))
(define (from file name) (dynamic-require (build-path win32 file) name))

(check-eq? (current-host) 'win32 "RALLY_HOST=win32 selects the Win32 host")
(current-host-loop 'stepped)
(check-host-contract (from "backend.rkt" 'win32-backend))
;; the backend's warnings (a dialog that failed, no DPI awareness) in the log
(define warnings (make-log-receiver (current-logger) 'warning))
(void (thread (lambda () (let loop () (eprintf "log: ~a\n" (vector-ref (sync warnings) 1)) (loop)))))

(define hwnd-of (from "backend.rkt" 'win32-window-hwnd))
(define handle-counts (from "backend.rkt" 'win32-handle-counts))
(define string->bytes/utf-16 (from "ffi.rkt" (quote string->bytes/utf-16)))
(define presented-argb (from "backend.rkt" 'win32-window-presented-argb))
(define scale-of (from "backend.rkt" 'win32-window-scale-of))
(define input-enabled? (from "backend.rkt" 'win32-window-input-enabled?))
(define popups-of (from "backend.rkt" 'win32-window-popups))
(define dpi-aware? (from "backend.rkt" 'win32-dpi-aware?))
(define task-dialog? (from "backend.rkt" 'win32-task-dialog-available?))
(define popup-hwnd (from "popups.rkt" 'popup-hwnd))
(define popup-argb (from "popups.rkt" 'popup-argb))
(define popup-margins (from "popups.rkt" 'popup-margins))

;; test-only Win32 calls
(define user32 (ffi-lib "user32"))
(define-syntax-rule (defu name type) (define name (get-ffi-obj 'name user32 type)))
(define-syntax-rule (_wfun a ...) (_fun a ...))
(defu SendMessageW (_wfun _pointer _uint32 _uintptr _intptr -> _intptr))
(defu PostMessageW (_wfun _pointer _uint32 _uintptr _intptr -> _int))
(defu SetKeyboardState (_wfun _bytes -> _int))
(defu GetKeyboardState (_wfun _bytes -> _int))
(defu MapVirtualKeyW (_wfun _uint32 _uint32 -> _uint32))
(defu IsWindowVisible (_wfun _pointer -> _int))
(defu IsWindowEnabled (_wfun _pointer -> _int))
(defu GetClientRect (_wfun _pointer _bytes -> _int))
(defu GetWindow (_wfun _pointer _uint32 -> _pointer))
(defu GetWindowRect (_wfun _pointer _bytes -> _int))
(defu GetForegroundWindow (_wfun -> _pointer))
(defu GetClassNameW (_wfun _pointer _bytes _int -> _int))
(define (class-name h)
  (define b (make-bytes 512 0))
  (define n (GetClassNameW h b 256))
  (list->string (for/list ([i (in-range n)]) (integer->char (integer-bytes->integer b #f #f (* 2 i) (* 2 (add1 i)))))))
;; Asked from another OS thread than the window's, so not with GetWindowTextW, which would send the dialog a message
(defu InternalGetWindowText (_wfun _pointer _bytes _int -> _int))
(define (title-of h)
  (define b (make-bytes 1024 0))
  (define n (InternalGetWindowText h b 512))
  (list->string (for/list ([i (in-range n)]) (integer->char (integer-bytes->integer b #f #f (* 2 i) (* 2 (add1 i)))))))
(define DwmGetWindowAttribute (get-ffi-obj "DwmGetWindowAttribute" (ffi-lib "dwmapi") (_wfun _pointer _uint32 (on? : (_ptr o _int)) (_uint32 = 4) -> (hr : _int32) -> (and (zero? hr) on?))))
(define (title-bar-dark? h) (eqv? 1 (DwmGetWindowAttribute h 20)))   ; DWMWA_USE_IMMERSIVE_DARK_MODE
(defu SetWindowPos (_wfun _pointer _pointer _int _int _int _int _uint32 -> _int))
(defu GetDpiForWindow (_wfun _pointer -> _uint32))
(define WM_MOUSEMOVE #x200) (define WM_KEYDOWN #x100) (define WM_CHAR #x102) (define WM_LBUTTONDOWN #x201) (define WM_LBUTTONUP #x202)
(define WM_COMMAND #x111) (define WM_CLOSE #x10) (define WM_SIZE 5) (define WM_GETOBJECT #x3D)
(define WM_IME_ENDCOMPOSITION #x10E)
(define WM_SYSCOMMAND #x112) (define SC_SIZE #xF000) (define SC_KEYMENU #xF100)
(define VK_RETURN 13) (define VK_ESCAPE 27)
(define VK_SHIFT #x10) (define VK_CONTROL #x11) (define VK_TAB 9) (define VK_RIGHT #x27) (define VK_BACK 8)
(define GW_ENABLEDPOPUP 6) (define TDM_CLICK_BUTTON (+ #x400 102)) (define IDOK 1) (define IDCANCEL 2)

;; each check names itself first (stderr, unbuffered), so a CI log shows where a hang is
(define-syntax-rule (check-case name body ...)
  (begin (eprintf "-- ~a\n" name) (test-case name body ...)))

(define (settle [n 6]) (for ([_ (in-range n)]) (run-host-step! #:timeout 0.02)))
(define (lparam x y) (bitwise-ior (bitwise-and x #xFFFF) (arithmetic-shift (bitwise-and y #xFFFF) 16)))

;; the thread's keyboard state with these virtual keys down, while thunk runs
(define (with-keys-down vks thunk)
  (define saved (make-bytes 256 0))
  (GetKeyboardState saved)
  (define st (bytes-copy saved))
  (for ([vk (in-list vks)]) (bytes-set! st vk #x80))
  (SetKeyboardState st)
  (dynamic-wind void thunk (lambda () (SetKeyboardState saved))))

;; ---- the window ------------------------------------------------------------------------------------

(define clicks 0)
(define ok (button "OK" #:action (lambda () (set! clicks (add1 clicks)))))
(define name (text-field #:value "ab"))
(define (tree [ok ok] [name name]) (column #:padding 10 #:gap 6 #:align 'start ok name))
(define w (open-window (tree) #:title "Rally on Win32" #:width 320 #:height 160 #:theme light-theme))
(define h (native-window-handle w))
(define hwnd (hwnd-of h))
(settle)
(define r (window-root w))
(define scale (scale-of h))
(eprintf "win32 host: DPI ~a, scale ~a, per-monitor aware: ~a, task dialog: ~a\n"
        (GetDpiForWindow hwnd) scale (dpi-aware?) (task-dialog?))
(define (px v) (exact-floor (* scale v)))
(define (exact-floor v) (inexact->exact (floor v)))

(check-case "no racket/gui in the process"
  (check-false (module-declared? 'racket/gui/base #f))
  (check-false (module-declared? 'mred #f)))

(check-case "the window shows Rally's tree: the presented pixels are the headless host's"
  (check-true (> (rect-w (element-bounds ok)) 0))
  (check-true (pair? (native-window-frame-times w)) "frames ran")
  (define hl (make-headless (tree (button "OK") (text-field #:value "ab")) #:width 320 #:height 160 #:scale scale #:theme light-theme))
  (define bm (window-picture hl))
  (define p (make-bytes 4))
  (for ([pt (in-list '((3 3) (40 20) (60 52) (300 150)))])
    (define-values (x y) (values (px (car pt)) (px (cadr pt))))
    (get-argb-pixels bm x y 1 1 p #:unscaled? #t)
    (check-equal? (presented-argb h x y) (bytes->list p) (format "pixel ~a" pt))))

(check-case "the window's client area is the size asked for, in points at the window's DPI"
  (define rc (make-bytes 16 0))
  (GetClientRect hwnd rc)
  (check-equal? (integer-bytes->integer rc #t #f 8 12) (inexact->exact (round (* scale 320))))
  (check-equal? (integer-bytes->integer rc #t #f 12 16) (inexact->exact (round (* scale 160)))))

;; ---- input -------------------------------------------------------------------------------------------

(define (click! x y)
  (SendMessageW hwnd WM_LBUTTONDOWN 1 (lparam (px x) (px y)))
  (SendMessageW hwnd WM_LBUTTONUP 0 (lparam (px x) (px y)))
  (settle))
(defu ClientToScreen (_wfun _pointer _bytes -> _int))
(defu SetCursorPos (_wfun _int _int -> _int))
;; a pixel of a window's content, as one on the screen
(define (on-screen-at hwnd x y)
  (define b (bytes-append (integer->integer-bytes x 4 #t #f) (integer->integer-bytes y 4 #t #f)))
  (ClientToScreen hwnd b)
  (values (integer-bytes->integer b #t #f 0 4) (integer-bytes->integer b #t #f 4 8)))
(define (key! vk) (SendMessageW hwnd WM_KEYDOWN vk 1) (settle))
(define (char! c) (SendMessageW hwnd WM_CHAR (char->integer c) 1) (settle))

(check-case "a click reaches the button; keys reach the focused field"
  (define b (element-absolute-bounds ok))
  (click! (+ (rect-x b) 8) (+ (rect-y b) 8))
  (check-equal? clicks 1)
  (check-false (input-enabled? h) "no input method while a button has the focus")
  (key! VK_TAB)
  (check-eq? (root-focused r) name)
  (check-true (input-enabled? h) "the input method is on in a text field")
  (key! VK_RIGHT)
  (char! #\c)
  (check-equal? (text-field-value name) "abc" "a character key types")
  (key! VK_BACK)
  (check-equal? (text-field-value name) "ab")
  (with-keys-down (list VK_CONTROL) (lambda () (key! (char->integer #\Z))))
  (check-equal? (text-field-value name) "abc" "Control-Z reaches the field as z with control")
  (set-property! name 'obscured? #t) (settle)
  (check-false (input-enabled? h) "no input method for a password (#339)")
  (char! #\d)
  (check-equal? (text-field-value name) "abcd" "it types all the same")
  (key! VK_BACK)
  (set-property! name 'obscured? #f) (settle)
  (check-true (input-enabled? h)))

(check-case "a key posted to the window goes through the message loop: TranslateMessage makes its character"
  (define before (text-field-value name))
  (define scan (MapVirtualKeyW (char->integer #\D) 0))
  (PostMessageW hwnd WM_KEYDOWN (char->integer #\D) (bitwise-ior 1 (arithmetic-shift scan 16)))
  (settle)
  (check-equal? (text-field-value name) (string-append before "d")))

(check-case "a character outside the BMP comes as two WM_CHARs and arrives as one character"
  (define before (text-field-value name))
  (SendMessageW hwnd WM_CHAR #xD83D 1)
  (SendMessageW hwnd WM_CHAR #xDE00 1)
  (settle)
  (check-equal? (text-field-value name) (string-append before "\U1F600")))

(check-case "an input method's composition ending with nothing committed clears it"
  (SendMessageW hwnd WM_IME_ENDCOMPOSITION 0 0)
  (settle)
  (check-false ((from "backend.rkt" 'win32-window-composition) h)))

;; A Japanese input method, where Windows has one (rally #102), as GitHub's machines do.
;; The composition is given to it as an input pad gives it one.
(define imm32 (ffi-lib "imm32"))
(define-syntax-rule (defimm name type) (define name (get-ffi-obj 'name imm32 type)))
(defimm ImmGetContext (_wfun _pointer -> _pointer))
(defimm ImmReleaseContext (_wfun _pointer _pointer -> _int))
(defimm ImmGetCompositionStringW (_wfun _pointer _uint32 _pointer _uint32 -> _long))
(defimm ImmIsIME (_wfun _pointer -> _int))
(defimm ImmSetOpenStatus (_wfun _pointer _int -> _int))
(defimm ImmSetCompositionStringW (_wfun _pointer _uint32 _pointer _uint32 _pointer _uint32 -> _int))
(defimm ImmNotifyIME (_wfun _pointer _uint32 _uint32 _uint32 -> _int))
(defu LoadKeyboardLayoutW (_wfun _string/utf-16 _uint32 -> _pointer))
(defu ActivateKeyboardLayout (_wfun _pointer _uint32 -> _pointer))
(defu SetForegroundWindow (_wfun _pointer -> _int))
(defu SetFocus (_wfun _pointer -> _pointer))
(define GCS_COMPSTR 8) (define SCS_SETSTR 9) (define NI_COMPOSITIONSTR #x15) (define CPS_COMPLETE 1) (define CPS_CANCEL 4)
(define japanese (LoadKeyboardLayoutW "00000411" 1))
(cond
  [(or (not japanese) (zero? (ImmIsIME japanese))) (eprintf "win32 host: no Japanese input method, so composing is not checked\n")]
  [else
   (check-case "a Japanese input method composes in the field, commits, and gives up"
     (define before (text-field-value name))
     (define english (ActivateKeyboardLayout japanese 0))
     ;; Microsoft's composes only in the window that has the keyboard
     (SetForegroundWindow hwnd) (SetFocus hwnd)
     (settle)
     (define context (ImmGetContext hwnd))
     (define (composing) ((from "backend.rkt" 'win32-window-composition) h))
     (define (compose! s)
       (define bs (string->bytes/utf-16 s))
       (define p (malloc 'raw (bytes-length bs)))   ; the window's procedure runs meanwhile
       (memcpy p bs (bytes-length bs))
       (check-false (zero? (ImmSetCompositionStringW context SCS_SETSTR p (bytes-length bs) #f 0)))
       (free p)
       (settle)
       (for ([_ 20] #:unless (composing)) (settle)))
     (ImmSetOpenStatus context 1)
     (compose! "にほんご")
     (cond
       [(and (not (composing)) (zero? (ImmGetCompositionStringW context GCS_COMPSTR #f 0)))
        (eprintf "win32 host: the Japanese input method took no composition from a program, so composing is not checked\n")]
       [else
        (check-equal? (composing) "にほんご")
        (check-equal? (text-field-value name) before "nothing is typed yet")
        (compose! "日本\U20BB7")
        (check-equal? (composing) "日本\U20BB7" "a character outside the BMP")
        (ImmNotifyIME context NI_COMPOSITIONSTR CPS_COMPLETE 0) (settle)
        (check-false (composing))
        (check-equal? (text-field-value name) (string-append before "日本\U20BB7"))
        (compose! "か")
        (ImmNotifyIME context NI_COMPOSITIONSTR CPS_CANCEL 0) (settle)
        (check-false (composing))
        (check-equal? (text-field-value name) (string-append before "日本\U20BB7") "given up")])
     (ImmSetOpenStatus context 0)
     (ImmReleaseContext hwnd context)
     (when english (ActivateKeyboardLayout english 0))
     (settle))])

;; ---- the menu bar --------------------------------------------------------------------------------

(check-case "the drawn menu bar runs its commands by their keys, and holds no USER handle however often it changes"
  (define ran 0)
  (define saved 0)
  (define seventh 0)
  (define (bar n)
    (menu-bar (bar-menu "File" (menu-command (format "Open ~a" n) (lambda () (set! ran (add1 ran))) #:shortcut '((control #\o) (control #\j)))
                        menu-separator
                        (submenu "Recent" (menu-command "Save" (lambda () (set! saved (add1 saved))) #:enabled? (even? n) #:checked? (odd? n)
                                                        #:shortcut '(control #\s)))
                        (menu-command "Seventh" (lambda () (set! seventh (add1 seventh))) #:shortcut '(control shift #\7)))
              (bar-menu "Edit && Go" (menu-command "Undo" void #:enabled? (even? n) #:icon 'add))))
  (set-menu-bar! (bar 0))
  (settle)
  (define before (handle-counts))
  (for ([n (in-range 1 1001)]) (set-menu-bar! (bar n)))
  (settle)
  (check-true (<= (hash-ref (handle-counts) 'user) (hash-ref before 'user)) "no USER handle more after 1000 updates")
  ;; Control-O is the menu's: the field does not see it
  (define text-before (text-field-value name))
  (define (control! c . more) (with-keys-down (cons VK_CONTROL more) (lambda () (key! (char->integer c)))))
  (control! #\O)
  (check-equal? ran 1 "a shortcut runs its command")
  (control! #\J)
  (check-equal? ran 2 "so does its second, which the menu does not show (#296)")
  (control! #\S)
  (check-equal? saved 1 "one in a submenu too (#194)")
  (control! #\7)
  (check-equal? seventh 0)
  (control! #\7 VK_SHIFT)
  (check-equal? seventh 1 "Shift with a digit is the key, whatever Shift makes it type (#394)")
  (check-equal? (text-field-value name) text-before))

;; ---- popups past the window's edge (#295) ------------------------------------------------------------

(check-case "a choice in a small window opens in a window of its own past the edge, and is used there"
  (define chosen #f)
  (define c (choice (for/list ([i (in-range 14)]) (format "Item ~a" i)) #:on-change (lambda (i) (set! chosen i))))
  (define w2 (open-window (column #:padding 8 #:align 'start c) #:title "Small" #:width 200 #:height 60 #:theme light-theme
                          #:x 300 #:y 120 #:menu-bar? #f))
  (define h2 (native-window-handle w2))
  (settle)
  (define front (GetForegroundWindow))
  (root-focus! (window-root w2) c) (root-key! (window-root w2) 'key-down #\space)
  (settle)
  (check-equal? (length (popups-of h2)) 1)
  (define p (car (popups-of h2)))
  (define list-el (car (root-overlays (window-root w2))))
  (define b (element-absolute-bounds list-el))
  (check-true (> (rect-bottom b) 200) "past the window's bottom")
  (check-false (zero? (IsWindowVisible (popup-hwnd p))))
  (check-true (ptr-equal? (GetWindow (popup-hwnd p) 4) (hwnd-of h2)) "GW_OWNER")
  (check-equal? (GetForegroundWindow) front "it takes no activation")
  (check-equal? (car (popup-argb p (px (/ (rect-w b) 2)) (px (/ (rect-h b) 2)))) 255)
  (check-true (< (car (popup-argb p 0 0)) 255) "its corner shows what is behind")
  ;; a click on its last row, in the popup's own coordinates; its shadow's margins are round it
  (match-define (list left top _ _) (popup-margins p))
  (define-values (x y) (values (px (+ left 20)) (px (+ top (- (rect-h b) 12)))))
  (define at (lparam x y))
  ;; the pointer itself goes there, or Windows tells at once that it left
  (call-with-values (lambda () (on-screen-at (popup-hwnd p) x y)) SetCursorPos)
  (SendMessageW (popup-hwnd p) WM_MOUSEMOVE 0 at)
  (settle)
  (check-equal? (root-hovered (window-root w2)) list-el)
  (SendMessageW (popup-hwnd p) WM_LBUTTONDOWN 1 at)
  (SendMessageW (popup-hwnd p) WM_LBUTTONUP 0 at)
  (settle)
  (check-equal? chosen "Item 13")
  (check-equal? (popups-of h2) '() "choosing closes it")
  (window-close! w2)
  (settle))

;; ---- drags, with the real pointer ------------------------------------------------------------------
(defu mouse_event (_wfun _uint32 _int32 _int32 _uint32 _uintptr -> _void))
(define (on-top! hwnd) (SetWindowPos hwnd (cast -1 _intptr _pointer) 0 0 0 0 #x13))   ; topmost; no move, size or activation

(check-case "drags between two windows and with another application (#16, #311)"
  (define heard '())
  (define (hear! . v) (set! heard (append heard (list v))))
  (define (heard!) (begin0 heard (set! heard '())))
  (define pear
    (text "pear" #:height 60 #:drag (lambda (x y) (drag (drag-data #:text "pear ✓" #:files '("C:\\pear 1.txt") #:value 'pear)
                                                        #:preview (text "a pear") #:on-end (lambda (a) (hear! 'ended a))))))
  (define basket
    (text "basket" #:height 60
          #:drop (drop-target #:over drop-event-action
                              #:on-drop (lambda (e action)
                                          (define d (drop-event-data e))
                                          (hear! action (drag-data-text d) (drag-data-files d) (drag-data-value d))))))
  (define (open title el y)
    (open-window (column #:align 'stretch el) #:title title #:x 40 #:y y #:width 200 #:height 60 #:theme light-theme #:menu-bar? #f))
  (define-values (from to) (values (open "Rally drag from" pear 40) (open "Rally drag to" basket 200)))
  (define-values (peer peer-out peer-in _err)
    (subprocess #f #f (current-error-port) (find-exe) "-l" "racket/base" "-e"
                (format "(require (submod (file ~s) main))" (path->string (build-path here "drag-peer.rkt")))))
  (define said '())
  (void (thread (lambda () (let loop () (define v (read peer-out)) (unless (eof-object? v) (set! said (append said (list v))) (loop))))))
  (define (said!) (begin0 said (set! said '())))
  (define (wait-for done?) (for ([_ 200] #:unless (done?)) (settle 1)))
  (define (ended?) (assq 'ended heard))
  ;; a place in a window's content, in points, as one on the screen
  (define ((at hwnd x y)) (on-screen-at hwnd (px x) (px y)))
  ;; a hand runs beside the loop, since Windows loops by itself while something is dragged
  (define (drag! from to)
    (define-values (x0 y0) (from))
    (define-values (x1 y1) (to))
    (define hand
      (thread (lambda ()
                (SetCursorPos x0 y0) (sleep 0.1)
                (mouse_event 2 0 0 0 0) (sleep 0.1)
                (for ([i (in-range 1 11)])
                  (define (part a b) (inexact->exact (round (+ a (* (/ i 10) (- b a))))))
                  (SetCursorPos (part x0 x1) (part y0 y1)) (sleep 0.06))
                (SetCursorPos (add1 x1) y1) (sleep 0.4)
                (mouse_event 4 0 0 0 0) (sleep 0.1))))
    (wait-for (lambda () (thread-dead? hand))))
  (dynamic-wind
   void
   (lambda ()
     (for ([_ 5] #:unless (assq 'ready said)) (wait-for (lambda () (assq 'ready said))))
     (define peer-hwnd (cast (cadr (assq 'ready said)) _intptr _pointer))
     (said!)
     (define-values (from-hwnd to-hwnd) (values (hwnd-of (native-window-handle from)) (hwnd-of (native-window-handle to))))
     (for-each on-top! (list from-hwnd to-hwnd peer-hwnd))
     (settle)
     (define-values (source target) (values (at from-hwnd 50 30) (at to-hwnd 50 30)))
     (drag! source target)
     (wait-for ended?)
     (check-equal? (heard!) '((move "pear ✓" ("C:\\pear 1.txt") pear) (ended move)) "to another window, value and all")
     (drag! source (at peer-hwnd 50 90))
     (wait-for (lambda () (and (ended?) (pair? said))))
     (check-equal? (said!) '((dropped copy "pear ✓" ("C:\\pear 1.txt"))) "to another application, a copy")
     (check-equal? (heard!) '((ended copy)))
     (drag! (at peer-hwnd 50 30) target)
     (wait-for (lambda () (and (pair? heard) (pair? said))))
     (check-equal? (heard!) '((copy "from the peer ✓" ("C:\\a b.txt" "C:\\dïr\\#1.txt") #f)) "from another application")
     (check-equal? (said!) '((ended copy)))
     (drag! source target)
     (wait-for ended?)
     (check-equal? (length (heard!)) 2 "and the next drag works"))
   (lambda ()
     (mouse_event 4 0 0 0 0)
     (close-output-port peer-in)
     (unless (sync/timeout 3 peer) (subprocess-kill peer #t))
     (close-input-port peer-out)
     (window-close! from)
     (window-close! to)
     (settle))))

;; ---- host services ---------------------------------------------------------------------------------

(check-case "call-soon and call-after run on the driver's thread; a cancelled timer never runs"
  (define log '())
  (call-soon (lambda () (set! log (cons 'soon log))))
  (define cancel (call-after 10 (lambda () (set! log (cons 'cancelled log)))))
  (cancel)
  (call-after 20 (lambda () (set! log (cons 'after log))))
  (for ([_ (in-range 50)] #:break (memq 'after log)) (run-host-step! #:timeout 0.02))
  (check-equal? (reverse log) '(soon after)))

(check-case "the clipboard is Windows' (CF_UNICODETEXT, CRLF lines); the appearance is the setting's"
  (set-clipboard-text! "rally on win32\nsecond line \U1F600")
  (check-equal? (wait-for-answer request-clipboard-text) "rally on win32\nsecond line \U1F600")
  (check-pred system-look? (system-appearance)))

;; ---- loops Windows runs itself, and dialogs ------------------------------------------------------------
;; A Racket thread plays the person: it finds the dialog and answers it, which it can only do if
;; Racket's threads run while the dialog is up (rally #100). It ends with the answer given, or #f.
(define (popup-of owner)
  ;; GW_ENABLEDPOPUP answers the window itself while no popup is up
  (define d (GetWindow owner GW_ENABLEDPOPUP))
  (and d (not (ptr-equal? d owner)) d))
(define (answer-dialog-with! f #:over [owner hwnd])
  (thread
   (lambda ()
     ;; a minute: the first file dialog of a machine loads much of the shell, and one that nobody answers holds the check for good (#523)
     (define dlg (for/or ([_ 600]) (sleep 0.1) (popup-of owner)))
     (cond
       [(not dlg) (eprintf "  no dialog came up\n")]
       [else
        (eprintf "  dialog: ~a\n" (class-name dlg))
        (sleep 0.3)   ; it has set itself up
        (f dlg)
        ;; still up 3 s after its answer: closed, so the check fails, not hangs
        (unless (for/or ([_ 30]) (sleep 0.1) (not (popup-of owner)))
          (eprintf "  the dialog ignored its answer; closing it\n")
          (PostMessageW dlg WM_CLOSE 0 0))]))))

;; Whether Windows' own loop has the window's thread: it sizes or moves the window, or shows a menu
(defu GetWindowThreadProcessId (_wfun _pointer _pointer -> _uint32))
(defu GetGUIThreadInfo (_wfun _uint32 _bytes -> _int))
(define gui-thread (GetWindowThreadProcessId hwnd #f))
(define (in-system-loop?)
  (define info (make-bytes 72 0))   ; a GUITHREADINFO: its size, then its flags
  (integer->integer-bytes 72 4 #f #f info 0)
  (and (not (zero? (GetGUIThreadInfo gui-thread info)))
       (not (zero? (bitwise-and (integer-bytes->integer info #f #f 4 8) (bitwise-ior 2 4 8 16))))))   ; GUI_INMOVESIZE, and three of menus
;; Waits for ok?, 30 seconds at most, on a thread that is not the interface's
(define (soon? ok?) (for/or ([_ 3000]) (or (ok?) (begin (sleep 0.01) #f))))

;; How often a thread that sleeps 5 ms got to run while Windows looped in the system command cmd, which posted keys end once that
;; is over 25 times; #f when Windows did not loop. Windows can end its loop by itself before that, when something else on the desktop
;; takes the mouse or comes to the front; then it is asked again, three times in all (#523)
(define (turns-during cmd lp . keys)
  (for/or ([_ 3]) (turns-during-once cmd lp keys)))
(define (turns-during-once cmd lp keys)
  (define n 0)
  (define ticker (thread (lambda () (let loop () (sleep 0.005) (set! n (add1 n)) (loop)))))
  (define during #f)
  (define person (thread (lambda ()
                           (when (soon? in-system-loop?)
                             (define before n)
                             (soon? (lambda () (> n (+ before 25))))
                             (when (in-system-loop?)
                               (set! during (- n before))
                               (for ([k (in-list keys)]) (PostMessageW hwnd WM_KEYDOWN k 1) (sleep 0.05)))))))
  (PostMessageW hwnd WM_SYSCOMMAND cmd lp)
  (settle 40)
  (thread-wait person)
  (settle 10)
  (kill-thread ticker)
  during)
(check-case "Racket's threads run while the window is being sized, and the content follows (rally #104)"
  (define w0 (root-width r))
  ;; the keyboard's sizing: Right picks the edge, then moves it; Enter ends it
  (define n (turns-during SC_SIZE 0 VK_RIGHT VK_RIGHT VK_RIGHT VK_RIGHT VK_RETURN))
  (eprintf "  ~a turns; width ~a -> ~a\n" n w0 (root-width r))
  (check-true (and n (> n 20)))
  (check-true (> (root-width r) w0)))
;; The window's own menu (Alt+Space): Rally draws its menu bar itself, so a letter would open nothing
(check-case "Racket's threads run while a native menu is open"
  (define n (turns-during SC_KEYMENU (char->integer #\space) VK_ESCAPE VK_ESCAPE))
  (eprintf "  ~a turns\n" n)
  (check-true (and n (> n 20))))
;; Two alerts that open at the same moment. The first check must come before any other alert of this process: Windows sets
;; its task dialogs up at the first one (#395)
(define (check-two-alerts)
  (define w2 (open-window (column (button "Two")) #:title "Second" #:width 200 #:height 100 #:theme light-theme))
  (settle)
  (define answers '())
  (define ((note k) v) (set! answers (cons (cons k v) answers)))
  (ask-choice w "First?" '("A" "B") (note 'first))
  (ask-choice w2 "Second?" '("A" "B") (note 'second))
  (define people
    (list (answer-dialog-with! (lambda (dlg) (sleep 1) (PostMessageW dlg TDM_CLICK_BUTTON 100 0)))
          (answer-dialog-with! #:over (hwnd-of (native-window-handle w2)) (lambda (dlg) (PostMessageW dlg TDM_CLICK_BUTTON 101 0)))))
  (for ([_ 500] #:break (= 2 (length answers))) (run-host-step! #:timeout 0.02))
  (check-equal? answers '((first . 0) (second . 1)))
  (for-each thread-wait people)
  (window-close! w2)
  (settle))
(check-case "two dialogs, over two windows, are answered in either order" (check-two-alerts))
(check-case "so are two more, once the process has shown some" (check-two-alerts))
(check-case "and two while a third is up"
  (define w3 (open-window (column (button "Three")) #:title "Third" #:width 200 #:height 100 #:theme light-theme))
  (settle)
  (define answer 'none)
  (ask-choice w3 "Third?" '("A" "B") (lambda (v) (set! answer v)))
  (define third (hwnd-of (native-window-handle w3)))
  (define up (for/or ([_ 250]) (run-host-step! #:timeout 0.02) (popup-of third)))
  (check-not-false up)
  (settle 20)   ; it has set itself up
  (check-two-alerts)
  (when up (PostMessageW up TDM_CLICK_BUTTON 100 0))
  (for ([_ 250] #:break (not (eq? answer 'none))) (run-host-step! #:timeout 0.02))
  (check-equal? answer 0)
  (window-close! w3)
  (settle))

(check-case "an alert is a task dialog with the buttons' own labels; the answer is the button's index"
  (define person (answer-dialog-with! (lambda (dlg) (PostMessageW dlg TDM_CLICK_BUTTON 101 0))))
  (define answer (wait-for-answer
                  (lambda (done) (ask-choice w "Save changes?" '("Save" "Don't Save" "Cancel") done
                                             #:detail "Your changes will be lost." #:default 0))))
  (check-true (task-dialog?) "comctl32 6's task dialog, not the MessageBoxW fallback")
  (check-equal? answer 1 "the second button")
  (thread-wait person))

(check-case "a question without a title of its own has the application's name (#585)"
  (define-values (id name) (values (program-id) (program-name)))
  (set-program! "com.example.checks" "Rally Checks")
  (define titles '())
  (define person (answer-dialog-with! (lambda (dlg) (set! titles (cons (title-of dlg) titles)) (PostMessageW dlg WM_COMMAND IDCANCEL 0))))
  (wait-for-answer (lambda (done) (ask-choice w "Really?" '("OK") done)))
  (thread-wait person)
  (define person2 (answer-dialog-with! (lambda (dlg) (set! titles (cons (title-of dlg) titles)) (PostMessageW dlg WM_COMMAND IDCANCEL 0))))
  (wait-for-answer (lambda (done) (ask-choice w "Really?" '("OK") done #:title "Notes")))
  (thread-wait person2)
  (set-program! id name)
  (check-equal? titles '("Notes" "Rally Checks")))

(check-case "Escape (IDCANCEL) dismisses an alert: #f"
  (define person (answer-dialog-with! (lambda (dlg) (PostMessageW dlg WM_COMMAND IDCANCEL 0))))
  (check-false (wait-for-answer (lambda (done) (ask-choice w "Really?" '("OK") done))))
  (thread-wait person))

(check-case "an alert goes when what it asked about has, with its window or before that is there (#669)"
  (define over (hwnd-of (native-window-handle w)))
  (for ([wait? '(#t #f)])
    (define got 'none)
    (define over? (signal #f))
    (ask-choice w "Let it in?" '("Yes" "No") (lambda (i) (set! got i)) #:until over?)
    (when wait? (check-not-false (for/or ([_ 250]) (run-host-step! #:timeout 0.02) (popup-of over))))
    (check-eq? got 'none)
    (signal-set! over? #t)
    (check-false got)
    (for ([_ (if wait? 250 25)] #:break (and wait? (not (popup-of over)))) (run-host-step! #:timeout 0.02))
    (check-false (popup-of over))
    (for ([_ 250] #:break (not (zero? (IsWindowEnabled over)))) (run-host-step! #:timeout 0.02))
    (check-not-equal? 0 (IsWindowEnabled over) "the window takes input again"))
  (define person (answer-dialog-with! (lambda (dlg) (PostMessageW dlg TDM_CLICK_BUTTON 100 0))))
  (check-equal? (wait-for-answer (lambda (done) (ask-choice w "Next?" '("Yes" "No") done))) 0)
  (thread-wait person))

;; Windows says nothing when a clipboard is let go of, so it is tried again and again, and the interface thread does something else (#986)
(check-case "a clipboard that another program holds stops no turn, and is set and read once it is free"
  (define script "Add-Type -Namespace W -Name U -MemberDefinition '[DllImport(\"user32.dll\")] public static extern bool OpenClipboard(System.IntPtr w); [DllImport(\"user32.dll\")] public static extern bool CloseClipboard();'; [W.U]::OpenClipboard([IntPtr]::Zero); Start-Sleep -Milliseconds 300; [void][W.U]::CloseClipboard()")
  (define-values (holder out in err) (subprocess #f #f 'stdout (find-executable-path "powershell.exe") "-NoProfile" "-Command" script))
  (check-equal? (read-line out 'any) "True" "it is held")
  (define got 'none)
  (define t0 (current-inexact-milliseconds))
  (set-clipboard-text! "after the other program")
  (request-clipboard-text (lambda (s) (set! got s)))
  (define asked (- (current-inexact-milliseconds) t0))
  (check-true (< asked 100) (format "asking took ~a ms" asked))
  (check-eq? got 'none)
  (define longest
    (for/fold ([longest 0]) ([_ 500] #:break (not (eq? got 'none)))
      (define t (current-inexact-milliseconds))
      (run-host-step! #:timeout 0)
      (sleep 0.002)
      (max longest (- (current-inexact-milliseconds) t))))
  (check-equal? got "after the other program")
  (check-true (< longest 100) (format "the longest turn took ~a ms" longest))
  (subprocess-wait holder)
  (close-input-port out) (close-output-port in))

(check-case "an open dialog cancelled answers #f; a save dialog answers the folder and name given"
  (define person (answer-dialog-with! (lambda (dlg) (PostMessageW dlg WM_COMMAND IDCANCEL 0))))
  (check-false (wait-for-answer (lambda (done) (choose-file w 'open done #:title "Pick a note"
                                                            #:filters '(("Markdown" ("*.md")) ("All files" ("*.*")))))))
  (define dir (make-temporary-directory))
  (define person2 (answer-dialog-with! (lambda (dlg) (PostMessageW dlg WM_COMMAND IDOK 0))))
  (define saved (wait-for-answer (lambda (done) (choose-file w 'save done #:directory dir #:name "rally-check.md"
                                                             #:filters '(("Markdown" ("*.md")))))))
  ;; the dialog may spell the folder long where the temporary one is short (RUNNER~1): the same folder
  (check-equal? (and saved (length saved)) 1)
  (when (and saved (= 1 (length saved)))
    (define-values (folder file _) (split-path (car saved)))
    (check-equal? (path->string file) "rally-check.md")
    (check-equal? (file-or-directory-identity folder) (file-or-directory-identity dir)))
  (delete-directory/files dir)
  (for-each thread-wait (list person person2)))

(check-case "a save dialog adds the ending that the filter has when the name has none, however long it is (#620)"
  (define dir (make-temporary-directory))
  (define person (answer-dialog-with! (lambda (dlg) (PostMessageW dlg WM_COMMAND IDOK 0))))
  (define saved (wait-for-answer (lambda (done) (choose-file w 'save done #:directory dir #:name "report" #:filters '(("Markdown" ("*.markdown")))))))
  (thread-wait person)
  (check-equal? (and saved (let-values ([(_folder file _d?) (split-path (car saved))]) (path->string file))) "report.markdown")
  (delete-directory/files dir))

(check-case "a save dialog leaves the name as it was typed when the program decides on endings (#646)"
  (define dir (make-temporary-directory))
  (define person (answer-dialog-with! (lambda (dlg) (PostMessageW dlg WM_COMMAND IDOK 0))))
  (define saved (wait-for-answer (lambda (done) (choose-file w 'save done #:directory dir #:name "Makefile" #:filters '(("Text" ("*.txt")))
                                                             #:add-ending? (lambda (typed) (not (equal? typed "Makefile")))))))
  (thread-wait person)
  (check-equal? (and saved (let-values ([(_folder file _d?) (split-path (car saved))]) (path->string file))) "Makefile")
  (delete-directory/files dir))

(define (wide s) (let* ([b (bytes-append (string->bytes/utf-16 s) (bytes 0 0))] [p (malloc (bytes-length b) 'raw)]) (memcpy p b (bytes-length b)) p))
(define PDF-PRINTER "Microsoft Print to PDF")
(define winspool (ffi-lib "winspool.drv"))
;; The settings of a printer, as bytes, on its side if so asked
(define (settings-of name landscape?)
  (define handle (malloc 8 'raw))
  (check-false (zero? ((get-ffi-obj "OpenPrinterW" winspool (_fun _pointer _pointer _pointer -> _int)) (wide name) handle #f)))
  (define properties (get-ffi-obj "DocumentPropertiesW" winspool (_fun _pointer _pointer _pointer _pointer _pointer _uint32 -> _int32)))
  (define h (ptr-ref handle _pointer))
  (define bs (make-bytes (properties #f h (wide name) #f #f 0)))
  (define p (malloc (bytes-length bs) 'raw))
  (properties #f h (wide name) p #f 2)
  (ptr-set! p _int16 'abs 76 (if landscape? 2 1))
  (ptr-set! p _uint32 'abs 72 (bitwise-ior 1 (ptr-ref p _uint32 'abs 72)))
  (memcpy bs p (bytes-length bs))
  ((get-ffi-obj "ClosePrinter" winspool (_fun _pointer -> _int)) h)
  bs)
(define progress '())         ; what it told of how far it was, the last first
(define last-said 'none)      ; what the last one that was printed came to, also when it raised
;; Prints pages into a file, a PDF. -> whether that went well, and how many turns the loop had meanwhile
(define (print-into file pages #:landscape? [landscape? #f] #:pictures? [pictures? #f] #:made? [made? #t])
  (define mode (settings-of PDF-PRINTER landscape?))
  (define dc ((get-ffi-obj "CreateDCW" (ffi-lib "gdi32") (_fun _pointer _pointer _pointer _bytes -> _pointer)) (wide "WINSPOOL") (wide PDF-PRINTER) #f mode))
  (define said 'none)
  (define steps 0)
  (set! progress '())
  ((from "print.rkt" 'print-to!) ((from "print.rkt" 'printer) dc PDF-PRINTER (path->string file) mode "Rally checks") (pages (lambda () steps))
                                 (from "backend.rkt" 'win32-show-dialog!) (lambda (printed?) (set! said printed?) (set! last-said printed?)) #:pictures? pictures?
                                 #:on-progress (lambda (d) (set! progress (cons d progress))))
  (check-eq? said 'none "it is not over when print-to! is")
  (for ([_ 3000] #:break (not (eq? said 'none))) (set! steps (add1 steps)) (run-host-step! #:timeout 0.02))
  (when made? (check-true (for/or ([_ 100]) (or (and (file-exists? file) (positive? (file-size file))) (begin (sleep 0.1) #f)))))
  (values said steps))
(define pdf-printer? (member PDF-PRINTER (string-split (with-output-to-string (lambda () (system* (find-executable-path "powershell.exe") "-NoProfile" "-Command" "Get-Printer | ForEach-Object { $_.Name }"))) #rx"\r?\n")))
(unless pdf-printer? (missing! "printing: this Windows has no printer that makes a PDF"))

(when pdf-printer?
  (for ([pictures? '(#f #t)])
    (check-case (string-append "pages go to the printer while the window goes on, and the document ends with the last (#559), as " (if pictures? "pictures" "a document"))
      (define file (build-path test-temp-dir (if pictures? "pictures.pdf" "printed.pdf")))
      (define drawn '())
      (define-values (said steps)
        (print-into file #:pictures? pictures?
                    (lambda (steps)
                      (for/list ([n 3])
                        (print-page (if (= n 1) 842 595) (if (= n 1) 595 842) (lambda (g) (set! drawn (cons (steps) drawn)) (fill-rect! g "navy" 100 100 200 (* 100 (add1 n)))))))))
      (check-true said)
      (check-equal? (reverse progress) '(1/3 2/3 1))
      (check-equal? (length (remove-duplicates drawn)) 3 "each page in a turn of its own")
      (check-regexp-match #rx#"^%PDF" (file->bytes file))))
  (check-case "a page that raises as it is drawn gives the document up, and the next one prints (#557)"
    (define (print-with draw made?)
      (define-values (said _steps)
        (print-into (build-path test-temp-dir (if made? "after.pdf" "given-up.pdf")) #:made? made?
                    (lambda (_) (list (print-page 595 842 (lambda (g) (fill-rect! g "navy" 100 100 200 100))) (print-page 595 842 draw)))))
      said)
    (check-exn #rx"no such figure" (lambda () (print-with (lambda (_g) (error "no such figure")) #f)) "the program hears what its drawing raised")
    (check-false last-said)
    (check-true (print-with void #t)))
  (check-case "printed text is text (#557), with its paper's side as the settings say"
    (define file (build-path test-temp-dir "text.pdf"))
    (define words '("Findable office, ä, €" "Second line in Georgia" "bold and italic"))
    (define-values (said _steps)
      (print-into file #:landscape? #t
                  (lambda (_)
                    (list (print-page 842 595 (lambda (g)
                                                (for ([w words] [n 3] [family '("Segoe UI" "Georgia" "Cambria")])
                                                  (draw-text-layout! g (lay-out-text (list (styled-run w (font #:family family #:size 24 #:weight (if (= n 2) 'bold 'normal) #:slant (if (= n 2) 'italic 'normal)) "black"))) 72 (+ 72 (* 50 n))))))))))
    (check-true said)
    (define reader (or (find-executable-path "pdftotext.exe") (let ([p (string->path "C:\\Program Files\\Git\\mingw64\\bin\\pdftotext.exe")]) (and (file-exists? p) p))))
    ;; to look at, with the logs of a run on GitHub
    (define logs (let ([w (getenv "GITHUB_WORKSPACE")]) (and w (build-path w "logs"))))
    (when (and logs (directory-exists? logs)) (copy-file file (build-path logs "printed-text.pdf") #t))
    (cond
      [(not reader) (missing! "printing: nothing here reads a PDF's text")]
      [else
       (define read (with-output-to-string (lambda () (system* reader "-enc" "UTF-8" "-layout" (path->string file) "-"))))
       (for ([w words]) (check-true (string-contains? read w) (format "~s is not in ~s" w read)))])))

(check-case "the title bar is dark with a dark theme, and light again with a light one (#575)"
  (define w2 (open-window (column (button "Dark")) #:title "Dark" #:width 200 #:height 100 #:theme dark-theme))
  (settle)
  (define (dark?) (title-bar-dark? (hwnd-of (native-window-handle w2))))
  (check-true (dark?))
  (root-set-theme! (native-window-root w2) light-theme)
  (settle)
  (check-false (dark?))
  (window-close! w2))

(check-case "choosing a folder shows a dialog for folders: it answers the one it opened in; cancelled, #f (rally #250)"
  (define dir (make-temporary-directory))
  (define person (answer-dialog-with! (lambda (dlg) (PostMessageW dlg WM_COMMAND IDOK 0))))
  (define chosen (wait-for-answer (lambda (done) (choose-file w 'folder done #:title "Pick a folder" #:directory dir))))
  (thread-wait person)
  (check-equal? (and chosen (length chosen)) 1)
  (when (and chosen (= 1 (length chosen)))
    (check-equal? (file-or-directory-identity (car chosen)) (file-or-directory-identity dir)))
  (delete-directory/files dir)
  (define person2 (answer-dialog-with! (lambda (dlg) (PostMessageW dlg WM_COMMAND IDCANCEL 0))))
  (check-false (wait-for-answer (lambda (done) (choose-file w 'folder done))))
  (thread-wait person2))

;; ---- files that another program only promises (#577) ------------------------------------------------------

;; A data object as Outlook's is: a list of names, and the content of each as a stream, a storage or memory.
(define (promising names contents)
  (define-values (com-class com-type com-make guid) (values (from "com-object.rkt" 'com-class) (from "com-object.rkt" 'com-type) (from "com-object.rkt" 'com-make) (from "com.rkt" 'guid)))
  (define ole32 (ffi-lib "ole32")) (define kernel32 (ffi-lib "kernel32")) (define shell32 (ffi-lib "shell32"))
  (define (format-named s) ((get-ffi-obj "RegisterClipboardFormatW" user32 (_fun _pointer -> _uint32)) (let ([b (bytes-append (string->bytes/utf-16 s) (bytes 0 0))]) (define p (malloc (bytes-length b) 'raw)) (memcpy p b (bytes-length b)) p)))
  (define-values (list-format contents-format) (values (format-named "FileGroupDescriptorW") (format-named "FileContents")))
  (define (global-of bs)
    (define h ((get-ffi-obj "GlobalAlloc" kernel32 (_fun _uint32 _size -> _pointer)) 0 (bytes-length bs)))      ; fixed: its handle is its address
    (memcpy h bs (bytes-length bs)) h)
  (define (stream-of bs) ((get-ffi-obj "SHCreateMemStream" (ffi-lib "shlwapi") (_fun _bytes _uint32 -> _pointer)) bs (bytes-length bs)))
  (define (storage)
    (define out (malloc 8 'raw))
    ((get-ffi-obj "StgCreateDocfile" ole32 (_fun _pointer _uint32 _uint32 _pointer -> _int32)) #f #x4001012 0 out)
    (begin0 (ptr-ref out _pointer) (free out)))
  (define group
    (apply bytes-append (integer->integer-bytes (length names) 4 #f #f)
           (for/list ([n names])
             (define d (make-bytes 592 0))
             (bytes-copy! d 72 (string->bytes/utf-16 n))
             d)))
  (define E_NOTIMPL (- #x80004001 #x100000000)) (define DV_E_FORMATETC (- #x80040064 #x100000000))
  (define (get _self wanted medium)
    (define format (ptr-ref wanted _uint16))
    (define (give! kind v) (memset medium 0 24) (ptr-set! medium _uint32 kind) (ptr-set! medium _pointer 1 v) 0)
    (cond [(= format list-format) (give! 1 (global-of group))]
          [(= format contents-format)
           (define c (list-ref contents (ptr-ref wanted _int32 5)))
           (case (car c) [(memory) (give! 1 (global-of (cadr c)))] [(stream) (give! 4 (stream-of (cadr c)))] [(storage) (give! 8 (storage))])]
          [else DV_E_FORMATETC]))
  (define (formats _self _direction out)
    (define fs (malloc 64 'raw)) (memset fs 0 64)
    (for ([f (list list-format contents-format)] [media '(1 13)] [i 2])
      (define at (ptr-add fs (* 32 i)))
      (ptr-set! at _uint16 f) (ptr-set! at _uint32 4 1) (ptr-set! at _int32 5 -1) (ptr-set! at _uint32 6 media))
    (begin0 ((get-ffi-obj "SHCreateStdEnumFmtEtc" shell32 (_fun _uint32 _pointer _pointer -> _int32)) 2 fs out) (free fs)))
  (define (no . _) E_NOTIMPL)
  (com-make (com-class (guid "0000010E-0000-0000-C000-000000000046")
                       get (com-type _pointer _pointer) no (com-type _pointer _pointer)
                       (lambda (_self wanted) (if (memv (ptr-ref wanted _uint16) (list list-format contents-format)) 0 DV_E_FORMATETC)) (com-type _pointer)
                       no (com-type _pointer _pointer) no (com-type _pointer _pointer _int32)
                       formats (com-type _uint32 _pointer)
                       no (com-type _pointer _uint32 _pointer _pointer) no (com-type _uint32) no (com-type _pointer))
            'promises))

(check-case "files that a drag only promises are written when they are dropped, and none outside the folder (#577)"
  (define folder (make-temporary-directory))
  (define forms #f)
  (define got 'none)
  (define box
    (text "attachments" #:height 60
          #:drop (drop-target #:over (lambda (e) (set! forms (drag-data-forms (drop-event-data e))) (and (memq 'files forms) 'copy))
                              #:on-drop (lambda (e action)
                                          (request-drag-data (drop-event-data e) '(files) #:folder folder (lambda (form files) (set! got (cons form files))))))))
  (define w2 (open-window (column #:align 'stretch box) #:title "Rally promised" #:x 40 #:y 40 #:width 200 #:height 60 #:theme light-theme #:menu-bar? #f))
  (settle)
  (define hwnd (hwnd-of (native-window-handle w2)))
  (define target ((get-ffi-obj "GetPropA" user32 (_fun _pointer _bytes -> _pointer)) hwnd #"OleDropTargetInterface\0"))
  (check-true (cpointer? target) "the window takes drags")
  (define big (make-bytes 200000 7))
  (define object (promising '("note ü.txt" "photos\\one.jpg" "..\\evil.txt" "mail.msg")
                            `((memory #"hello") (stream ,big) (memory #"evil") (storage))))
  (define com-call (from "com-object.rkt" 'com-call))
  (define place (call-with-values (lambda () (on-screen-at hwnd 60 30)) (lambda (x y) (bitwise-ior x (arithmetic-shift y 32)))))
  (define effect (malloc 4 'raw))
  (define ((tell index . types) . arguments) (ptr-set! effect _uint32 1) (list (apply (apply com-call index types) target (append arguments (list effect))) (ptr-ref effect _uint32)))
  ;; as OLE tells it: from a message that the host dispatches, so that the program has its turns meanwhile and can answer
  (define told #f)
  (define timer 77)
  (define (tell-all _hwnd _message _id _time)
    ((get-ffi-obj "KillTimer" user32 (_fun _pointer _uintptr -> _int)) hwnd timer)
    (set! told (list ((tell 3 _pointer _uint32 _int64 _pointer) object 1 place)
                     ((tell 4 _uint32 _int64 _pointer) 1 place)
                     ((tell 6 _pointer _uint32 _int64 _pointer) object 0 place))))
  (define kept #f)
  ((get-ffi-obj "SetTimer" user32 (_fun _pointer _uintptr _uint32 (_fun #:keep (lambda (callback) (set! kept callback)) #:atomic? #t _pointer _uint32 _uintptr _uint32 -> _void) -> _uintptr)) hwnd timer 10 tell-all)
  (for ([_ 500] #:break told) (run-host-step! #:timeout 0.02))
  (void/reference-sink kept)
  (check-equal? (and told (cdr told)) '((0 1) (0 1)) "a copy, while it is over the window and when it is dropped")
  (check-equal? forms '(files))
  (for ([_ 500] #:break (pair? got)) (run-host-step! #:timeout 0.02))
  (check-equal? (and (pair? got) (car got)) 'files)
  (check-equal? (sort (for/list ([f (cdr got)]) (let-values ([(_d n _?) (split-path f)]) (path->string n))) string<?) '("mail.msg" "note ü.txt" "photos"))
  (check-equal? (file->bytes (build-path folder "note ü.txt")) #"hello")
  (check-equal? (file->bytes (build-path folder "photos" "one.jpg")) big)
  (check-equal? (subbytes (file->bytes (build-path folder "mail.msg")) 0 4) (bytes #xD0 #xCF #x11 #xE0) "a message is a compound file")
  (check-false (file-exists? (build-path folder 'up "evil.txt")))
  (free effect)
  ((from "com-object.rkt" 'com-give-back!) object)
  (window-close! w2)
  (settle)
  (delete-directory/files folder))

;; ---- staying awake ----------------------------------------------------------------------------------------

(check-case "the display, or the computer alone, is kept awake for a reason that powercfg lists, until it may sleep (#494)"
  ;; it answers an administrator only
  (define (requests) (with-output-to-string (lambda () (parameterize ([current-error-port (current-output-port)]) (system* (find-executable-path "powercfg.exe") "/requests")))))
  (define (held? section reason) (regexp-match? (pregexp (string-append "(?s:" section ":(?:(?!\r?\n\r?\n).)*" reason ")")) (requests)))
  (define show (keep-awake! #:reason "Rally checks slides"))
  (define export (keep-awake! #:reason "Rally checks export" #:display? #f))
  (check-true (awake? show)) (check-true (awake? export))
  (cond
    [(not (regexp-match? #rx"DISPLAY:" (requests))) (missing! "staying awake: powercfg lists no requests for this person")]
    [else
     (check-true (held? "DISPLAY" "Rally checks slides") (requests))
     (check-false (held? "DISPLAY" "Rally checks export"))
     (check-true (held? "SYSTEM" "Rally checks export"))])
  (let-sleep! show)
  (check-false (regexp-match? #rx"Rally checks slides" (requests)))
  (let-sleep! export)
  (check-false (regexp-match? #rx"Rally checks export" (requests))))

;; ---- accessibility: UI Automation, asked from another process ----------------------------------------

(define ak-lib (build-path here 'up 'up "native" "rally-accesskit" "target" "release" "rally_accesskit.dll"))
(define ps-script #<<PS
Add-Type -AssemblyName UIAutomationClient, UIAutomationTypes
$h = [IntPtr]::new([Int64]$args[0])
$e = [System.Windows.Automation.AutomationElement]::FromHandle($h)
"window|" + $e.Current.Name
$all = $e.FindAll([System.Windows.Automation.TreeScope]::Descendants, [System.Windows.Automation.Condition]::TrueCondition)
foreach ($x in $all) { "node|" + $x.Current.ControlType.ProgrammaticName + "|" + $x.Current.Name }
$ok = $all | Where-Object { $_.Current.Name -eq 'OK' } | Select-Object -First 1
if ($ok) { $ok.GetCurrentPattern([System.Windows.Automation.InvokePattern]::Pattern).Invoke(); "invoked" }
PS
  )

;; counts how often its accessibility node is made
(define times-read 0)
(define-element counted
  #:intrinsic (lambda (el) (size 60 20))
  #:role 'button
  #:semantics (lambda (el) (set! times-read (add1 times-read)) (semantics #:role 'button #:name "Counted")))
(check-case "a window makes its accessibility tree when a client first asks (#403)"
  (unless (file-exists? ak-lib) (missing! "a window's accessibility tree: the AccessKit library is not built"))
  (when (file-exists? ak-lib)
    (set! times-read 0)
    (define asked (open-window (column (counted)) #:title "Rally asked" #:width 200 #:height 100 #:theme light-theme))
    (settle)
    (check-equal? times-read 0 "nobody asked")
    (SendMessageW (hwnd-of (native-window-handle asked)) WM_GETOBJECT 0 -25)
    (settle)
    (check-true (> times-read 0) "the tree was made")
    (window-close! asked)
    (settle)))

(check-case "UI Automation reads the tree AccessKit serves and presses the button (when librally_accesskit is built)"
  (cond
    [(not (file-exists? ak-lib)) (missing! "UI Automation: the AccessKit library is not built")]
    [else
     (check-not-equal? (SendMessageW hwnd WM_GETOBJECT 0 -25) 0 "AccessKit answers WM_GETOBJECT for the UIA root")
     (settle)   ; the tree is made after the first question
     (define script (make-temporary-file "rally-uia-~a.ps1"))
     (call-with-output-file script #:exists 'truncate (lambda (o) (write-string ps-script o)))
     (define before clicks)
     (define-values (sp out in err)
       (subprocess #f #f #f (find-executable-path "powershell.exe") "-NoProfile" "-ExecutionPolicy" "Bypass"
                   "-File" (path->string script) (number->string (cast hwnd _pointer _intptr))))
     (close-output-port in)
     ;; the other process asks; this one must keep its loop turning to answer
     (define output (open-output-string))
     (define reader (thread (lambda () (copy-port out output))))
     (let loop ([n 0])
       (when (and (< n 1500) (eq? (subprocess-status sp) 'running))
         (run-host-step! #:timeout 0.01)
         (loop (add1 n))))
     (thread-wait reader)
     (define errs (port->string err))
     (close-input-port out) (close-input-port err)
     (settle 20)
     (define lines (string-split (get-output-string output) #rx"\r?\n"))
     (eprintf "win32 host: UI Automation saw:\n~a\n~a" (string-join lines "\n") errs)
     (check-true (and (member "window|Rally on Win32" lines) #t) "the window node is named by the title")
     (check-true (and (findf (lambda (l) (regexp-match? #rx"^node\\|ControlType\\.Button\\|OK$" l)) lines) #t) "the OK button")
     (check-true (and (findf (lambda (l) (regexp-match? #rx"^node\\|ControlType\\.Edit\\|" l)) lines) #t) "the text field")
     (check-equal? clicks (add1 before) "Invoke pressed the button, through the window's loop")
     (delete-file script)]))

;; ---- resize, close, handles ----------------------------------------------------------------------------

(check-case "a resize lays out at the new size"
  (define-values (w0 h0) (values (root-width r) (root-height r)))
  (define wr (make-bytes 16 0))
  (GetWindowRect hwnd wr)
  (define (at i) (integer-bytes->integer wr #t #f (* 4 i) (* 4 (add1 i))))
  (SetWindowPos hwnd #f 0 0 (+ (- (at 2) (at 0)) (px 80)) (+ (- (at 3) (at 1)) (px 40)) (bitwise-ior 2 4 16))
  (settle)
  ;; the client area grew by what the frame did (the menu bar, set above, takes its own height)
  (check-= (root-width r) (+ w0 80) 1)
  (check-= (root-height r) (+ h0 40) 1))

(defu GetWindowLongPtrW (_wfun _pointer _int -> _intptr))
(check-case "Windows is told what a window is allowed, whose it is, and what waits for it (#252)"
  (define (hwnd-of* w) (hwnd-of (native-window-handle w)))
  (define owner (open-window (column (button "Owner")) #:title "Rally owner" #:width 400 #:height 300 #:x 200 #:y 120 #:theme light-theme
                             #:min-width 250 #:min-height 150 #:icon (image-picture (make-image 32 32))))
  (define find (open-window (column (button "Find")) #:title "Rally owned" #:width 200 #:height 100 #:theme light-theme
                            #:owner owner #:resizable? #f))
  (settle)
  (check-true (ptr-equal? (GetWindow (hwnd-of* find) 4) (hwnd-of* owner)) "GW_OWNER")
  (check-equal? (bitwise-and #x70000 (GetWindowLongPtrW (hwnd-of* find) -16)) 0 "no sizing border, minimize or maximize box")
  (check-equal? (bitwise-and #x40000 (GetWindowLongPtrW (hwnd-of* find) -20)) 0 "not in the task bar")
  (check-false (zero? (SendMessageW (hwnd-of* owner) #x7F 1 0)) "WM_GETICON")
  (define-values (o f) (values (window-placement owner) (window-placement find)))
  (check-= (placement-x o) 200 1) (check-= (placement-y o) 120 1)
  (check-= (- (placement-x f) (placement-x o)) 100 1.5)
  ;; the sizing border's least size, as Windows asks for it
  (SetWindowPos (hwnd-of* owner) #f 0 0 10 10 (bitwise-ior 2 4 16))
  (settle)
  (check-= (placement-width (window-placement owner)) 250 1)
  (check-= (placement-height (window-placement owner)) 150 1)
  ;; a modal window: its owner is disabled, and a press there brings the modal one forward
  (define ask (open-window (column (button "Ask")) #:title "Rally modal" #:width 200 #:height 100 #:theme light-theme #:owner owner #:modal? #t))
  (settle)
  (check-equal? (IsWindowEnabled (hwnd-of* owner)) 0)
  (check-false (zero? (IsWindowEnabled (hwnd-of* find))) "the owner alone waits")
  (SendMessageW (hwnd-of* owner) #x20 0 (lparam -2 WM_LBUTTONDOWN))
  (settle)
  (window-close! ask)
  (check-false (zero? (IsWindowEnabled (hwnd-of* owner))))
  (window-close! owner)
  (check-true (window-closed? find)))

(check-case "many windows opened, drawn, given menu bars and closed leave no GDI, USER or kernel handle behind"
  (define bar (menu-bar (bar-menu "File" (menu-command "Close" void #:shortcut '(control #\w))) (bar-menu "Help" (menu-command "About" void))))
  (define (cycle!)
    (define w2 (open-window (column #:padding 8 (button "One") (text-field #:value "two")) #:title "cycle" #:width 300 #:height 200
                            #:theme light-theme))
    (set-menu-bar! bar)
    (collect-garbage 'minor)     ; what Windows still holds and was not kept in place is overwritten (#113)
    (settle 3)
    (window-close! w2)
    (settle 1))
  ;; the first cycles warm caches (fonts, the task dialog's activation context, Racket's own threads)
  (for ([_ 3]) (cycle!))
  (collect-garbage)
  (define before (handle-counts))
  (for ([_ 200]) (cycle!))
  (collect-garbage)
  (settle)
  (define after (handle-counts))
  (eprintf "win32 host: handles before ~s after 200 windows ~s\n" before after)
  (check-true (<= (hash-ref after 'gdi) (hash-ref before 'gdi)) "GDI objects (DIB sections, memory DCs)")
  (check-true (<= (hash-ref after 'user) (hash-ref before 'user)) "USER objects (windows, menus)")
  ;; kernel handles: Racket's own (threads, timers) may vary a little; a leak would be 200 or more
  (check-true (<= (hash-ref after 'kernel) (+ (hash-ref before 'kernel) 8)) "kernel handles"))

(defu SystemParametersInfoW (_wfun _uint32 _uint32 _pointer _uint32 -> _int))
(define SPI_GETHIGHCONTRAST #x0042) (define SPI_SETHIGHCONTRAST #x0043) (define SPI_GETCLIENTAREAANIMATION #x1042) (define SPI_SETCLIENTAREAANIMATION #x1043)
(define SPIF_TELL 3) (define WM_SETTINGCHANGE #x001A)     ; the person's settings are written, and only then are programs told
(check-case "turning animations off and a contrast theme on are heard while the program runs (#306)"
  ;; Rally says what Windows says after each change. Windows goes on with a theme after the call that asks for it, so each
  ;; change is waited for, and this comes after the checks that a theme on its way would disturb. One that Windows refuses is
  ;; told of here
  (define (changes? now on?) (for/or ([_ 100]) (settle) (eq? on? (now))))
  (define (heard? what now)
    (for/or ([_ 100]) (settle) (equal? (what (system-appearance)) (now))))
  (define (try! name set-it! what now)
    (define was (now))
    (dynamic-wind
     void
     (lambda ()
       (define seen
         (for/list ([on? (in-list '(#t #f #t #f))])
           (define ok (set-it! on?))
           (changes? now on?)
           (define heard (heard? what now))
           (check-true heard (if heard "heard" (let ([rally (what (system-appearance))])
                                            (SendMessageW hwnd WM_SETTINGCHANGE 0 0) (settle)
                                            (format "~a, asked for ~a: Rally had ~a and Windows ~a; told by hand, Rally has ~a"
                                                    name on? rally (now) (what (system-appearance))))))
           (cons ok (now))))
       (unless (equal? (map cdr seen) '(#t #f #t #f)) (eprintf "win32 host: ~a did not change as asked: ~s\n" name seen)))
     (lambda () (set-it! was) (changes? now was))))
  (define flag (malloc 'raw 4))
  (try! "reduced motion"
        (lambda (on?) (SystemParametersInfoW SPI_SETCLIENTAREAANIMATION 0 (cast (if on? 0 1) _intptr _pointer) SPIF_TELL))
        system-look-reduced-motion?
        (lambda () (SystemParametersInfoW SPI_GETCLIENTAREAANIMATION 0 flag 0) (zero? (ptr-ref flag _int))))
  (free flag)
  ;; HIGHCONTRASTW: its size, its flags, of which 1 is that it is on, and the theme's name
  (define contrast (malloc 'raw 16))
  (define (read-contrast!)
    (memset contrast 0 16)
    (ptr-set! contrast _uint32 16)
    (SystemParametersInfoW SPI_GETHIGHCONTRAST 16 contrast 0)
    (ptr-ref contrast _uint32 1))
  (try! "a contrast theme"
        (lambda (on?)
          (define flags (read-contrast!))
          (ptr-set! contrast _uint32 1 (if on? (bitwise-ior flags 1) (bitwise-and flags (bitwise-not 1))))
          (SystemParametersInfoW SPI_SETHIGHCONTRAST 16 contrast SPIF_TELL))
        system-look-high-contrast?
        (lambda () (odd? (read-contrast!))))
  (free contrast))

;; The figure is for docs/BENCHMARKS.md; the limit only finds a loop that looks again and again (#986)
(check-case "a window at rest sleeps"
  (settle)
  (define used (current-process-milliseconds))
  (define over (+ (current-inexact-milliseconds) 10000))
  (let loop ([turns 0])
    (define left (- over (current-inexact-milliseconds)))
    (cond [(positive? left) (run-host-step! #:timeout (/ left 1000)) (loop (add1 turns))]
          [else (define spent (- (current-process-milliseconds) used))
                (eprintf "win32 host: at rest ~a ms of processor time and ~a turns in 10 s\n" spent turns)
                (check-true (< turns 50) (format "~a turns" turns))
                (check-true (< spent 500) (format "~a ms" spent))])))
(check-case "the close box closes, after the program hears it"
  (SendMessageW hwnd WM_CLOSE 0 0)
  (settle)
  (check-true (window-closed? w))
  (eprintf "win32 host: ~a frames, median ~a ms\n" (length (native-window-frame-times w))
          (let ([l (sort (native-window-frame-times w) <)]) (if (null? l) 0 (list-ref l (quotient (length l) 2))))))
