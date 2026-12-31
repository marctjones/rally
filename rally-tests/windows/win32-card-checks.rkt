#lang racket/base
;; Drawing with Direct3D 12 on the Win32 host (docs/DESIGN.md, "Drawing"), with the driver of Windows' own that draws on the processor, for GitHub's machines have
;; no graphics card. Run by rally-tests/rally-win32-card-test.rkt in a process of its own with RALLY_HOST=win32 and RALLY_GPU=any. It shows that
;; what is drawn is right, and nothing about speed.
(require "../temp.rkt" rackunit racket/logging ffi/unsafe ffi/vector
         "../../rally/private/host/native/driver.rkt" "../../rally/private/runtime/root.rkt" "../../rally/private/drawing/drawing-backend.rkt" "../../rally/private/drawing/current-backend.rkt"
         "../../rally/private/drawing/card.rkt" (submod "../../rally/private/drawing/picture.rkt" stored) (only-in "../../rally/private/drawing/skia/library.rkt" rs-card-close)
         "../../rally/private/host/win32/surface.rkt" (only-in "../../rally/private/host/win32/backend.rkt" win32-backend win32-window-hwnd win32-window-presented-argb)
         "../../rally/private/base/geom.rkt" "../../rally/private/mechanisms/layout.rkt" "../../rally/private/theme/default.rkt" "../../rally/private/controls/simple.rkt"
         "../../rally/private/elements/list-view.rkt" "../../rally/private/mechanisms/item-source.rkt")

(define user32 (ffi-lib "user32"))
(define gdi32 (ffi-lib "gdi32"))
(define GetDC (get-ffi-obj "GetDC" user32 (_fun _pointer -> _pointer)))
(define ReleaseDC (get-ffi-obj "ReleaseDC" user32 (_fun _pointer _pointer -> _int)))
(define ClientToScreen (get-ffi-obj "ClientToScreen" user32 (_fun _pointer (p : _s32vector) -> _int -> p)))
(define BitBlt (get-ffi-obj "BitBlt" gdi32 (_fun _pointer _int _int _int _int _pointer _int _int _uint32 -> _int)))
(define SRCCOPY #x00CC0020)

(define (run ms)
  (define t0 (current-inexact-milliseconds))
  (let loop () (when (< (current-inexact-milliseconds) (+ t0 ms)) (native-host-step! win32-backend #:timeout 0.01) (loop))))
(define backend (current-drawing-backend))
(define (pixels f) (picture-stored ((drawing-backend-read-frame backend) f)))

(define log '())
(define (heard thunk)
  (set! log '())
  (with-intercepted-logging (lambda (v) (set! log (cons (vector-ref v 1) log))) thunk #:logger (current-logger) 'info 'rally))
(define (said? rx) (ormap (lambda (s) (regexp-match? rx s)) log))

(define rows (list-view #:source (list-source (for/list ([i 3000]) (format "Row ~a: the tenant shall keep the premises" i))) #:name "Rows" #:grow 1))
(define started (current-inexact-milliseconds))
(define w (heard (lambda ()
                   (define w (open-native-window win32-backend (column #:padding 8 #:gap 8 (button "Agree") rows) #:title "Rally card checks" #:width 500 #:height 400 #:theme light-theme))
                   (native-window-render! w)
                   w)))
(for-each (lambda (s) (eprintf "log: ~a\n" s)) (reverse log))
(eprintf "the window and its first frame: ~a ms\n" (round (- (current-inexact-milliseconds) started)))
(define r (native-window-root w))
(define h (native-window-handle w))
;; the window opens without being activated here (RALLY_NO_ACTIVATE), so another may lie over it
(define SetWindowPos (get-ffi-obj "SetWindowPos" user32 (_fun _pointer _intptr _int _int _int _int _uint32 -> _int)))
(void (SetWindowPos (win32-window-hwnd h) -1 0 0 0 0 #x13))   ; HWND_TOPMOST; NOSIZE, NOMOVE, NOACTIVATE
(define (shown) (native-window-frame w))
(run 500)

(define (screen-of wide high)
  (define at (ClientToScreen (win32-window-hwnd h) (s32vector 0 0)))
  (define s (make-surface wide high))
  (define dc (GetDC #f))
  (check-not-equal? 0 (BitBlt (surface-dc s) 0 0 wide high dc (s32vector-ref at 0) (s32vector-ref at 1) SRCCOPY))
  (ReleaseDC #f dc)
  (define b (make-bytes (* 4 wide high)))
  (memcpy b (car (surface-pixels s)) (bytes-length b))
  (free-surface! s)
  b)
;; how many of the pixels differ from the frame's: the window is wherever Windows put it, whole on the screen
(define (check-screen what)
  (run 400)
  (define f (shown)) (define-values (wide high) (values (frame-wide f) (frame-high f)))
  (define-values (mine screen) (values (pixels f) (screen-of wide high)))
  (define wrong (for/sum ([i (in-range 0 (bytes-length mine) 4)])
                  (if (for/and ([k 3]) (= (bytes-ref mine (+ i k)) (bytes-ref screen (+ i k)))) 0 1)))
  ;; Windows 11 rounds the window's lower corners
  (define (at b x y) (let ([i (* 4 (+ x (* y wide)))]) (bytes->list (subbytes b i (+ i 3)))))
  (check-true (< wrong 200) (format "~a: ~a of ~a pixels differ; at three places the frame has ~a and the screen ~a" what wrong (* wide high)
                                    (for/list ([p '(3 50 200)]) (at mine p p)) (for/list ([p '(3 50 200)]) (at screen p p)))))

(test-case "a window's frame is on the card, and has the pixels that the processor would draw, but for shades at edges"
  (check-true (said? #rx"draws on the graphics card"))
  (check-eq? (frame-kind (shown)) 'd3d)
  (define f (shown))
  (define same ((drawing-backend-make-frame backend) (frame-wide f) (frame-high f) (frame-scale f) #f '()))
  (root-paint! r same (list (rect 0 0 (root-width r) (root-height r))))
  (define-values (a b) (values (pixels f) (pixels same)))
  (check-equal? (bytes-length a) (bytes-length b))
  (define far (for/sum ([x (in-bytes a)] [y (in-bytes b)]) (if (> (abs (- x y)) 40) 1 0)))
  (check-true (< far (quotient (bytes-length a) 1000)) (format "~a of ~a" far (bytes-length a))))

(test-case "the screen shows the frame, as parts of it change and after another size"
  (check-screen "opened")
  (for ([i 9]) (root-pointer! r 'wheel 200 200 #:phase 'changed #:dx 0 #:dy (if (even? i) 5 -2)) (native-window-render! w) (run 20))
  (check-screen "scrolled")
  (root-pointer! r 'pointer-move 40 20) (native-window-render! w)
  (check-screen "one button changed")
  (for ([i 5]) (native-window-resize! w (+ 400 (* i 40)) (+ 300 (* i 35))) (run 30))
  (check-screen "resized"))

(test-case "windows go on in memory once the card is lost, and show it"
  (heard (lambda ()
           (rs-card-close)      ; as a driver would take it away
           (root-pointer! r 'wheel 200 200 #:phase 'changed #:dx 0 #:dy 3)
           (native-window-render! w)
           (run 200)))
  (check-eq? (frame-kind (shown)) 'pixels)
  (check-false (offered-card))
  (check-true (said? #rx"goes on drawing on the processor"))
  (check-true (pair? (win32-window-presented-argb h 10 10)))
  (check-screen "after the card"))
(native-window-close! w)
(run 100)
