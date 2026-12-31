#lang racket/base
;; Drawing with OpenGL on the GTK host (docs/DESIGN.md, "Drawing"), on X11 and with a driver that draws on the processor, which GitHub's machines have too.
;; Run by rally-tests/rally-gtk-host-test.rkt and rally-tools/gtk-host-checks.sh in a process of its own with RALLY_GPU=any. It shows
;; that what is drawn is right, and nothing about speed. The check of what the screen shows needs ImageMagick's import.
(require "../temp.rkt" rackunit racket/system racket/file racket/list racket/logging racket/port racket/runtime-path compiler/find-exe "../missing.rkt"
         "../../rally/private/host/native/driver.rkt" "../../rally/private/host/gtk/backend.rkt" "../../rally/private/runtime/root.rkt" "../../rally/private/tree/element.rkt"
         "../../rally/private/drawing/drawing-backend.rkt" "../../rally/private/drawing/current-backend.rkt" "../../rally/private/drawing/card.rkt"
         "../../rally/private/drawing/picture.rkt" (submod "../../rally/private/drawing/picture.rkt" stored) (only-in "../../rally/private/drawing/skia/library.rkt" rs-card-close)
         "../../rally/private/base/geom.rkt" "../../rally/private/mechanisms/layout.rkt" "../../rally/private/theme/default.rkt" "../../rally/private/controls/simple.rkt"
         "../../rally/private/elements/list-view.rkt" "../../rally/private/mechanisms/item-source.rkt")
(define-runtime-path rally-main "../../rally/main.rkt")

(define (run ms)
  (define t0 (current-inexact-milliseconds))
  (let loop () (when (< (current-inexact-milliseconds) (+ t0 ms)) (native-host-step! gtk-backend #:timeout 0.01) (loop))))
(define backend (current-drawing-backend))
(define (pixels f) (picture-stored ((drawing-backend-read-frame backend) f)))

;; What a program that opens a window in a process with RALLY_GPU at this value logs about it
(define (said gpu)
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"RALLY_GPU" (and gpu (string->bytes/utf-8 gpu)))
  (define out (open-output-string))
  (parameterize ([current-environment-variables env] [current-error-port out] [current-output-port (open-output-nowhere)])
    (system* (find-exe) "-W" "info@rally" "-l" "racket/base" "-e"
             (format "~s" `(let ([from (lambda (name) (dynamic-require (string->path ,(path->string rally-main)) name))])
                             ((from 'open-window) ((from 'text) "Hello") #:width 200 #:height 100)
                             ((from 'call-after) 300 (lambda () (exit 0)))
                             ((from 'wait-for-windows))))))
  (get-output-string out))

(define ok? (gtk-available?))
(cond
  [(not (eq? ok? #t)) (missing! ok?)]
  [else
   (test-case "a driver that draws on the processor is not taken for a graphics card, and without a card nothing is tried"
     (check-regexp-match #rx"draws on the processor: OpenGL has no graphics card here" (said "on"))
     (check-regexp-match #rx"draws on the processor: " (said #f))
     (check-regexp-match #rx"draws on the processor: RALLY_GPU is off" (said "off"))
     (check-regexp-match #rx"draws on the graphics card" (said "any")))

   (define rows (list-view #:source (list-source (for/list ([i 3000]) (format "Row ~a: the tenant shall keep the premises" i))) #:name "Rows" #:grow 1))
   (define w (open-native-window gtk-backend (column #:padding 8 #:gap 8 (button "Agree") rows) #:title "Rally card checks" #:width 500 #:height 400 #:theme light-theme))
   (define r (native-window-root w))
   (run 500)
   (define (shown) (native-window-frame w))

   (test-case "a window's frame is on the card, and has the pixels that the processor would draw, but for shades at edges"
     (check-eq? (frame-kind (shown)) 'gl)
     (define f (shown))
     (define same ((drawing-backend-make-frame backend) (frame-wide f) (frame-high f) (frame-scale f) #f '()))
     (root-paint! r same (list (rect 0 0 (root-width r) (root-height r))))
     (define-values (a b) (values (pixels f) (pixels same)))
     (check-equal? (bytes-length a) (bytes-length b))
     (define far (for/sum ([x (in-bytes a)] [y (in-bytes b)]) (if (> (abs (- x y)) 40) 1 0)))
     (check-true (< far (quotient (bytes-length a) 1000)) (format "~a of ~a" far (bytes-length a))))

   (test-case "the screen shows the frame, as parts of it change and after another size"
     (define import (and (getenv "DISPLAY") (not (getenv "WAYLAND_DISPLAY")) (find-executable-path "import")))
     (cond
       [import
        (define (check-screen what)
          (run 300)
          (define f (shown)) (define-values (wide high) (values (frame-wide f) (frame-high f)))
          (define mine (pixels f))
          (define file (make-temporary-file "rallytmp~a.png"))
          (check-true (system* import "-window" "root" (path->string file)))
          (define shot ((drawing-backend-read-picture backend) (file->bytes file) #f))
          (define screen (picture-stored shot)) (define-values (sw sh) (values (picture-wide shot) (picture-high shot)))
          (define (off ox oy step)   ; of the frame's pixels, every step-th: how many the screen has otherwise when the frame's corner lies there
            (for/sum ([i (in-range 0 (* wide high) step)])
              (define a (* 4 i)) (define b (* 4 (+ (* (+ (quotient i wide) oy) sw) (remainder i wide) ox)))
              (if (for/and ([k 3]) (= (bytes-ref mine (+ a k)) (bytes-ref screen (+ b k)))) 0 1)))
          ;; where it lies: under the title bar, wherever there is no window manager to say
          (define at (argmin car (for*/list ([oy (in-range 0 (min 120 (- sh high -1)))] [ox (in-range 0 (min 60 (- sw wide -1)))]) (list (off ox oy 997) ox oy))))
          (define wrong (off (cadr at) (caddr at) 1))
          (check-true (< wrong 60) (format "~a: ~a pixels differ, at ~a" what wrong (cdr at))))   ; GTK rounds the window's lower corners
        (check-screen "opened")
        (for ([i 9]) (root-pointer! r 'wheel 200 200 #:phase 'changed #:dx 0 #:dy (if (even? i) 5 -2)) (native-window-render! w) (run 20))
        (check-screen "scrolled")
        (root-pointer! r 'pointer-move 40 20) (native-window-render! w)
        (check-screen "one button changed")
        (for ([i 5]) (native-window-resize! w (+ 400 (* i 40)) (+ 300 (* i 35))) (run 30))
        (check-screen "resized")]
       [else (missing! "import, or X11")]))

   (test-case "windows go on in memory once the card is lost"
     (define log '())
     (with-intercepted-logging (lambda (v) (set! log (cons (vector-ref v 1) log)))
       (lambda ()
         (rs-card-close)      ; as a driver would take it away
         (root-pointer! r 'wheel 200 200 #:phase 'changed #:dx 0 #:dy 3)
         (native-window-render! w)
         (run 200))
       #:logger (current-logger) 'warning 'rally)
     (check-eq? (frame-kind (shown)) 'pixels)
     (check-false (offered-card))
     (check-true (pair? (filter (lambda (s) (regexp-match? #rx"goes on drawing on the processor" s)) log)))
     (check-true (for/or ([b (in-bytes (pixels (shown)))]) (< b 100)) "there is text on it"))
   (native-window-close! w)
   (run 100)])
