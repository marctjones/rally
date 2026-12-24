#lang racket/base
;; Frame time on the GTK 4 host (rally #53).
;;
;;   RALLY_HOST=gtk racket rally-tools/host-frame-bench.rkt [--scale-check]
;;
;; The window: a toolbar of buttons, a column of checkboxes and text fields, and a 100,000-row list
;; filling the rest, 900 x 640 points. Three scenarios, each 300 frames, each frame one input and
;; then the frame that shows it:
;;   hover    the pointer sweeps across the buttons (small damage)
;;   scroll   the wheel scrolls the list one notch (the list repaints)
;;   theme    light and dark alternate (everything is restyled and repaints)
;; A frame is timed from the input to the frame handed to the window system: the
;; driver's frame (style, layout, paint, copy into the window's surface) plus GTK's draw function
;; (painting that surface into GTK's target) as measured inside it.
;; Prints median, 95th percentile and max per scenario, in milliseconds.
(require racket/list racket/math racket/class racket/format racket/runtime-path
         "../rally/private/windows/window.rkt" "../rally/private/runtime/root.rkt" "../rally/private/tree/element.rkt" "../rally/private/base/geom.rkt" "../rally/private/mechanisms/layout.rkt"
         "../rally/private/controls/simple.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/list-view.rkt" "../rally/private/mechanisms/item-source.rkt"
         "../rally/private/theme/default.rkt")

(define buttons (for/list ([i 8]) (button (format "Action ~a" i))))
(define rows (for/vector ([i 100000]) (format "Row ~a: the quick brown fox jumps over the lazy dog" i)))
(define the-list (list-view #:source (list-source rows) #:grow 1))
(define tree
  (column #:padding 12 #:gap 8
          (apply row #:gap 6 buttons)
          (row #:gap 12
               (column #:gap 6 (checkbox "Wrap lines") (checkbox "Show line numbers") (checkbox "Spell check"))
               (column #:gap 6 (text-field "Inter") (text-field "12") (text-field "UTF-8")))
          the-list))

(current-host-loop 'stepped)
(define w (open-window tree #:title "Rally frame bench" #:width 900 #:height 640 #:theme light-theme))
(define r (window-root w))

(unless (eq? (current-host) 'gtk) (error 'host-frame-bench "run it with RALLY_HOST=gtk"))
(define-runtime-module-path-index gtk-backend "../rally/private/host/gtk/backend.rkt")
(define-runtime-module-path-index driver "../rally/private/host/native/driver.rkt")
;; each host's own measuring hooks, loaded only for that host
(define draw-times (dynamic-require gtk-backend 'gtk-window-draw-times))
(define handle ((dynamic-require driver 'native-window-handle) w))
(define frame-times (dynamic-require driver 'native-window-frame-times))

(define (settle! [ms 300])
  (define t0 (current-inexact-milliseconds))
  (let loop () (when (< (current-inexact-milliseconds) (+ t0 ms))
                 (run-host-step! #:timeout 0.01) (loop))))

;; One timed frame: the input, then the frame and its hand-over.
(define (timed-frame! input!)
  (define d0 (draw-times handle))   ; a new list after each draw
  (define f0 (car-or-0 (frame-times w)))
  (define t0 (current-inexact-milliseconds))
  (input!)
  (window-run-frame! w)
  (define t (- (current-inexact-milliseconds) t0))
  ;; let GTK's frame clock run its draw, then add what the draw function took
  ;; (when the frame painted anything: a frame with no damage presents nothing)
  (define presented? (not (eqv? f0 (car-or-0 (frame-times w)))))
  (let loop ([n 0]) (when (and presented? (< n 50) (eq? d0 (draw-times handle))) (run-host-step! #:timeout 0.02) (loop (add1 n))))
  (+ t (if (and presented? (not (eq? (draw-times handle) d0))) (car (draw-times handle)) 0)))

(define (car-or-0 l) (if (pair? l) (car l) 0))
(define (stats name ts)
  (define s (sort ts <))
  (define (pct p) (list-ref s (min (sub1 (length s)) (exact-floor (* p (length s))))))
  (printf "~a ~a: median ~a ms, p95 ~a ms, max ~a ms (~a frames)\n" (current-host) name
          (~r (pct 0.5) #:precision 2) (~r (pct 0.95) #:precision 2) (~r (last s) #:precision 2) (length s)))

(settle! 1000)
(printf "~a: scale ~a, ~a x ~a points\n" (current-host) (root-scale r) (root-width r) (root-height r))

(define (centre el) (define a (element-absolute-bounds el)) (values (+ (rect-x a) (/ (rect-w a) 2)) (+ (rect-y a) (/ (rect-h a) 2))))
(stats "hover"
       (for/list ([i 300])
         (define-values (x y) (centre (list-ref buttons (modulo i 8))))
         (timed-frame! (lambda () (root-pointer! r 'pointer-move x y)))))
(define-values (lx ly) (centre the-list))
(stats "scroll"
       (for/list ([i 300])
         (timed-frame! (lambda () (root-pointer! r 'wheel lx ly #:dy (if (< (modulo i 100) 50) 3 -3))))))
(stats "theme"
       (for/list ([i 300])
         (timed-frame! (lambda () (root-set-theme! r (if (even? i) dark-theme light-theme))))))

;; GTK: how the frame splits between the driver (style, layout, paint, copy) and GTK's draw
(let ()
  (define (med l) (if (null? l) 0 (list-ref (sort l <) (quotient (length l) 2))))
  (printf "gtk split (last 240 frames): driver frame median ~a ms, GTK draw median ~a ms\n"
          (~r (med (frame-times w)) #:precision 2) (~r (med (draw-times handle)) #:precision 2)))
(window-close! w)
