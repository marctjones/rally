#lang racket/base
;; Frame time on the host RALLY_HOST names (rally #52): the same tree, the same inputs, on the
;; racket/gui host and on the native Cocoa host, so the two can be compared on one machine.
;;
;;   RALLY_HOST=gui   racket tools/host-bench.rkt [frames]
;;   RALLY_HOST=cocoa racket tools/host-bench.rkt [frames]
;;
;; The window is 1200x800 points: a form of 24 rows (a label, a text field, a checkbox each) beside a
;; list of 10,000 rows. Each scenario runs its frames after 20 warm-up frames:
;;   typing   a character typed into a text field per frame: a small damage rectangle
;;   hover    the pointer moving between two checkboxes: two small rectangles
;;   scroll   the list scrolled three rows per frame: the list's area
;;   full     the theme switched per frame: the whole window repainted
;; frame: one synchronous frame, from the input to the pixels handed to the window system (style,
;; layout, paint, and the host's present: racket/gui's canvas draw-bitmap and refresh-now, or the
;; Cocoa backend's IOSurface copy). loop: wall time per frame with the window system's own turn
;; (racket/gui's yield, the native host's step) after each, which adds the compositor's commit.
;; Prints a table of median and 95th-percentile milliseconds, and one line of S-expression per
;; scenario for CI to keep.
(require racket/list racket/format racket/class
         "../element.rkt" "../layout.rkt" "../root.rkt" "../geom.rkt" "../item-source.rkt"
         "../controls/simple.rkt" "../elements/text-field.rkt" "../elements/list-view.rkt"
         "../theme/default.rkt" "../host/window.rkt")

(define frames (let ([a (current-command-line-arguments)]) (if (> (vector-length a) 0) (string->number (vector-ref a 0)) 200)))

(define fields (for/list ([i 24]) (text-field #:value (format "value ~a" i) #:width 260)))
(define boxes (for/list ([i 24]) (checkbox (format "Option ~a" i))))
(define rows (for/list ([i 24] [f fields] [b boxes]) (row #:gap 8 (text (format "Setting ~a" i) #:width 100) f b)))
(define the-list (list-view #:source (list-source (for/list ([i 10000]) (format "Row ~a: some text in a list" i)))
                            #:grow 1))
(define tree (row #:padding 10 #:gap 12 #:align 'stretch (apply column #:gap 4 #:align 'start rows) the-list))

(define w (open-window tree #:title (format "Rally host bench (~a)" (current-host)) #:width 1200 #:height 800
                       #:theme light-theme))
(define r (window-root w))
(define (turn) (if (eq? (current-host) 'gui)
                   ((dynamic-require 'racket/gui/base 'yield))
                   (run-host-step! #:timeout 0)))
(for ([_ 10]) (turn) (window-run-frame! w))

(define (center el) (let ([b (element-absolute-bounds el)]) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2)))))

(define scenarios
  (list
   (cons 'typing (let ([f (car fields)])
                   (root-focus! r f)
                   (lambda (i) (root-key! r 'key-down (integer->char (+ 97 (modulo i 26)))))))
   (cons 'hover (let-values ([(x1 y1) (center (list-ref boxes 3))] [(x2 y2) (center (list-ref boxes 4))])
                  (lambda (i) (if (even? i) (root-pointer! r 'pointer-move x1 y1) (root-pointer! r 'pointer-move x2 y2)))))
   (cons 'scroll (let-values ([(x y) (center the-list)])
                   (lambda (i) (root-pointer! r 'wheel x y #:dy (if (< (modulo i 400) 200) 3 -3)))))
   (cons 'full (lambda (i) (root-theme-changed! r)))))

(define (ms thunk) (define t0 (current-inexact-milliseconds)) (thunk) (- (current-inexact-milliseconds) t0))
(define (stats l)
  (define s (sort l <))
  (values (list-ref s (quotient (length s) 2)) (list-ref s (min (sub1 (length s)) (exact-floor (* 0.95 (length s)))))))
(define (exact-floor v) (inexact->exact (floor v)))

(printf "host ~a, window 1200x800, ~a frames per scenario\n" (current-host) frames)
(printf "~a ~a ~a ~a ~a\n" (~a "scenario" #:width 10) (~a "frame p50" #:width 10 #:align 'right)
        (~a "frame p95" #:width 10 #:align 'right) (~a "loop p50" #:width 10 #:align 'right) (~a "loop p95" #:width 10 #:align 'right))
(for ([s (in-list scenarios)])
  (define input (cdr s))
  (for ([i 20]) (input i) (window-run-frame! w) (turn))
  (define frame-times (for/list ([i frames]) (input i) (ms (lambda () (window-run-frame! w)))))
  (define loop-times (for/list ([i frames]) (ms (lambda () (input i) (window-run-frame! w) (turn)))))
  (define-values (f50 f95) (stats frame-times))
  (define-values (l50 l95) (stats loop-times))
  (define (n v) (~r v #:precision '(= 2) #:min-width 10))
  (printf "~a ~a ~a ~a ~a\n" (~a (car s) #:width 10) (n f50) (n f95) (n l50) (n l95))
  (printf ";; ~s\n" `(bench (host ,(current-host)) (scenario ,(car s)) (frame-p50 ,f50) (frame-p95 ,f95)
                            (loop-p50 ,l50) (loop-p95 ,l95))))
(window-close! w)
