#lang racket/base
;; What an unchanged rebuild of 10,000 rows costs (rally #146).
;;
;;   racket rally-tools/skip-bench.rkt [ROWS]
;;
;; A column of rows, each a row of two texts, made from inputs (element.rkt). Timed, in milliseconds,
;; the median of 9 runs each:
;;   inputs       running the view again: making the new inputs
;;   skip         giving them to the column when they equal the last: the skip check of every row
;;   one row      the same when one row's text differs
;;   keyed list   a keyed view whose signal is set to an equal list
;;   described    a description-view (rally #127) given an equal description of the rows, and of one changed
;; and once, making the elements, for scale. No frame is laid out or painted: a skip needs none.
(require racket/list racket/format
         "../rally/private/tree/element-author.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/tree/signal.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/signal-view.rkt"
         "../rally/private/description/describe.rkt" "../rally/private/description/description-view.rkt")

(define n (let ([v (current-command-line-arguments)]) (if (zero? (vector-length v)) 10000 (string->number (vector-ref v 0)))))

(define (items [changed #f])
  (for/list ([i (in-range n)]) (cons i (if (eqv? i changed) "changed" (format "Row ~a" i)))))
(define (row-inputs it)
  (inputs stack-type #:orientation 'horizontal #:key (car it) (inputs text-type (cdr it)) (inputs text-type "detail")))
(define (view its) (apply inputs stack-type (map row-inputs its)))

(define (ms thunk) (define t (current-inexact-milliseconds)) (thunk) (- (current-inexact-milliseconds) t))
(define (median-ms prepare run)
  (define times (for/list ([_ (in-range 9)]) (define v (prepare)) (collect-garbage 'minor) (ms (lambda () (run v)))))
  (list-ref (sort times <) 4))
(define (report what t) (printf "~a ~a ms\n" (~a what #:width 12) (~r t #:precision '(= 2) #:min-width 9)))

(printf "~a rows\n" n)
(define el #f)
(define first-view (view (items)))
(report "make" (ms (lambda () (set! el (inputs->element first-view)))))
(report "inputs" (median-ms items view))
(report "skip" (median-ms (lambda () (view (items))) (lambda (i) (update-element! el i))))
(define turn 0)
(report "one row" (median-ms (lambda () (set! turn (add1 turn)) (view (items turn))) (lambda (i) (update-element! el i))))
(define list-signal (signal (items) #:equal? eq?))
(define small (keyed-view list-signal row-inputs #:key car))
(void (make-root small))      ; a view follows its signal while it is in a root
(report "keyed list" (median-ms items (lambda (its) (signal-set! list-signal its))))

(define (describe its)
  (apply column/data (for/list ([it (in-list its)]) (row/data #:key (car it) (text/data (cdr it)) (text/data "detail")))))
(define described (signal (describe (items)) #:equal? eq?))
(define shown (description-view described))
(void (make-root shown))
(void (signal-view-child shown))
(define (redraw d) (signal-set! described d) (signal-view-child shown))
(report "described" (median-ms (lambda () (describe (items))) redraw))
(report "  one row" (median-ms (lambda () (set! turn (add1 turn)) (describe (items turn))) redraw))
