#lang racket/base
;; A list with columns: sorting by a heading (rally #219), by the pointer and by the keyboard (rally #292).
(require racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/layout.rkt" (only-in "../../mechanisms/accessibility.rkt" vnode)
         "state.rkt" "kind.rkt" "scroll.rkt" "selection.rkt")
(provide (struct-out heading-key) heading-at sort-by! heading-nodes heading-on titled-columns set-heading! heading-key!)

;; The application sorts (items-sort under the source); the list tells a click on a heading and shows a mark.
;;   #:sorted  #f or (cons column direction): what the rows are sorted by now, 'ascending or 'descending
;;   #:on-sort (column direction -> any): a click on a heading. The sorted column's asks for the other
;;       direction, another's for 'ascending.
(struct heading-key (column) #:transparent)     ; a heading's node key: no row of an application's has it
(define (heading-at el x y)
  (and (property el 'on-sort) (< -1 y (header-h el))
       (let* ([w (rect-w (element-bounds el))] [sx (if (eq? (property el 'direction) 'rtl) (- w x) x)])
         (for/first ([span (in-list (column-spans el w))] [c (in-list (columns el))] [i (in-naturals)]
                     #:when (and (<= (car span) sx) (< sx (+ (car span) (cdr span))) (positive? (string-length (car c)))))
           i))))
(define (sort-by! el column)
  (define now (property el 'sorted))
  (run-callback! el 'on-sort column (if (and now (eqv? (car now) column) (eq? (cdr now) 'ascending)) 'descending 'ascending)))
(define (heading-nodes el)
  (cond
    [(positive? (header-h el))
     (define w (rect-w (element-bounds el)))
     (define now (property el 'sorted))
     (define rtl? (eq? (property el 'direction) 'rtl))
     (for/list ([span (in-list (column-spans el w))] [c (in-list (columns el))] [i (in-naturals)]
                #:when (positive? (string-length (car c))))
       (vnode (heading-key i) 'column-header (car c)
              #:bounds (rect (if rtl? (- w (car span) (cdr span)) (car span)) 0 (cdr span) (header-h el))
              #:states (cond [(not (and now (eqv? (car now) i))) '()]
                             [(eq? (cdr now) 'ascending) '(sorted-ascending)]
                             [else '(sorted-descending)])
              #:actions (if (property el 'on-sort) (hasheq 'press (lambda (arg) (sort-by! el i))) (hasheq))))]
    [else '()]))

;; The keyboard's way to a heading (rally #292): Up from the first row goes to the headings, where Left and Right
;; move, Space or Return presses, and Down or Escape goes back. The selection stays as it is meanwhile.
(define (heading-on el)
  (define i (list-state-heading (state el)))
  (and i (property el 'on-sort) (positive? (header-h el)) (member i (titled-columns el)) i))
(define (titled-columns el)
  (for/list ([c (in-list (or (columns el) '()))] [i (in-naturals)] #:when (positive? (string-length (car c)))) i))
(define (set-heading! el i)
  (unless (eqv? i (list-state-heading (state el)))
    (if i (set-list-state-heading! (state el) i) (set-list-state-heading! (state el) #f))
    (invalidate! el '(paint accessibility))))
;; A key while the keyboard is on a heading: #t when it was the headings'. k has Left and Right as the list reads.
(define (heading-key! el k mods)
  (define on (heading-on el))
  (define titled (titled-columns el))
  (define (step d)
    (define at (+ (index-of titled on) d))
    (when (< -1 at (length titled)) (set-heading! el (list-ref titled at))))
  (cond
    [(not (null? mods)) (set-heading! el #f) #f]
    [(eq? k 'left) (step -1) #t]
    [(eq? k 'right) (step 1) #t]
    [(memv k '(#\space space enter)) (sort-by! el on) #t]
    [(memq k '(down escape))
     (set-heading! el #f)
     (let ([sel (selected-index el)]) (when sel (scroll-to-index! el sel)))     ; back to a row that shows
     #t]
    [(eq? k 'up) #t]
    [else (set-heading! el #f) #f]))
