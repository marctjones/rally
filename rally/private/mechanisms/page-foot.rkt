#lang racket/base
;; What stands at the foot of a page because of a place in the text on it, as a footnote does (layer 2; docs/DESIGN.md section 11, C2, "The foot of a page";
;; rally #520). A place has a name, the property 'foot on a character, and a text at the foot goes with the name. What such a text is, its number and its rules are the
;; program's. Here is how much of the texts fits in some room; page-layout.rkt says how much room there is.
;;
;;   (foot-text starts bottoms)   a text at the foot, laid out: where in it each of its rows starts, and how far below its top each ends
;;   (foot-plan measure lead)     measure: name page-setup -> its foot-text, or #f for none; lead: whether something goes on from the page before, page-setup ->
;;                                how high what stands above the texts is. Two plans that are eq? give the same answers
;;   (foot-item name text from)   a text that is still to be shown, from its row `from` on
;;   (foot-piece name from to)    the rows from..to of a text, to not among them
;;   (foot-fill items lead room)  -> the pieces of items that fit, one below another under the lead; how high all that is; and the items that are left. A text is divided only when the
;;                                next one would not start on the page, so only the last piece ends before its text does
;;   (foot-need items lead)       how much room it takes that all of items start: all of each, and the first row of the last
;;   (foot-item-place item)       (cons name position), where in its text an item goes on: with that a page says what it leaves to the next, which may be of another width
;;   (foot-item-at plan setup place)   the item for such a place, or #f when there is no text for the name any more
;;   (footing plan carry noted pieces high left)   the foot of a page. carry: the places it took over from the page before; left: those it leaves to the next; noted: what
;;                                it was worked out from, (cons name foot-text or #f), and for the leads (cons 'lead (cons number number))
(require racket/list)
(provide (struct-out foot-text) (struct-out foot-plan) (struct-out foot-item) (struct-out foot-piece) (struct-out footing)
         foot-fill foot-need foot-item-place foot-item-at foot-noted foot-noted-same?)

(struct foot-text (starts bottoms) #:transparent)
(struct foot-plan (measure lead))
(struct foot-item (name text from) #:transparent)
(struct foot-piece (name from to) #:transparent)
(struct footing (plan carry noted pieces high left))

(define (row-count t) (vector-length (foot-text-bottoms t)))
(define (top-of t row) (if (= row 0) 0 (vector-ref (foot-text-bottoms t) (sub1 row))))
;; how high the rows from..to are
(define (rows-high t from to) (- (top-of t to) (top-of t from)))

(define (foot-fill items lead room)
  (define eps 1/1000)   ; heights are sums
  (let loop ([items items] [y lead] [out '()])
    (cond
      [(null? items) (values (reverse out) (if (null? out) 0 y) '())]
      [else
       (define item (car items))
       (define t (foot-item-text item)) (define from (foot-item-from item))
       (define to (for/last ([row (in-range from (add1 (row-count t)))] #:break (> (+ y (rows-high t from row)) (+ room eps))) row))
       (cond
         [(or (not to) (= to from)) (values (reverse out) (if (null? out) 0 y) items)]
         [else
          (define all (cons (foot-piece (foot-item-name item) from to) out))
          (define end (+ y (rows-high t from to)))
          (if (= to (row-count t)) (loop (cdr items) end all) (values (reverse all) end (cons (struct-copy foot-item item [from to]) (cdr items))))])])))
(define (foot-need items lead)
  (if (null? items) 0
      (for/fold ([y lead]) ([item (in-list items)] [n (in-range (length items) 0 -1)])
        (define t (foot-item-text item)) (define from (foot-item-from item))
        (+ y (rows-high t from (if (= n 1) (min (row-count t) (add1 from)) (row-count t)))))))

(define (foot-item-place item) (cons (foot-item-name item) (vector-ref (foot-text-starts (foot-item-text item)) (foot-item-from item))))
(define (foot-item-at plan setup place)
  (define t ((foot-plan-measure plan) (car place) setup))
  (and t (foot-item (car place) t (or (for/last ([start (in-vector (foot-text-starts t))] [i (in-naturals)] #:when (<= start (cdr place))) i) 0))))

(define (foot-noted plan setup names)
  (cons (cons 'lead (leads plan setup)) (for/list ([name (in-list (remove-duplicates names))]) (cons name ((foot-plan-measure plan) name setup)))))
(define (leads plan setup) (cons ((foot-plan-lead plan) #f setup) ((foot-plan-lead plan) #t setup)))
;; Whether a page that was worked out from noted would be the same by this plan
(define (foot-noted-same? plan setup noted)
  (and (equal? (cdar noted) (leads plan setup))
       (for/and ([name+text (in-list (cdr noted))]) (equal? ((foot-plan-measure plan) (car name+text) setup) (cdr name+text)))))
