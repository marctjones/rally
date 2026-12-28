#lang racket/base
;; Tabs that go to the stops of their paragraph (layer 2; rally #477), for text-flow.rkt. The layout sets a tab to the next of stops that
;; are all as far apart; one that is to go elsewhere is given to it as a box as wide as that takes.
;;
;;   (set-tabs runs places stops #:width #:direction #:first #:others #:apart)
;;       runs: styled runs, with a box of no width where each tab is. places: where those are in the runs' text. stops: each
;;       (list place align leader), places counted from where rows without an indent start. first, others: where the first row starts from
;;       there, and the others. apart: how far apart the stops are that follow the last of these.
;;       -> the runs, with the boxes' widths; whether spaces in them may be widened to justify a row; the leader of each tab, or #f
;;
;; Choices, as word processors have them:
;; - Where the first row hangs out, the place where the others start is a stop for it: "1.", a tab and the text.
;; - After the last of the stops they go on as without any.
;; - Text that has no room before its stop goes on where it is, and a stop outside the row is at the row's end.
;; - What stands at a stop is all of the text up to the next tab. Its decimal sign is the last period or comma, but for a comma before three digits, which groups them.
;; - A row's spaces before a tab, and any that end at a stop, are not widened: such text is not justified.
(require "../base/contract.rkt" racket/list racket/string "../drawing/text-layout.rkt")
(define place/c exact-nonnegative-integer?)
(define stop/c (list/c (>/c 0) (or/c 'start 'center 'end 'decimal) (or/c #f 'dots 'line)))
(provide
 (contract-out
  [set-tabs (-> (non-empty-listof styled-run?) (listof place/c) (listof stop/c) #:width (or/c #f (>=/c 0)) #:direction (or/c 'ltr 'rtl)
                #:first (>=/c 0) #:others (>=/c 0) #:apart (>=/c 0)
                (values (listof styled-run?) boolean? (listof (or/c #f 'dots 'line))))]
  [decimal-sign (-> string? (or/c #f place/c))])
 tabs-set)

(define near 0.5)      ; a stop no further on than this is where the tab is already
(define hair 0.02)     ; what a row is held short of its end by, so that rounding wraps nothing

(define (set-tabs runs places stops #:width width #:direction direction #:first first-at #:others others-at #:apart apart)
  (tabs-set runs places stops width direction first-at others-at apart))
;; The same without keywords or a contract: text-flow.rkt loads this module when a paragraph first has stops, and those would load
;; Racket's expander with it (rally #367).
(define (tabs-set runs places all-stops width direction first-at others-at apart)
  (define stops (sort all-stops < #:key car))
  (define indent (- first-at others-at))
  (define end (and width (+ (min first-at others-at) width)))
  (define text (string-append* (map styled-run-text runs)))
  (define size (string-length text))
  (for/fold ([runs runs] [stretched? #t] [leaders '()] #:result (values runs stretched? (reverse leaders)))
            ([place (in-list places)] [next (in-list (append (cdr places) (list size)))])
    ;; what comes after the tab doesn't move it, for a row takes as much as fits from its start
    (define so-far (lay-out-text (runs-between runs 0 (add1 place)) #:width width #:direction direction #:indent indent))
    (define lines (text-layout-lines so-far))
    (define row (last lines))
    (define pen (+ (if (null? (cdr lines)) first-at others-at)
                   (for/sum ([c (in-vector (layout-line-clusters row))] #:when (< (cluster-from c) place)) (cluster-w c))))
    (define stop (next-stop stops pen (and (null? (cdr lines)) (< first-at others-at) others-at) apart))
    (define at (if end (min (car stop) end) (car stop)))
    (define align (cadr stop))
    (define before (if (eq? align 'start) 0 (width-before runs align (add1 place) next)))
    (define w (max 1 (- at pen before hair)))
    (values (widened runs place w)
            (and stretched? (eq? align 'start) (not (string-contains? (substring text (layout-line-from row) place) " ")))
            (cons (caddr stop) leaders))))

(define (next-stop stops pen hanging apart)
  (define (after? place) (> place (+ pen near)))
  (define own (findf (lambda (s) (after? (car s))) stops))
  (cond
    [(and hanging (after? hanging) (not (and own (<= (car own) hanging)))) (list hanging 'start #f)]
    [own own]
    [else (list (if (> apart 0) (* apart (add1 (floor (/ (+ pen near) apart)))) (add1 pen)) 'start #f)]))

;; How much of the text from..to stands before its stop.
(define (width-before runs align from to)
  (define (wide a b) (if (< a b) (text-layout-width (lay-out-text (runs-between runs a b))) 0))
  (case align
    [(end) (wide from to)]
    [(center) (/ (wide from to) 2)]
    [else (define s (string-append* (map styled-run-text (runs-between runs from to))))
          (wide from (+ from (or (decimal-sign s) (string-length s))))]))
(define (decimal-sign s)
  (for/first ([i (in-range (sub1 (string-length s)) -1 -1)]
              #:when (memv (string-ref s i) '(#\. #\,))
              #:unless (and (char=? (string-ref s i) #\,) (regexp-match? #px"^,[0-9]{3}(?![0-9])" (substring s i)))
              ;; one that ends a sentence, or stands alone, is none
              #:when (regexp-match? #px"^.[0-9]" (substring s i)))
    i))

(define (runs-between runs from to)
  (for/fold ([out '()] [at 0] #:result (reverse out)) ([r (in-list runs)])
    (define n (string-length (styled-run-text r)))
    (define-values (a b) (values (max from at) (min to (+ at n))))
    (values (cond [(>= a b) out]
                  [(= (- b a) n) (cons r out)]
                  [else (cons (styled-run (substring (styled-run-text r) (- a at) (- b at)) (styled-run-font r) (styled-run-ink r)
                                          #:underline? (styled-run-underline? r))
                              out)])
            (+ at n))))
(define (widened runs place w)
  (for/fold ([out '()] [at 0] #:result (reverse out)) ([r (in-list runs)])
    (values (cons (if (and (= at place) (box-run? r))
                      (make-box-run (styled-run-font r) (styled-run-ink r) w (box-run-ascent r) (box-run-descent r))
                      r)
                  out)
            (+ at (string-length (styled-run-text r))))))
