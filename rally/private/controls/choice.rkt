#lang racket/base
;; The choice (layer 4): a function over button, popup and list-view. Its face shows the chosen item
;; and a chevron; a click, Space or Return opens the choices in a popup below it, where Up, Down,
;; Return or a click chooses and Escape or a click outside closes it unchanged. Up and Down on the
;; closed chooser step through the choices, as macOS's pop-up button does.
;;
;;   (choice customers #:label customer-name #:selected chosen #:on-change (lambda (c) (signal-set! chosen c)))
;;
;; The choices are any values, each shown by its #:label, and what is chosen is one of them, not its place (rally #699). #:selected is a choice or
;; a signal of one, compared by equal?; a value that is no choice, such as #f, shows as nothing chosen. Bound, the chooser shows the signal and
;; reports a choice through on-change; given a plain value, it keeps its own. It also accepts every
;; keyword of a button (#:name, #:enabled?, #:grow ...). The element style 'choice styles the
;; face and 'popup-list the list.
(require "../base/contract.rkt" racket/list "../tree/element.rkt" "../tree/signal.rkt" "../mechanisms/input.rkt"
         "../mechanisms/item-source.rkt" "../elements/text.rkt" "../elements/image.rkt"
         "../elements/button.rkt" "../elements/popup.rkt" "../elements/list-view.rkt" "../paint-kit/base.rkt" "choices.rkt")
(provide choice
         (contract-out [choice? (-> any/c boolean?)]
                       [choice-open? (-> choice? boolean?)]
                       [choice-selected (-> choice? any/c)]))

(define-control choice button-type
  (properties [selected the-first #:contract any/c]
              [label default-label #:contract (takes/c (-> any/c string?))]
              [on-change #f #:contract (or/c #f (takes/c (-> any/c any)))])
  (lambda (opts pass choices)
    (define given (first-if-none (hash-ref opts '#:selected the-first) choices))
    (define chosen (if (signal? given) given (signal given)))
    (define labels (map (hash-ref opts '#:label default-label) choices))
    (define current (signal-map (lambda (v) (index-of choices v)) chosen))       ; what the face shows, by its place
    (define on-change (hash-ref opts '#:on-change #f))
    (define open? (signal #f))
    (define n (length choices))
    (define (text-of i) (if (and i (< -1 i n)) (list-ref labels i) ""))
    (define highlight (signal (signal-peek current)))                 ; the open list's own
    (define list-el
      (list-view #:source (list-source (range n) #:label text-of) #:role 'list-box #:style 'popup-list
             #:selected highlight #:on-select (lambda (i) (signal-set! highlight i))
             #:on-activate (lambda (i) (signal-set! open? #f) (report! i))))
    ;; a choice is reported once, and only when it differs from what is shown
    (define (report! i)
      (define before (signal-ref current))
      (define v (list-ref choices i))
      (unless (signal? given) (signal-set! chosen v))
      (when (and on-change (not (eqv? i before))) (on-change v)))
    ;; the list keeps its own highlight while open; each opening starts it at the chosen item
    (define (open!) (signal-set! highlight (signal-ref current)) (signal-set! open? #t))
    (define (step! d)
      (when (positive? n)
        (define i (signal-ref current))
        ;; with nothing chosen, Down goes to the first and Up to the last
        (report! (cond [i (max 0 (min (sub1 n) (+ i d)))] [(positive? d) 0] [else (sub1 n)]))))
    (define el
      (pass button #:style 'choice #:role 'combo-box #:center? #f
            #:action open!
            #:value (signal-map text-of current) #:expanded? open?
            #:actions (hasheq 'expand (lambda (_) (open!)) 'collapse (lambda (_) (signal-set! open? #f))
                              'set-value (lambda (s) (define i (index-of labels s)) (when i (report! i))))
            #:keys (hash 'up (lambda () (step! -1)) 'down (lambda () (step! 1)))
            (text (signal-map text-of current) #:look-from 'parent #:grow 1)
            (image 'chevron-down #:size 12 #:look-from 'parent)
            (popup #:open? open? #:on-dismiss (lambda () (signal-set! open? #f)) #:match-width? #t list-el)))
    (hash-set! (element-data el) 'choice (cons open? chosen))
    (unless (signal? given) (own-signal! el 'selected chosen))
    el))

(define (choice? v) (control? v 'choice))
(define (choice-open? el) (signal-ref (car (hash-ref (element-data el) 'choice))))
(define (choice-selected el) (signal-ref (cdr (hash-ref (element-data el) 'choice))))
