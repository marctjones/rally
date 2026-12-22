#lang racket/base
;; The choice (layer 4): a function over button, popup and list-view. Its face shows the chosen item
;; and a chevron; a click, Space or Return opens the choices in a popup below it, where Up, Down,
;; Return or a click chooses and Escape or a click outside closes it unchanged. Up and Down on the
;; closed chooser step through the choices, as macOS's pop-up button does.
;;
;;   (choice '("System" "Light" "Dark") #:selection 0 #:on-change (lambda (i) ...))
;;
;; #:selection is an index or a signal of one. Bound, the chooser shows the signal and
;; reports a choice through on-change; given a plain index, it keeps its own. It also accepts every
;; keyword of a button (#:name, #:enabled?, #:grow ...). The element style 'choice styles the
;; face and 'popup-list the list.
(require racket/contract/base racket/list "../private/element.rkt" "../signal.rkt" "../input.rkt"
         "../item-source.rkt" "../elements/text.rkt" "../elements/image.rkt"
         "../elements/button.rkt" "../elements/popup.rkt" "../elements/list-view.rkt" "base.rkt")
(provide choice
         (contract-out [choice? (-> any/c boolean?)]
                       [choice-open? (-> choice? boolean?)]
                       [choice-selection (-> choice? (or/c #f exact-nonnegative-integer?))]))

(define choice
  (control-procedure 'choice button-type
    (properties [selection 0 #:contract (or/c #f exact-nonnegative-integer?)]
                [on-change #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? any)))])
    (lambda (opts pass choices)
      (define given (hash-ref opts '#:selection 0))
      (define current (if (signal? given) given (signal given)))       ; what the face shows
      (define on-change (hash-ref opts '#:on-change #f))
      (define open? (signal #f))
      (define n (length choices))
      (define (text-of i) (if (and i (< -1 i n)) (list-ref choices i) ""))
      (define highlight (signal (signal-ref current)))                 ; the open list's own
      (define list-el
        (list-view #:source (list-source (range n) #:label text-of) #:role 'list-box #:style 'popup-list
               #:selected highlight #:on-select (lambda (i) (signal-set! highlight i))
               #:on-activate (lambda (i) (signal-set! open? #f) (report! i))))
      ;; a choice is reported once, and only when it differs from what is shown
      (define (report! i)
        (define before (signal-ref current))
        (unless (signal? given) (signal-set! current i))
        (when (and on-change (not (eqv? i before))) (on-change i)))
      ;; the list keeps its own highlight while open; each opening starts it at the chosen item
      (define (open!) (signal-set! highlight (signal-ref current)) (signal-set! open? #t))
      (define (step! d)
        (when (positive? n)
          (report! (max 0 (min (sub1 n) (+ (or (signal-ref current) 0) d))))))
      (define el
        (pass button #:style 'choice #:role 'combo-box #:center? #f
              #:action open!
              #:value (signal-map text-of current) #:expanded? open?
              #:actions (hasheq 'expand (lambda (_) (open!)) 'collapse (lambda (_) (signal-set! open? #f))
                                'set-value (lambda (s) (define i (index-of choices s)) (when i (report! i))))
              #:keys (hash 'up (lambda () (step! -1)) 'down (lambda () (step! 1)))
              (text (signal-map text-of current) #:look-from 'parent #:grow 1)
              (image 'chevron-down #:size 12 #:look-from 'parent)
              (popup #:open? open? #:on-dismiss (lambda () (signal-set! open? #f)) #:match-width? #t list-el)))
      (hash-set! (element-data el) 'choice (vector open? current choices))
      (unless (signal? given) (own-signal! el 'selection current))
      el)))

(define (choice? v) (and (button? v) (eq? (property v 'style) 'choice)))
(define (choice-open? el) (signal-ref (vector-ref (hash-ref (element-data el) 'choice) 0)))
(define (choice-selection el) (signal-ref (vector-ref (hash-ref (element-data el) 'choice) 1)))
