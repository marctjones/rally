#lang racket/base
;; The chooser (layer 4): a function over pressable, popup and items. Its face shows the chosen item
;; and a chevron; a click, Space or Return opens the choices in a popup below it, where Up, Down,
;; Return or a click chooses and Escape or a click outside closes it unchanged. Up and Down on the
;; closed chooser step through the choices, as macOS's pop-up button does.
;;
;;   (chooser '("System" "Light" "Dark") #:selection 0 #:on-change (lambda (i) ...))
;;
;; #:selection is an index or a signal of one. Bound, the chooser shows the signal and
;; reports a choice through on-change; given a plain index, it keeps its own. It also accepts every
;; keyword of a pressable (#:name, #:enabled?, #:grow ...). The control theme 'chooser styles the
;; face and 'popup-list the list.
(require racket/contract/base racket/list "../element.rkt" "../signal.rkt" "../input.rkt"
         "../item-source.rkt" "../elements/text.rkt" "../elements/graphic.rkt"
         "../elements/pressable.rkt" "../elements/popup.rkt" "../elements/items.rkt" "base.rkt")
(provide chooser chooser? chooser-open? chooser-selection)

(define chooser
  (control-procedure 'chooser pressable-class '(#:selection #:on-change)
    (lambda (opts pass choices)
      (define given (hash-ref opts '#:selection 0))
      (define current (if (signal? given) given (signal given)))       ; what the face shows
      (define on-change (hash-ref opts '#:on-change #f))
      (define open? (signal #f))
      (define n (length choices))
      (define (text-of i) (if (and i (< -1 i n)) (list-ref choices i) ""))
      (define list-el
        (items #:source (list-source (range n) #:label text-of) #:role 'list-box #:control 'popup-list
               #:selected (signal-ref current)
               #:on-activate (lambda (i) (signal-set! open? #f) (report! i))))
      ;; a choice is reported once, and only when it differs from what is shown
      (define (report! i)
        (define before (signal-ref current))
        (unless (signal? given) (signal-set! current i))
        (when (and on-change (not (eqv? i before))) (on-change i)))
      ;; the list keeps its own highlight while open; each opening starts it at the chosen item
      (define (open!) (set-prop! list-el 'selected (signal-ref current)) (signal-set! open? #t))
      (define el
        (pass pressable #:control 'chooser #:role 'combo-box #:center? #f
              #:on-press open!
              #:value (signal-map text-of current) #:expanded? open?
              #:actions (hasheq 'expand (lambda (_) (open!)) 'collapse (lambda (_) (signal-set! open? #f))
                                'set-value (lambda (s) (define i (index-of choices s)) (when i (report! i))))
              #:on-key (lambda (e)
                         (and (eq? (ev-type e) 'key-down) (memq (ev-key e) '(up down)) (positive? n)
                              (let ([i (max 0 (min (sub1 n) (+ (or (signal-ref current) 0) (if (eq? (ev-key e) 'down) 1 -1))))])
                                (report! i)
                                #t)))
              (label (signal-map text-of current) #:look-from 'parent #:grow 1)
              (graphic 'chevron-down #:size 12 #:look-from 'parent)
              (popup #:open? open? #:on-dismiss (lambda () (signal-set! open? #f)) #:match-width? #t list-el)))
      (hash-set! (element-data el) 'chooser (vector open? current choices))
      el)))

(define (chooser? v) (and (pressable? v) (eq? (prop-ref v 'control) 'chooser)))
(define (chooser-open? el) (signal-ref (vector-ref (hash-ref (element-data el) 'chooser) 0)))
(define (chooser-selection el) (signal-ref (vector-ref (hash-ref (element-data el) 'chooser) 1)))
