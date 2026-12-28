#lang racket/base
;; What the elements that edit text share for dragging it (layer 4; rally #248): the text field and the text view.
;;
;;   (text-drag data #:actions '(move copy) #:on-end proc)   a drag of data's text, with its beginning beside the pointer
;;   (dropped-text data)    the text to take from what is dropped, or #f: a drag with files is the application's
;;
;; and for an element that edits a line of text, a text-line (the text field, a grid's cell editor; rally #337):
;;   (hold-selection! el)          a press on the selection, which drags its text once it moves
;;   (selection-held? el)          until it moves or is let go
;;   (release-selection! el)       it was let go: whether it was held
;;   (drag-selection el line)      the element's #:drag: the held selection's text, or #f
;;   (dragged-out? el)             its text is on its way elsewhere, which what leaving it would do has to wait for
;;   (text-line-drop el line #:at? (x y -> any) #:area (x y -> rect or #f))    the element's #:drop, where at? says the line is; area:
;;       tree/drag.rkt's, for a line that is only a part of the element
;;   (drop-mark el)                where what is over it would go, (cons position side) for its painter, or #f
;;   (forget-drags! el)            the line is edited no more
(require "../base/contract.rkt" "../tree/drag.rkt" "text.rkt" "../mechanisms/line-editing.rkt" "../runtime/element-services.rkt" "../tree/element.rkt")
(provide (contract-out
          [text-drag (-> drag-data? #:actions (non-empty-listof drop-action/c) #:on-end (-> (or/c #f drop-action/c) any) drag?)]
          [dropped-text (-> drag-data? (or/c #f string?))]
          [struct text-line ([state (-> any/c)]                    ; its field state now, or #f when it is not edited
                             [place-at (-> real? (values exact-nonnegative-integer? any/c))]   ; the place nearest x, and its side
                             [update! (-> any/c any)]              ; takes a new state
                             [composing? (-> any/c)]               ; an input method is at work in it
                             [line-breaks (or/c 'space 'keep)]
                             [left! (-> any)])]                    ; what leaving it put off, when its text was dragged out
          [hold-selection! (-> element? any)]
          [selection-held? (-> element? boolean?)]
          [release-selection! (-> element? boolean?)]
          [drag-selection (-> element? text-line? (or/c #f drag?))]
          [dragged-out? (-> element? boolean?)]
          [text-line-drop (->* (element? text-line?) (#:at? (-> real? real? any/c) #:area (-> real? real? any/c)) drop-target?)]
          [drop-mark (-> element? (or/c #f pair?))]
          [forget-drags! (-> element? any)]))

(define preview-length 40)
(define (text-drag data #:actions actions #:on-end on-end)
  (drag data #:actions actions #:on-end on-end #:preview (text (beginning (drag-data-text data)))))
(define (beginning s)
  (define line (regexp-replace* #px"\\s+" (substring s 0 (min (string-length s) (* 2 preview-length))) " "))
  (if (> (string-length line) preview-length) (string-append (substring line 0 preview-length) "\u2026") line))

(define (dropped-text data)
  (define s (drag-data-text data))
  (and s (null? (drag-data-files data)) (not (string=? s "")) s))

;; ---- a line of text that an element edits ------------------------------------------------------------
;; In the element's data:
;; 'pressed-on: the button went down on the selection, and has not moved yet nor been let go.
;; 'dragged: what is being dragged out, a taken, with the line's text as it was then.
;; 'drop-at: where what is over the line would go, (cons position side).
(struct text-line (state place-at update! composing? line-breaks left!))
(struct taken (data text from to))

(define (hold-selection! el) (hash-set! (element-data el) 'pressed-on #t))
(define (selection-held? el) (hash-ref (element-data el) 'pressed-on #f))
(define (release-selection! el) (begin0 (selection-held? el) (hash-remove! (element-data el) 'pressed-on)))
(define (dragged-out? el) (and (hash-ref (element-data el) 'dragged #f) #t))
(define (drop-mark el) (hash-ref (element-data el) 'drop-at #f))
(define (forget-drags! el) (for ([k (in-list '(pressed-on dragged drop-at))]) (hash-remove! (element-data el) k)))

(define (drag-selection el line)
  (define st ((text-line-state line)))
  (and (release-selection! el) st
       (let ([data (drag-data #:text (field-selected-text st))])
         (define-values (from to) (field-range st))
         (hash-set! (element-data el) 'dragged (taken data (field-text st) from to))
         (text-drag data #:actions '(move copy) #:on-end (lambda (action) (dragged-away! el line action))))))
;; Elsewhere took it: what was moved goes, if the text is still the one it was dragged from.
(define (dragged-away! el line action)
  (define was (dragged el line))
  (hash-remove! (element-data el) 'dragged)
  (when (and was (eq? action 'move))
    (define selected (field-place (field-place ((text-line-state line)) (taken-from was)) (taken-to was) #:extend? #t))
    ((text-line-update! line) (field-delete selected 'back)))
  (unless (has-state? el 'focused) ((text-line-left! line))))
(define (dragged el line)
  (define was (hash-ref (element-data el) 'dragged #f))
  (define st ((text-line-state line)))
  (and was st (string=? (taken-text was) (field-text st)) was))

(define (set-drop-mark! el at)
  (unless (equal? at (drop-mark el))
    (if at (hash-set! (element-data el) 'drop-at at) (hash-remove! (element-data el) 'drop-at))
    (invalidate! el '(paint))))
;; Where e's text would go: (values position side moved), moved the range that goes from this same line. The position is
;; #f when a drop there leaves the text as it is: on the very text that is dragged.
(define (drop-place el line e action)
  (define-values (p side) ((text-line-place-at line) (drop-event-x e)))
  (define was (dragged el line))
  (define own (and was (eq? (taken-data was) (drop-event-data e)) (cons (taken-from was) (taken-to was))))
  (define moved (and own (eq? action 'move) own))
  (values (and (not (and own (if moved (<= (car own) p (cdr own)) (< (car own) p (cdr own))))) p) side moved))
(define (text-line-drop el line #:at? [at? (lambda (x y) #t)] #:area [area (lambda (x y) #f)])
  (drop-target-within (drop-target
   #:over (lambda (e)
            (define action (and (dropped-text (drop-event-data e)) (at? (drop-event-x e) (drop-event-y e))
                                (not ((text-line-composing? line))) (drop-event-action e)))
            (define-values (p side _moved) (if action (drop-place el line e action) (values #f #f #f)))
            (set-drop-mark! el (and p (cons p side)))
            action)
   #:on-leave (lambda () (set-drop-mark! el #f))
   #:on-drop (lambda (e action)
               (define-values (p _side moved) (drop-place el line e action))
               (define was (dragged el line))
               (when (and was (eq? (taken-data was) (drop-event-data e)))
                 (hash-remove! (element-data el) 'dragged))   ; nothing is left for dragged-away!
               (define r (element-root-of el))
               (when r (root-focus! r el))
               (define st ((text-line-state line)))
               (when (and p st)
                 ((text-line-update! line)
                  (field-drop st (dropped-text (drop-event-data e)) (min p (string-length (field-text st)))
                              #:moved moved #:line-breaks (text-line-line-breaks line))))))
   area))
