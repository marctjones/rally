#lang racket/base
;; What a kind of change supplies so that undo (history.rkt) can record it, take it back, and take it back when
;; other changes came after it. A change is an immutable value that edits one kind of value; the history never looks
;; inside either. Text's change sets (changes.rkt) are one kind, a text with its properties (document-changes.rkt)
;; another, and an application may add its own.
;;
;;   (change-apply c v)            -> the value c gives, and the change that takes it back
;;   (change-rebase a b [back])    two changes of one value -> a for the value b gives, and b for the value a gives, so
;;                                 that b then a* and a then b* give the same value; #f and #f when the two cannot be
;;                                 told apart. Without it a step is undone only while it is the last. back, when given,
;;                                 is the change that takes b back.
;;   (change-compose a b [undone]) a, then b, as one change; #f when one change cannot say both. Without it steps never
;;                                 join. undone, when given, is the change that a takes back: what a takes out and b
;;                                 puts in again is then the same thing, which the result leaves where it is.
;;   (change-depends? c back)      whether the change c builds on an earlier one, given as `back`, the change that takes
;;                                 the earlier one back, for the value c is for: c deletes or edits what it put in, or
;;                                 removes the place where it took something out. Without it, and whatever it says, c
;;                                 also builds on what change-rebase cannot tell it apart from.
;;   (change-joins? a b)           whether their composition says all that a and then b say, also to a change that is
;;                                 rebased past it. Without it, it does.
;;   (change-empty? c)             whether c does nothing
;;   (change-map-selection c sel)  a selection carried through c; without it, unchanged
(require racket/generic)
(provide prop:completed change-completed prop:named-as change-named-as     ; for undo's own use
         gen:change change? change-apply change-rebase change-compose change-depends? change-joins? change-empty? change-map-selection)

;; When steps join, the history knows the values too, and so the change between them exactly, as change-apply gives it. A kind whose
;; composition may leave something out has this property, a procedure of a composed change and the exact one: -> one that says what
;; both do.
(define-values (prop:completed completed? completed-ref) (make-struct-type-property 'completed))
(define (change-completed c exact) (if (completed? c) ((completed-ref c) c exact) c))

;; A change gives what it takes out names (changes.rkt), so taking one back twice, only to know exactly what it does, gives the
;; same change with new ones. A kind of change with names has this property, a procedure of such a change and the one it was made
;; of: -> the first with the names of the second. Without it a step would have one more name to carry for each key (rally #427).
(define-values (prop:named-as named-as? named-as-ref) (make-struct-type-property 'named-as))
(define (change-named-as c original) (if (named-as? c) ((named-as-ref c) c original) c))

(define-generics change
  (change-apply change value)
  (change-rebase change other [back])
  (change-compose change later [undone])
  (change-depends? change back)
  (change-joins? change later)
  (change-empty? change)
  (change-map-selection change selection)
  #:fallbacks
  [(define (change-rebase c other [back #f]) (values #f #f))
   (define (change-compose c later [undone #f]) #f)
   (define (change-depends? c back) #f)
   (define (change-joins? c later) #t)
   (define (change-empty? c) #f)
   (define (change-map-selection c selection) selection)])
