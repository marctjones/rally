#lang racket/base
;; The past of a work (rally/work): its value as it was after each step, and what each step changed. Work's history has all of it, as steps
;; and what leads back from one to the one before, and this gives it in the words of a program that keeps things (things.rkt).
;;
;;   (work-past w)        the moments, the newest first. One that took another step back is a moment too, so what was taken back is still seen
;;                        here. It is not in a file: Work writes only the steps that stand
(require racket/contract/base racket/list "../../../rally/work.rkt" (only-in "../../../rally/main.rkt" author? author-name)
         (only-in "../../../rally/text.rkt" history-past history-moment-step history-moment-value history-node-label history-node-author history-node-time history-node-undoes))
(provide
 (contract-out
  [struct moment ([id exact-nonnegative-integer?] [label string?] [author any/c] [time real?] [value any/c] [before any/c] [undoes (listof exact-nonnegative-integer?)] [stands? boolean?])]
  [work-past (-> work? (listof moment?))]
  [moment-touched (-> moment? list?)]                                  ; the keys of the things that it changed
  [moment-changed? (-> moment? any/c symbol? boolean?)]))              ; whether it changed that field of that thing

;; author: a name. An assistant is an author of Rally's, which has one
(define (name-of a) (if (author? a) (author-name a) a))
;; undoes: the steps that this one took back. stands?: whether it can be taken back itself
(struct moment (id label author time value before undoes stands?) #:transparent)

(define kept (make-weak-hasheq))          ; a work never changes, and a window asks the same of one often
(define (work-past w)
  (hash-ref! kept w
    (lambda ()
      (define h (work-history w))
      (define standing (map work-step-id (work-steps w)))
      (define all (for/list ([m (history-past h (work-value w))]) (cons (history-moment-step m) (history-moment-value m))))
      (for/list ([m (in-list all)] [before (in-list (if (pair? all) (cdr all) '()))])
        (define id (car m))
        (moment id (history-node-label h id) (name-of (history-node-author h id)) (history-node-time h id) (cdr m) (cdr before) (history-node-undoes h id) (and (memv id standing) #t))))))

(define (moment-touched m) (remove-duplicates (for/list ([d (in-list (work-differences (moment-before m) (moment-value m)))] #:when (pair? (second d))) (first (second d)))))
(define none (string->uninterned-symbol "none"))
(define (moment-changed? m id field)
  (define (held v) (hash-ref (hash-ref v id (hasheq)) field none))
  (not (equal? (held (moment-before m)) (held (moment-value m)))))
