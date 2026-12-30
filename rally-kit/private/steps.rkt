#lang racket/base
;; What the controls that show a history share: the history in what they are given, and what a step is called.
(require racket/contract/base (only-in "../../rally/main.rkt" author? author-name) "../../rally/editor.rkt" "../words.rkt")
(provide (contract-out
          [step/c flat-contract?]
          [history-in (-> (or/c editor-state? (cons/c history? any/c)) history?)]
          [plan-of (-> (or/c editor-state? (cons/c history? any/c)) step/c (or/c #f undo-plan?))]
          [step-label (-> history? step/c string?)]
          [step-who (-> history? step/c (-> any/c string?) string?)]
          [source-name (-> any/c string?)]))

(define step/c exact-nonnegative-integer?)

(define (history-in v) (if (editor-state? v) (state-history v) (car v)))
;; What undoing the step does, with those that build on it; #f when it is undone, or no longer in the history.
(define (plan-of v id)
  (and (memv id (history-steps (history-in v)))
       (if (editor-state? v)
           (state-undo-plan v id #:dependents 'with)
           (history-undo-plan (car v) (cdr v) id #:dependents 'with))))

(define (step-label h id)
  (define label (history-node-label h id))
  (cond [(not label) (kit-word 'edit)] [(string? label) label] [else (format "~a" label)]))
;; Who did a step: its author, where one was told, such as an assistant that typed for the person (rally #700), and else its source, as who says it
(define (step-who h step who)
  (define a (history-node-author h step))
  (if (and (author? a) (not (string=? (author-name a) ""))) (author-name a) (who (history-node-source h step))))
(define (source-name source) (if (eq? source 'person) (kit-word 'you) (format "~a" source)))
