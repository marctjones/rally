#lang racket/base
;; The kit's own words, as Rally's are in words.rkt: every word that a control of the kit shows, or tells a screen reader,
;; that the application did not give it.
;;
;;   (kit-word 'dismiss)     "Dismiss"
;;   (current-kit-words)     a parameter: a table from a word's name to its text, for the words that are to be others
(require racket/contract/base)
(provide (contract-out
          [english-kit-words kit-words/c]
          [kit-words/c flat-contract?]
          [current-kit-words (parameter/c kit-words/c)]
          [kit-word (-> (lambda (v) (hash-has-key? english-kit-words v)) string?)]))

(define english-kit-words
  (hasheq 'commands "Commands" 'find-command "Find a command" 'no-commands "No command has that name"))

(define kit-words/c
  (flat-named-contract
   'kit-words/c
   (lambda (v)
     (and (hash? v) (immutable? v)
          (for/and ([(name text) (in-hash v)]) (and (hash-has-key? english-kit-words name) (string? text)))))))

(define current-kit-words (make-parameter english-kit-words))
(define (kit-word name)
  (hash-ref (current-kit-words) name (lambda () (hash-ref english-kit-words name))))
