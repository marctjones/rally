#lang racket/base
;; A stand-in for an AI assistant: a program of its own that comes in by the fieldbook's door, reads the tables and proposes changes. It
;; counts and compares (noticing.rkt), calls no service and needs no key. A real assistant would use the same two requests.
;;
;;   racket assistant.rkt FOLDER         FOLDER: where the fieldbook wrote its door's address
(module+ main
  (require racket/cmdline "../../../rally/door-client.rkt" "../../../rally/door-tools.rkt" "tools.rkt" "open-file.rkt" "changes.rkt" "noticing.rkt")
  (define folder (command-line #:args (folder) folder))
  (define c (door-connect door-name #:directory folder #:as "The assistant"))
  (define (call tool input) (hash-ref (door-request c (door-tool-name tool) (hasheq 'input input)) 'result))
  (define tables (call read-tables-tool (hasheq)))
  (for ([x (in-list (notice (jsexpr->fieldbook (hash-set tables 'format "fieldbook 1"))))])
    (void (call suggest-changes-tool (hasheq 'title (suggestion-title x) 'why (suggestion-why x) 'changes (suggestion-changes x)))))
  (door-disconnect! c))
