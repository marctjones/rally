#lang racket/base
;; The rackmac-text library (the text model the field edits), found as rackmac/text-lib.rkt finds it:
;; in a checkout (and a --link install) it is the sibling directory ../rackmac-text, the file the app
;; and the tests require, so all share one instance; installed on its own, it is the installed
;; `rackmac-text` collection. Decided at compile time.
(require (for-syntax racket/base))

(define-syntax (require+provide-text stx)
  (define src (syntax-source stx))
  (define dir (or (current-load-relative-directory)
                  (and (path? src) (let-values ([(d n dir?) (split-path src)]) d))))
  (define sibling (and (path? dir) (build-path dir 'up "rackmac-text" "main.rkt")))
  (define mp (if (and sibling (file-exists? sibling)) "../rackmac-text/main.rkt" 'rackmac-text))
  (datum->syntax stx `(begin (require ,mp) (provide (all-from-out ,mp)))))

(require+provide-text)
