#lang racket/base
;; Which libraries a program takes from the folder it is started in: there should be none (rally/platform/private/system-library.rkt, system-objc.rkt).
(require racket/file racket/list racket/path racket/port "temp.rkt" (only-in "../rally/private/drawing/skia/library.rkt" library-file))
(provide taken-from-start-folder)

;; The program runs twice in a folder of its own. Racket logs each name it looks for; after the first run there is a library under each that was not
;; found, and what the second run loads of those is the answer.
(define (taken-from-start-folder program arguments environment)
  (define dir (make-temporary-directory))
  (define env (environment-variables-copy environment))
  (environment-variables-set! env #"PLTSTDERR" #"debug@ffi-lib")
  (define (log-of-run)
    (define-values (process out in _err)
      (parameterize ([current-directory dir] [current-environment-variables env]) (apply subprocess #f #f 'stdout program arguments)))
    (close-output-port in)
    (begin0 (port->string out) (close-input-port out) (subprocess-wait process)))
  ;; a line for each place that was tried in vain, and one for what was loaded: #<path:/a/b.so> or "b.so"
  (define (names said before) (for/list ([m (in-list (regexp-match* (pregexp (string-append "(?m:" before "(?:#<path:([^>\n]+)>|\"([^\"\n]+)\"))")) said #:match-select cdr))])
                                (path->string (file-name-from-path (or (car m) (cadr m))))))
  (define asked (remove-duplicates (names (log-of-run) "^  ")))
  (for ([name (in-list asked)]) (copy-file library-file (build-path dir name)))
  (define loaded (names (log-of-run) "loaded "))
  (filter (lambda (name) (member name loaded)) asked))
