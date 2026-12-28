#lang racket/base
;; What `raco rally-bundle` refuses to package (rally #441, #443, #527): a scripting prompt or a door that the description does not name,
;; and a tool for developing always.
(require "temp.rkt" rackunit "packed.rkt")

(write-both!)
(test-case "a scripting prompt does not go in unless the description says so"
  (check-exn (lambda (e) (and (exn:fail:user? e) (regexp-match? #rx"add [(]scripting #t[)]" (exn-message e)))) (lambda () (packed (described "both.rkt")))))

(test-case "nor does a door, which a scripting prompt alone does not bring"
  (check-exn (lambda (e) (and (exn:fail:user? e) (regexp-match? #rx"add [(]door #t[)]" (exn-message e)))) (lambda () (packed (described "both.rkt" '(scripting #t)))))
  (write-program! "prompt.rkt" `(require (only-in ,(module-of "rally-kit" "scripting.rkt"))))
  (check-pred file-exists? (packed (described "prompt.rkt" '(scripting #t)))))

(test-case "a tool for developing does not go in"
  (for ([part '(("rally" "private" "entry" "prompt.rkt") ("rally" "private" "windows" "door-development.rkt"))])
    (write-program! "developing.rkt" `(require (only-in ,(apply module-of part))))
    (check-exn (lambda (e) (and (exn:fail:user? e) (regexp-match? #rx"tool for developing" (exn-message e))))
               (lambda () (packed (described "developing.rkt" '(scripting #t)))))))
