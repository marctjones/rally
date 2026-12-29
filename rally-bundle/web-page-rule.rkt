#lang racket/base
;; What lets the program that shows a web page (native/rally-webpage, #673) hold its page on Ubuntu, which since 23.10 lets no program make the user
;; namespace that bubblewrap needs, unless AppArmor has a rule for it. The .deb puts the rule in; it is for that one file, and takes nothing else
;; away from the system's protection. `racket rally-bundle/web-page-rule.rkt FILE NAME` prints it, for a file that was built here.
(require racket/contract/base)
(provide
 (contract-out
  [web-page-rule (-> (and/c string? #rx"^/[A-Za-z0-9/._+-]*$") (and/c string? #px"^[A-Za-z0-9._-]+$") string?)]))

;; Unconfined, as for any other program, but for the one thing: that is the way of Ubuntu's own rules
(define (web-page-rule file name)
  (string-append "abi <abi/4.0>,\n\ninclude <tunables/global>\n\nprofile " name " " file " flags=(unconfined) {\n  userns,\n}\n"))

(module+ main
  (define args (current-command-line-arguments))
  (display (web-page-rule (vector-ref args 0) (vector-ref args 1))))
