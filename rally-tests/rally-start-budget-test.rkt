#lang racket/base
;; What a program costs before anybody uses it (rally #367): what is allocated and how many modules are loaded until its
;; first frame, and the memory of its window at rest. On the headless host, in a process of its own (rally-tools/start-bench.rkt,
;; which also gives the time). These figures hardly change from run to run, so a budget is a tenth more than what was
;; measured (macOS arm64, Racket 9.3, 2026-12-28, in the comment; 406 and 163 MB before what loads late got plain names and contracts were
;; for programs only, #612). The time was 366 ms on 2026-12-22, on a machine at load 7.
;; The modules are files, whatever is loaded of each. 450 on 2026-12-25: the root, the driver, the list and the grid are 63 modules where they were four files (rally #456, #458,
;; #459), and nothing that was not loaded before is. 469 since the text view is 14 and a long text has an index of heights (#467, #468).
;; 487 since the element tree, the text flow and the default theme are folders of parts (#599, #600, #601, #606, #543): the 24 files more are
;; those parts and nothing else. They allocate 3 MB more until the first frame, and the window at rest has what it had.
;; Two more with key profiles (#691): the profile in use, which every text and menu asks for its keys, and the cuts that a profile may keep.
;; One more with the ground that is laid only where it can be seen, which every window's frame asks (521).
;; And one with the lines that a flow takes over from the one before it (#735, 522).
;; Three with what a PDF tells a screen reader (#766, 526): the parts of a page, and which part an element and a line of text are, which
;; whatever draws asks for.
;; If one fails, look for what Rally has begun to load before the number is raised, and say in the commit why it is.
(require rackunit "../rally-tools/start-bench.rkt")
;; So that `raco make` of this file alone, as for a quick run, compiles the host that is loaded late: compiled in memory it brings the compiler's part along.
(module compiled-too racket/base (require (for-label (only-in "../rally/private/host/native/test-backend.rkt"))))
(define env (environment-variables-copy (current-environment-variables)))
(environment-variables-set! env #"RALLY_HOST" #"headless")
(define used (parameterize ([current-environment-variables env]) (measure-start)))
(define-check (check-budget what most)
  (define v (hash-ref used what))
  (printf "~a: ~a of ~a\n" what v most)   ; always, so that the log of each release's round has them
  (unless (<= v most) (fail-check (format "~a: ~a, and the budget is ~a" what v most))))
(test-case "until the first frame" (check-budget 'allocated 385) (check-budget 'modules 530))   ; 357 MB, 526
(test-case "a window at rest" (check-budget 'memory 155))                                       ; 141 MB
