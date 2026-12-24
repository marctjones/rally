#lang info
;; Linux-only checks of the GTK 4 host, run in a process of their own by rally-tests/rally-gtk-host-test.rkt
;; (GTK 4 and racket/gui's GTK 3 cannot share the process `raco test rally-tests` runs everything in).
(define test-omit-paths 'all)
