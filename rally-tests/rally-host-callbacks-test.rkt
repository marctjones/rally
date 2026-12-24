#lang racket/base
;; Every procedure a host gives the OS is made by one guarded form (rally #117): the names that make an
;; unguarded one appear only in the two modules that define it. And memory the OS writes an answer to stays
;; where it is: a call that calls back into Racket can run the garbage collector, which moves ordinary
;; memory, and the OS then writes over whatever is there by then (rally #207). Reads the sources, so it
;; runs on every platform.
(require rackunit racket/file racket/path racket/runtime-path racket/string)
(define-runtime-path host-dir "../rally/private/host")
(define host (simple-form-path host-dir))

(define raw
  '(("function-ptr" "native/callback.rkt")
    ("objc-block" "cocoa/ffi.rkt")
    ("define-objc-class" "cocoa/ffi.rkt")))

(define (code-of p) (regexp-replace* #px"(?m:;[^\n]*$)" (file->string p) ""))

(define files
  (for*/list ([p (in-directory host)]
              #:when (regexp-match? #rx"[.]rkt$" (path->string p))
              [rel (in-value (string-join (map path->string (explode-path (find-relative-path host p))) "/"))]
              #:unless (regexp-match? #rx"^gui/|compiled/" rel))
    rel))

(test-case "raw foreign callbacks are made only where the guarded form is defined"
  (check-true (> (length files) 15) "the listing finds the hosts")
  (for* ([rel (in-list files)] [r (in-list raw)])
    (define used? (regexp-match? (regexp (string-append "[( ]" (regexp-quote (car r)) "[ )\n]")) (code-of (build-path host rel))))
    (check-false (and used? (not (equal? rel (cadr r))))
                 (format "host/~a uses ~a: use host/~a's guarded form" rel (car r) (cadr r)))))

;; AppKit may call a block while Racket looks for an event, a blocking call. Racket adds #:async-apply to a method by itself, not to a block.
(test-case "every block for AppKit can be called during a blocking call (#476)"
  (define types (regexp-match* #px"[(]objc-block\\s+[(]_fun\\s[^()]*" (code-of (build-path host "cocoa/ffi.rkt"))))
  (check-true (>= (length types) 3) "the search finds the blocks")
  (for ([t (in-list types)]) (check-true (string-contains? t "#:async-apply") t)))

(test-case "an out parameter's memory does not move"
  (for* ([rel (in-list files)] [m (in-list (regexp-match* #px"[(]_ptr\\s+(?:o|io)\\s[^()]*[)]" (code-of (build-path host rel))))])
    (check-true (string-contains? m "atomic-interior") (format "host/~a: ~a needs atomic-interior" rel m))))
