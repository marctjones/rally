#lang racket/base
;; Every procedure a host gives the OS is made by one guarded form (rally #117): the names that make an
;; unguarded one appear only in the two modules that define it. And memory the OS writes an answer to stays
;; where it is: a call that calls back into Racket can run the garbage collector, which moves ordinary
;; memory, and the OS then writes over whatever is there by then (rally #207). Reads the sources, so it
;; runs on every platform. And a number that a structure of the system's settles has a name, define-abi-fact's, by which
;; rally-tools/foreign-check.rkt holds it against the header (rally #987).
(require rackunit racket/file racket/list racket/match racket/path racket/runtime-path racket/string)
(define-runtime-path host-dir "../rally/private/host")
(define-runtime-path services-dir "../rally/platform/private")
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

;; A place or a size as a bare number: an index or an offset other than 0, and memory of so many bytes for which no type is given.
(define (bare-number form)
  (define (place? n) (and (exact-integer? n) (not (zero? n))))
  (match form
    [(list 'ptr-ref _ _ (? place? n)) n]
    [(list 'ptr-ref _ _ ''abs (? place? n)) n]
    [(list 'ptr-set! _ _ (? place? n) _) n]
    [(list 'ptr-set! _ _ ''abs (? place? n) _) n]
    [(list 'ptr-add _ (? place? n)) n]
    [(list 'memset _ _ (? place? n)) n]
    [(list 'malloc given ...)
     (and (not (ormap (lambda (g) (and (symbol? g) (regexp-match? #rx"^_" (symbol->string g)))) given)) (findf place? given))]
    [_ #f]))
(define (bare-numbers form)
  (cond [(bare-number form) (list form)]
        [(and (pair? form) (memq (car form) '(module+ module*))) '()]      ; a module's own tests
        [(pair? form) (append (bare-numbers (car form)) (bare-numbers (cdr form)))]
        [else '()]))
(define (forms-of p)
  (parameterize ([read-accept-reader #t] [read-accept-lang #t]) (call-with-input-file p (lambda (in) (syntax->datum (read-syntax p in))))))

(test-case "a size or a place in a structure is a named fact, never a bare number (#987)"
  (check-equal? (length (bare-numbers '((malloc 4 'raw) (ptr-ref p _int 1) (ptr-ref p _int 'abs 72) (ptr-set! p _int 'abs 8 0) (ptr-add p 8)))) 5)
  (check-equal? (bare-numbers '((malloc 'raw 4 _uint16) (ptr-ref p _int 0) (ptr-ref p _int 'abs SIZE-AT) (ptr-set! p _int 5) (malloc SIZE 'raw))) '())
  (for* ([folder (in-list (list host-dir services-dir))]
         [p (in-directory (simple-form-path folder) (lambda (d) (not (regexp-match? #rx"compiled$" (path->string d)))))]
         #:when (path-has-extension? p #".rkt"))
    (for ([form (in-list (bare-numbers (forms-of p)))])
      (check-true #f (format "~a: ~s has a bare number. Name it with define-abi-fact (rally/platform/private/system-library.rkt)" p form)))))
