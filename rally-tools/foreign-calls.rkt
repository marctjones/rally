#lang racket/base
;; What Rally calls outside Racket, module by module (rally #465): for whoever reviews it, since a mistake there can corrupt memory.
;; Read from the sources, so it is what is written and not what is in reach.
;;
;;   racket rally-tools/foreign-calls.rkt          a table: how many functions, messages to Cocoa objects and callbacks each module has
;;   racket rally-tools/foreign-calls.rkt --all    each function with its type, too, and each message
(require racket/cmdline racket/file racket/list racket/path racket/runtime-path racket/string)
(define-runtime-path root "..")

;; functions: (cons name type), callbacks: how many places make one, messages: selectors
(struct module-calls (path functions callbacks messages))

(define (forms-of path)
  (parameterize ([read-accept-reader #t] [read-accept-lang #t])
    (call-with-input-file path read)))
(define (all-forms v) (if (pair? v) (cons v (let loop ([v v]) (cond [(pair? v) (append (all-forms (car v)) (loop (cdr v)))] [else '()]))) '()))

(define (calls-of path)
  (define forms (filter list? (all-forms (forms-of path))))
  ;; (define-gtk name type ...), and what else defines a name with a function's type; or get-ffi-obj or a function of the module's own over it, with the name as a string or a quoted symbol
  (define (function f)
    (define type (findf (lambda (t) (and (pair? t) (memq (car t) '(_fun _wfun _cprocedure)))) (cdr f)))
    (define name (if (and (defines? (car f)) (pair? (cdr f)) (symbol? (cadr f))) (symbol->string (cadr f)) (ormap said-name (cdr f))))
    (and type name (cons name type)))
  (define functions (filter-map function forms))
  (define cocoa? (regexp-match? #rx"ffi/unsafe/objc|import-class" (file->string path)))      ; elsewhere `tell` is a name like any other
  (define messages
    (for/list ([f (in-list forms)] #:when (and cocoa? (memq (car f) '(tell tellv))))
      (define said (filter symbol? (if (memq '#:type f) (remove* '(#:type) (cdddr f)) (cddr f))))
      (define words (filter (lambda (w) (string-suffix? (symbol->string w) ":")) said))
      (if (pair? words) (string-append* (map symbol->string words)) (if (pair? said) (symbol->string (last said)) "?"))))
  (define callbacks (for/sum ([f (in-list forms)]) (if (memq (car f) '(foreign-callback function-ptr define-objc-class)) 1 0)))
  (module-calls path (remove-duplicates functions) callbacks (sort (remove-duplicates messages) string<?)))
(define (defines? head) (and (symbol? head) (regexp-match? #rx"^define-(?!syntax)" (symbol->string head))))
(define (said-name v) (cond [(string? v) v] [(and (list? v) (= (length v) 2) (eq? (car v) 'quote) (symbol? (cadr v))) (symbol->string (cadr v))] [else #f]))

(define (rally-modules)
  (for/list ([p (in-directory (build-path root "rally") (lambda (d) (not (member (path->string (file-name-from-path d)) '("compiled" "tests" "tools" "scribblings")))))]
             #:when (path-has-extension? p #".rkt"))
    p))

(module+ main
  (define all? #f)
  (command-line #:once-each ["--all" "each function and message by name" (set! all? #t)])
  (define found
    (filter (lambda (m) (or (pair? (module-calls-functions m)) (pair? (module-calls-messages m)) (positive? (module-calls-callbacks m))))
            (map calls-of (rally-modules))))
  (printf "functions  messages  callbacks  module\n")
  (define (line f m c what) (printf "~a~a~a  ~a\n" (~right f 9) (~right m 10) (~right c 11) what))
  (define (~right n width) (let ([s (number->string n)]) (string-append (make-string (max 0 (- width (string-length s))) #\space) s)))
  (for ([m (in-list found)])
    (line (length (module-calls-functions m)) (length (module-calls-messages m)) (module-calls-callbacks m) (find-relative-path (simplify-path (path->complete-path root)) (simplify-path (module-calls-path m))))
    (when all?
      (for ([f (in-list (module-calls-functions m))]) (printf "    ~a  ~s\n" (car f) (cdr f)))
      (for ([s (in-list (module-calls-messages m))]) (printf "    [~a]\n" s))))
  (define (sum of) (apply + (map of found)))
  (line (sum (lambda (m) (length (module-calls-functions m)))) (sum (lambda (m) (length (module-calls-messages m)))) (sum module-calls-callbacks) "in all"))
