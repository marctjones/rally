#lang racket/base
;; When Racket's collector works in a program with windows (rally #431, #450; base/memory.rkt): not while it starts, and once
;; when its first window has been left alone. In processes of their own, as both happen once in one.
(require rackunit racket/port racket/runtime-path racket/system compiler/find-exe)
(define-runtime-path main "../rally/main.rkt")
(define-runtime-path window "../rally/private/windows/window.rkt")
(module+ test
  (define (tried . program)
    (define out (open-output-string))
    (define said (open-output-string))
    (define ok? (parameterize ([current-output-port out] [current-error-port said] [current-input-port (open-input-string "")]
                               [current-environment-variables (environment-variables-copy (current-environment-variables))])
                  (putenv "RALLY_HOST" "headless")
                  (system* (find-exe) "-l" "racket/base" "-l" "ffi/unsafe/vm" "-e"
                           (format "~s" `(begin (define (now name) ((vm-primitive name))) ,@program (writeln (list (now 'collect-trip-bytes) (now 'heap-reserve-ratio))))))))
    (check-true ok? (get-output-string said))
    (read (open-input-string (get-output-string out))))
  (when (eq? (system-type 'vm) 'chez-scheme)
    (define usual (tried '(void)))
    (define rally `(dynamic-require (string->path ,(path->string main)) #f))
    (define (from name) `(dynamic-require (string->path ,(path->string main)) ',name))
    (test-case "the first collection waits while a program starts, and the next ones do not"
      (check-equal? (car (tried rally)) (* 256 1024 1024))
      (check-equal? (tried rally '(for ([_ 400]) (make-bytes 1000000)) '(sleep 0)) usual))
    (test-case "a window left alone gives the empty memory back, once"
      (define open `(,(from 'open-window) (,(from 'text) "Hello") #:width 200 #:height 100))
      (define own `((dynamic-require (string->path ,(path->string window)) 'current-host-loop) 'own))
      (define given-back '(let wait ([n 300]) (unless (or (zero? n) (< (now 'heap-reserve-ratio) 1)) (sleep 0.1) (wait (sub1 n)))))
      (check-equal? (tried rally own `(void ,open) given-back) (list (car usual) 0.25)))
    (test-case "a program that turns the loop itself has its collector as it was"
      (define open `(,(from 'open-window) (,(from 'text) "Hello") #:width 200 #:height 100))
      (check-equal? (cadr (tried rally `(void ,open) '(sleep 1.5))) (cadr usual)))))
