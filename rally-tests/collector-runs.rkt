#lang racket/base
;; Programs in processes of their own, for the tests of when Racket's collector works (rally-memory-test.rkt, rally-put-off-test.rkt): each start happens once in one.
;;
;;   (tried expression ...)   runs them after racket/base and ffi/unsafe/vm on the headless host, checks that nothing was raised, and gives what the program wrote first: at the
;;                            end it writes (list collect-trip-bytes heap-reserve-ratio). In them (now 'name) calls a primitive of Chez Scheme
;;   main, ...                the modules' paths
(require rackunit racket/runtime-path racket/system compiler/find-exe)
(provide tried main startup window memory put-off collector work)
(define-runtime-path main "../rally/main.rkt")
(define-runtime-path startup "../rally/startup.rkt")
(define-runtime-path window "../rally/private/windows/window.rkt")
(define-runtime-path memory "../rally/private/base/memory.rkt")
(define-runtime-path put-off "../rally/private/base/put-off.rkt")
(define-runtime-path collector "../rally/private/base/start-collector.rkt")
(define-runtime-path work "../rally/private/host/native/driver/work.rkt")
;; the programs start Rally by its path, which raco make does not see: with this it compiles Rally first, where a test is run alone
(module compiled racket/base (require (only-in "../rally/main.rkt")))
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
