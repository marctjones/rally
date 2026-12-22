#lang racket/base
;; The process in which racket-console.rkt evaluates. What is entered comes on the standard input, where a program can read it
;; too. The standard output has one message on each line, as `write` has it:
;;
;;   (out bytes) (err bytes)   what the program printed
;;   (value string)            a result, printed
;;   (picture bytes)           a result that can be shown as an image, a PNG
;;   (busy #t) (busy #f)       an expression was read; the next one is waited for
(require file/convertible racket/pretty)

(define messages (current-output-port))
(define sending (make-semaphore 1))
(define (send! m) (call-with-semaphore sending (lambda () (write m messages) (newline messages) (flush-output messages))))
(define (port-for kind)
  (make-output-port kind always-evt
                    (lambda (bs start end _now? _breakable?)
                      (when (< start end) (send! (list kind (subbytes bs start end))))
                      (- end start))
                    void))

(define (show! v)
  (define picture (and (convertible? v) (convert v 'png-bytes #f)))
  (cond [(void? v) (void)]
        [picture (send! (list 'picture picture))]
        [else (send! (list 'value (pretty-format v #:mode 'print)))]))

(module+ main
  (define space (make-base-namespace))
  (parameterize ([current-namespace space] [current-output-port (port-for 'out)] [current-error-port (port-for 'err)])
    (namespace-require 'racket)
    (with-handlers ([exn:fail? void]) (namespace-require 'pict))     ; pictures, where the library is installed
    (define in (current-input-port))
    (let loop ()
      (send! '(busy #f))
      ;; an error, also one of reading, leaves the rest of what was entered with it
      (define more?
        (call-with-continuation-prompt
         (lambda ()
           (with-handlers ([(lambda (e) (not (exn:break? e)))
                            (lambda (e)
                              (when (exn:fail:read? e) (skip-what-is-there! in))
                              (if (exn? e) ((error-display-handler) (exn-message e) e) (eprintf "raised ~e\n" e))
                              #t)])
             (define form (read-syntax 'console in))
             (cond
               [(eof-object? form) #f]
               [else
                (send! '(busy #t))
                (regexp-try-match #px"^[ \t]*\n" in)     ; so that a read-line gets the next line, and not the end of this one
                (call-with-values (lambda () (eval (namespace-syntax-introduce form))) (lambda vs (for-each show! vs)))
                #t])))
         (default-continuation-prompt-tag)
         (lambda _ #t)))
      (when more? (loop)))))

(define (skip-what-is-there! in)
  (when (char-ready? in) (unless (eof-object? (read-char in)) (skip-what-is-there! in))))
