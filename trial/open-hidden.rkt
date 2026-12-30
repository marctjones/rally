#lang racket/base
;; Typing right after a large document opened, in a real window that nobody sees (RALLY_HIDDEN=1): rally #735. Nothing is typed into other programs, and the
;; screen is not read. A letter goes to Rally as the driver's own events do, and its time ends when the window's frame has been handed to the system.
;;   racket trial/open-hidden.rkt        8 openings, some 25 s each; prints the slow letters, the collections and when the machine itself stood still
;; Rally's own collections are told of by own-collections.patch.
(require racket/list racket/string racket/system racket/file racket/runtime-path compiler/find-exe)
(define-runtime-path me "open-hidden.rkt")
(define (now) (current-inexact-milliseconds))
(define letters 100)

(module watch racket/base        ; a program that has nothing to do with Rally: it sleeps 5 ms at a time
  (provide watch)
  (define (watch)
    (let loop ([at (current-inexact-milliseconds)])
      (sleep 0.005)
      (define t (current-inexact-milliseconds))
      (when (> (- t at) 60) (eprintf "MACHINE stood still ~a ms\n" (round (- t at))))
      (loop t))))

(define (launch)
  (define (run MB after)
    (define lines '()) (define opened #f)
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! env #"PLTSTDERR" #"error debug@GC")
    (when (eq? (system-type 'os) 'macosx)       ; always hidden there: nobody's screen shows it
      (environment-variables-set! env #"RALLY_HIDDEN" #"1") (environment-variables-set! env #"RALLY_HOST" #"cocoa") (environment-variables-set! env #"RALLY_ON_SCREEN" #f))
    (define (start . args)
      (define-values (p _o _i err)
        (parameterize ([current-environment-variables env]) (apply subprocess (current-output-port) #f #f (find-exe) (path->string me) args)))
      (values p (thread (lambda () (for ([l (in-lines err)])
                                     (define t (now))
                                     (when (equal? l "open") (set! opened t))
                                     (set! lines (cons (cons t l) lines)))))))
    (define-values (w _wt) (start "watch"))
    (define-values (p pt) (start "program" (number->string MB) (number->string after)))
    (define ended? (sync/timeout 120 p))
    (sync/timeout 1 pt) (subprocess-kill w #t) (unless ended? (subprocess-kill p #t))
    (define all (reverse lines))
    (define times (sort (for*/list ([l all] [m (in-value (regexp-match #rx"^LETTER ([0-9.]+)" (cdr l)))] #:when m) (string->number (cadr m))) <))
    (printf "== ~a MB beside, typed ~a ms after it opened: " MB after)
    (if (null? times) (printf "NOTHING TYPED\n")
        (printf "~a letters, median ~a ms, nine in ten ~a, longest ~a\n" (length times) (list-ref times (quotient (length times) 2)) (list-ref times (quotient (* 9 (length times)) 10)) (last times)))
    (for ([l all])
      (define t (if opened (/ (- (car l) opened) 1000) -1))
      (define letter (regexp-match #rx"^LETTER ([0-9.]+)" (cdr l)))
      (when (and (> t 0) (if letter (> (string->number (cadr letter)) 60) (or (not (regexp-match? #rx"GC: 0:(min|atexit)" (cdr l))) (regexp-match? #rx"[0-9][0-9]ms @" (cdr l)))))
        (printf "  ~a s  ~a\n" (real->decimal-string t 2) (cdr l))))
    (flush-output))
  (for* ([_ 2] [after '(0 300)] [MB '(0 200)]) (run MB after)))

(define (program MB after)
  ((dynamic-require (build-path me 'up "open-hidden-program.rkt") 'program) MB after letters))

(module+ test       ; on GitHub's Mac
  (module config info (define timeout 900))
  (unless (system* (find-exe) "-l-" "raco" "make" "-j" "4" (path->string (build-path me 'up "open-hidden-program.rkt"))) (error "raco make"))
  (launch))
(module+ main
  (define args (vector->list (current-command-line-arguments)))
  (cond [(null? args) (launch)]
        [(equal? (car args) "watch") ((dynamic-require `(submod ,me watch) 'watch))]
        [else (program (string->number (cadr args)) (string->number (caddr args)))]))
