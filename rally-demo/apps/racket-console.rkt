#lang racket/base
;; A Racket console: expressions are evaluated in a process of their own, so a program that never ends, or that brings its
;; Racket down, leaves the window as it is. An example of rally-kit's console (rally #350).
;;
;;   racket rally-demo/apps/racket-console.rkt
;;
;;   (filled-ellipse 80 40)                        a picture as a result
;;   (car '())                                     an error
;;   (let loop ([i 0]) (println i) (loop (add1 i)))   until Stop is pressed
;;   (string-upcase (read-line))                   reads the next thing that is entered
;;
;; racket-console-worker.rkt is what runs in the other process. It gets what is entered as it is, and answers with messages.
(module configure-runtime racket/base (require "../../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base racket/match racket/port racket/runtime-path compiler/find-exe
         "../../rally/main.rkt" "../../rally/draw.rkt" "../../rally/editor.rkt" "../../rally-kit/console.rkt")
(provide (contract-out [open-racket-console (-> any/c)]))
(define-runtime-path worker-path "racket-console-worker.rkt")

;; Everything of one worker, its process, threads and ports, is under its custodian. entries: a port for what is entered.
(struct worker (custodian entries))

(define (start-worker hear!)
  (define c (make-custodian))
  (define-values (from-entries entries) (make-pipe))
  (parameterize ([current-custodian c] [current-subprocess-custodian-mode 'kill])
    (define-values (_process out in err) (subprocess #f #f #f (find-exe) worker-path))
    ;; on a thread, since a program that does not read would make the window wait
    (thread (lambda () (copy-port from-entries in)))
    (thread (lambda () (for ([line (in-lines err)]) (hear! (list 'err (string->bytes/utf-8 (string-append line "\n")))))))
    (thread (lambda () (let loop () (define m (read out)) (hear! (if (eof-object? m) '(ended) m)) (unless (eof-object? m) (loop))))))
  (worker c entries))

;; Whether every expression in s is closed. One that cannot be read is, so that the worker says what is wrong with it.
(define (closed? s)
  (with-handlers ([exn:fail:read:eof? (lambda (e) #f)] [exn:fail:read? (lambda (e) #t)])
    (for ([_ (in-port read (open-input-string s))]) (void))
    #t))

(define (open-racket-console)
  (define busy? (signal #t))       ; until the worker says that it waits for an expression
  (define current #f)
  (define talk
    (make-transcript #:on-enter (lambda (s) (write-string s (worker-entries current)) (newline (worker-entries current)))
                     ;; what a running program reads is a line, whatever is in it
                     #:complete? (lambda (s) (or (signal-peek busy?) (closed? s)))
                     ;; the worker has made strings of its values
                     #:show (lambda (v) (if (string? v) v (value-content v)))))
  (define note (text-style #:color 'text-2 #:slant 'italic))
  ;; On the worker's own thread, which ends with the worker.
  (define (hear! message)
    (match message
      [(list 'out bs) (write-bytes bs (transcript-output talk))]
      [(list 'err bs) (write-bytes bs (transcript-error-output talk))]
      [(list 'value s) (transcript-value! talk s)]
      [(list 'picture bs) (transcript-value! talk (or (read-picture bs) "#<picture>"))]
      [(list 'busy now?) (signal-post! busy? now?)]
      [(list 'ended) (transcript-value! talk "The program ended. Press Stop to start again." #:style note) (signal-post! busy? #t)]))
  (define (start!) (set! current (start-worker hear!)))
  (define (stop!)
    (custodian-shutdown-all (worker-custodian current))
    (signal-set! busy? #t)
    (transcript-value! talk "Stopped. What was defined is gone." #:style note)
    (start!))
  (start!)
  (open-window #:title "Racket console" #:width 640 #:height 460 #:on-close (lambda () (custodian-shutdown-all (worker-custodian current)))
    (column #:gap 0
            (row #:padding 6 #:gap 6
                 (button "Stop" #:enabled? busy? #:action stop!)
                 (button "Clear" #:action (lambda () (transcript-clear! talk))))
            (console talk #:grow 1))))

(module+ main
  (void (open-racket-console))
  (wait-for-windows))
