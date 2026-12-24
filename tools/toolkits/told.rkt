#lang racket/base
;; What each program here does for run.rkt, in Racket: it says when its first frame is there, and ends when its input does.
(provide tell-first-frame! which-window rows settings)

(define rows 1000)          ; of the list
(define settings 24)        ; rows of the form
;; 'small or 'form, from the command line
(define (which-window) (string->symbol (vector-ref (current-command-line-arguments) 0)))

(define (tell-first-frame!)
  (printf "frame ~a\n" (current-inexact-milliseconds))
  (flush-output)
  (void (thread (lambda () (let loop () (unless (eof-object? (read-byte)) (loop))) (exit 0)))))
