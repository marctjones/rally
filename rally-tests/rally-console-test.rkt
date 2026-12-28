#lang racket/base
;; rally-kit's console (rally #350), on the headless host: typing, the history, what cannot be edited, output from other
;; threads, a flood of it, and the place of a person who reads further up.
(require rackunit racket/list racket/string (except-in "../rally/main.rkt" root? element-root-of root-focused) "../rally/editor.rkt" "../rally/draw.rkt" "../rally/private/runtime/root.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt"
         "../rally-kit/console.rkt" (only-in "../rally/private/entry/test-kit.rkt" wait-until))

(define (show t #:height [h 200])
  (define el (console t))
  (define hl (make-headless el #:width 400 #:height h #:theme light-theme))
  (root-focus! (headless-root hl) el) (headless-frame! hl)
  (values el hl))
(define (type! hl s) (for ([c (in-string s)]) (headless-key! hl c)))
(define (enter! hl s) (type! hl s) (headless-key! hl 'enter))
(define (await-text hl t ok?) (wait-until hl (lambda () (ok? (transcript-text t)))) (headless-frame! hl))
(define (await hl t s) (await-text hl t (lambda (now) (string=? now s))) (check-equal? (transcript-text t) s))
(define (end-shows? el) (and (text-view-position-rect el (editor-state-length (text-view-document el))) #t))

(test-case "Return enters what is typed, once, under a new prompt"
  (define got '())
  (define t (make-transcript #:on-enter (lambda (s) (set! got (cons s got)))))
  (define-values (el hl) (show t))
  (enter! hl "one") (enter! hl "two")
  (check-equal? got '("two" "one"))
  (check-equal? (transcript-text t) "> one\n> two\n> ")
  (check-equal? (signal-peek (transcript-history t)) '("two" "one")))

(test-case "with no #:on-enter it is read from the port"
  (define t (make-transcript))
  (define-values (el hl) (show t))
  (enter! hl "(+ 1 2)") (enter! hl "a line")
  (check-equal? (read (transcript-input t)) '(+ 1 2))
  (check-equal? (read-line (transcript-input t)) "")
  (check-equal? (read-line (transcript-input t)) "a line"))

(test-case "Up and Down go through the history and come back to what was typed"
  (define t (make-transcript #:history '("b" "a")))
  (define-values (el hl) (show t))
  (type! hl "x")
  (define (after key) (headless-key! hl key) (transcript-text t))
  (check-equal? (for/list ([k '(up up up down down down)]) (after k)) '("> b" "> a" "> a" "> b" "> x" "> x")))

(test-case "Return in something unfinished, and Shift with Return, start another line"
  (define t (make-transcript #:complete? (lambda (s) (string-suffix? s ")"))))
  (define-values (el hl) (show t))
  (enter! hl "(a")
  (type! hl "b)")
  (check-equal? (transcript-text t) "> (a\nb)")
  (headless-key! hl 'enter #:mods '(shift))
  (check-equal? (transcript-text t) "> (a\nb)\n"))

(test-case "what is above the prompt stays as it is, and typing there goes to the end"
  (define t (make-transcript))
  (define-values (el hl) (show t))
  (enter! hl "one") (type! hl "tw")
  (text-view-select! el 0 3)
  (headless-key! hl 'backspace)
  (check-equal? (transcript-text t) "> one\n> tw")
  (type! hl "o")
  (check-equal? (transcript-text t) "> one\n> two")
  (text-view-run! el 'select-all) (headless-key! hl 'delete)
  (check-equal? (transcript-text t) "> one\n> ")
  (for ([_ 5]) (text-view-run! el 'undo))
  (check-equal? (transcript-text t) "> one\n> " "what was entered is not taken back"))

(test-case "output goes above the prompt, and leaves the caret with what is typed"
  (define t (make-transcript))
  (define-values (el hl) (show t))
  (type! hl "x")
  (thread-wait (thread (lambda () (display "a\r\nb" (transcript-output t)))))
  (await hl t "a\nb\n> x")
  (display "c\n" (transcript-output t))
  (await hl t "a\nbc\n> x")
  (display "> q\n" (transcript-output t))
  (await hl t "a\nbc\n> q\n> x")
  (type! hl "y")
  (check-equal? (transcript-text t) "a\nbc\n> q\n> xy")
  (transcript-clear! t)
  (await hl t "> xy"))

(test-case "output that begins as the prompt does leaves the caret after the prompt"
  (define t (make-transcript))
  (define-values (el hl) (show t))
  (display "> q\n" (transcript-output t))
  (await hl t "> q\n> ")
  (type! hl "z")
  (check-equal? (transcript-text t) "> q\n> z"))

(test-case "a character written in two halves is one character"
  (define t (make-transcript #:prompt #f))
  (define-values (el hl) (show t))
  (define bs (string->bytes/utf-8 "aéb"))
  (write-bytes bs (transcript-output t) 0 2)
  (await hl t "a")
  (write-bytes bs (transcript-output t) 2)
  (await hl t "aéb"))

(test-case "values are on lines of their own; void is not shown, and a picture is one character"
  (define t (make-transcript #:prompt #f))
  (define-values (el hl) (show t))
  (display "x" (transcript-output t))
  (transcript-value! t "s") (transcript-value! t (void)) (transcript-value! t '(1 2))
  (transcript-value! t (pixels->picture 1 1 (bytes 0 0 0 255)))
  (await hl t "x\n\"s\"\n'(1 2)\n\uFFFC\n"))

(test-case "a flood is held to the limit, and the end stays in view"
  (define t (make-transcript #:limit 50))
  (define-values (el hl) (show t))
  (type! hl "x")
  (thread-wait (thread (lambda () (for ([i 20000]) (displayln i (transcript-output t))))))
  (await-text hl t (lambda (s) (string-suffix? s "19999\n> x")))
  (check-equal? (length (string-split (transcript-text t) "\n")) 51)
  (check-true (end-shows? el))
  (type! hl "y")
  (check-true (string-suffix? (transcript-text t) "\n> xy")))

(test-case "a person who has scrolled back keeps their place"
  (define t (make-transcript #:prompt #f))
  (define-values (el hl) (show t))
  (for ([i 100]) (displayln i (transcript-output t)))
  (await-text hl t (lambda (s) (string-suffix? s "99\n")))
  (check-true (end-shows? el))
  (text-view-scroll-to! el 20) (headless-frame! hl)
  (define top (text-view-state-top (text-view-state-of el)))
  (displayln "more" (transcript-output t))
  (await-text hl t (lambda (s) (string-suffix? s "more\n")))
  (check-equal? (text-view-state-top (text-view-state-of el)) top))

;; #565
(test-case "a console that is made smaller goes on showing the end, and one that was scrolled back does not"
  (define t (make-transcript #:prompt #f))
  (define-values (el hl) (show t))
  (for ([i 100]) (displayln i (transcript-output t)))
  (await-text hl t (lambda (s) (string-suffix? s "99\n")))
  (root-resize! (headless-root hl) 400 80) (headless-frame! hl) (headless-frame! hl)
  (check-true (end-shows? el))
  (displayln "more" (transcript-output t))
  (await-text hl t (lambda (s) (string-suffix? s "more\n")))
  (check-true (end-shows? el))
  (text-view-scroll-to! el 20) (headless-frame! hl)
  (define top (text-view-state-top (text-view-state-of el)))
  (root-resize! (headless-root hl) 400 60) (headless-frame! hl) (headless-frame! hl)
  (check-equal? (text-view-state-top (text-view-state-of el)) top))
