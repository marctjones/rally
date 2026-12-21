#lang racket/base
;; host/window.rkt on the headless host (RALLY_HOST=headless), run in its own process by
;; tests/rally-headless-host-test.rkt: the host services an application uses, with no OS and
;; no racket/gui.
(require rackunit racket/list "../../host/window.rkt" "../../controls/simple.rkt" "../../layout.rkt"
         "../../theme/default.rkt")

(check-eq? (current-host) 'headless)
(define w (open-window (column (text "x")) #:title "headless" #:width 200 #:height 100 #:theme light-theme))

(define (turns n) (for ([_ (in-range n)]) (run-host-step! #:timeout 0.05)))

(test-case "call-soon runs at the host's next turn, not before"
  (define ran? #f)
  (call-soon (lambda () (set! ran? #t)))
  (check-false ran?)
  (turns 1)
  (check-true ran?))

(test-case "call-after runs once after its delay; a cancelled one never runs"
  (define log '())
  (define cancel (call-after 20 (lambda () (set! log (cons 'cancelled log)))))
  (call-after 20 (lambda () (set! log (cons 'after log))))
  (cancel)
  (for ([_ (in-range 20)] #:break (pair? log)) (run-host-step! #:timeout 0.05))
  (turns 2)
  (check-equal? log '(after)))

(test-case "the clipboard is in memory"
  (set-clipboard-text! "copied")
  (check-equal? (clipboard-text) "copied"))

(test-case "choose-file answers from current-file-choice, later, on the host's thread"
  (define got 'none)
  (parameterize ([current-file-choice (lambda (mode title dir name filters multiple?)
                                        (list (format "~a:~a:~a" mode name (caar filters))))])
    (choose-file w 'save (lambda (ps) (set! got ps)) #:name "a.md" #:filters '(("Markdown" ("*.md")))))
  (check-eq? got 'none)
  (for ([_ (in-range 10)] #:break (not (eq? got 'none))) (run-host-step! #:timeout 0.05))
  (check-equal? got '("save:a.md:Markdown"))
  (define cancelled 'none)
  (choose-file #f 'open (lambda (ps) (set! cancelled ps)))
  (for ([_ (in-range 10)] #:break (not (eq? cancelled 'none))) (run-host-step! #:timeout 0.05))
  (check-false cancelled))

(test-case "system-appearance is the backend's, and a following window gets a theme for it"
  (check-eq? (system-appearance) 'light)
  (define asked '())
  (define w2 (open-window (column (text "y")) #:follow-appearance (lambda (m) (set! asked (cons m asked)) light-theme)))
  (check-equal? asked '(light))
  ((headless-control) 'appearance! 'dark)
  (turns 2)
  (check-equal? asked '(dark light))
  (window-close! w2))

(test-case "racket/gui was never loaded"
  (check-false (module-declared? 'racket/gui/base #f)))

(window-close! w)
