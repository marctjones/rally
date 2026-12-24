#lang racket/base
;; A Rally window that runs a racket/gui program in a process of its own and shows the last line it wrote:
;;   racket rally-demo/moved/old-window.rkt OLD-PROGRAM.rkt
(require compiler/find-exe
         racket/match
         racket/system
         "../../rally/main.rkt")
(provide open-launcher)

;; Starts the program. Each line it writes is put in answer, a signal, from the thread that reads.
(define (start-program! path answer)
  (match-define (list out in _ _ _)
    (process*/ports #f #f (current-error-port) (find-exe) path))
  (close-output-port in)
  (void (thread (lambda ()
                  (for ([line (in-lines out)])
                    (signal-post! answer line))
                  (close-input-port out)))))

(define (open-launcher path)
  (define answer (signal "No answer yet"))
  (open-window (column #:padding 12 #:gap 8
                       (button "Open the old window"
                               #:action (lambda () (start-program! path answer)))
                       (text answer))
               #:title "Launcher" #:width 320 #:height 120))

(module+ main
  (require racket/cmdline)
  (define path (command-line #:args (old-program) old-program))
  (void (open-launcher path))
  (wait-for-windows))
