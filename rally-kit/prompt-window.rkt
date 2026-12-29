#lang racket/base
;; A prompt in a window beside a program that is being written (rally #474): what is typed there is evaluated in the program while it runs, in its
;; module, with its private names, as `rally/live --prompt` does in the terminal (rally/prompt).
;;
;;   racket -l- rally-kit/prompt-window app.rkt argument ...     runs app.rkt as rally/live does, with this window
;;   (open-prompt-window file)       the same window from a program that rally/live runs already; file: the module whose names it sees
;;
;; A picture shows as itself, and ,value shows a value as a tree. An evaluation holds up the windows, this one too, so one that takes longer than
;; `most-seconds` is ended; ,bg has no limit. The window goes with the program's last one.
;;
;; For whoever writes the program: `raco rally-bundle` refuses to pack it. A door's client can read what stands here and type nothing (door-read-only).
(require racket/contract/base racket/path "../rally/main.rkt" "../rally/element.rkt" "../rally/dev.rkt" "../rally/draw.rkt" "../rally/editor.rkt" "../rally/prompt.rkt"
         "console.rkt" "value-view.rkt" "words.rkt")
(provide (contract-out [open-prompt-window (->* (path-string?) (#:seconds (and/c real? positive?)) window?)]))

(define most-seconds 10)

(define (open-prompt-window file #:seconds [seconds most-seconds])
  (define busy? (signal #f))
  (define entries (make-channel))
  (define talk
    (make-transcript #:on-enter (lambda (s) (signal-set! busy? #t) (void (thread (lambda () (channel-put entries s)))))
                     #:complete? (lambda (s) (prompt-whole? p s))))
  (define trees 0)
  (define (look v names power)
    (set! trees (add1 trees))
    (transcript-add! talk (inline-view (inputs stack-type #:key (string->symbol (format "value-~a" trees)) #:width 560 #:height 220
                                               (value-view v #:fields names #:inspector power #:grow 1))))
    (transcript-add! talk "\n"))
  (define p (make-prompt file #:out (transcript-output talk) #:look look #:limit (* 1000 seconds)))
  (define name (path->string (file-name-from-path file)))
  (transcript-add! talk (string-append (kit-word 'prompt-says name) "\n") #:style 'secondary)
  ;; one entry after the other, on a thread that may wait for the windows
  (define reader
    (thread (lambda ()
              (let loop ()
                (prompt-enter! p (channel-get entries))
                (signal-post! busy? #f)
                (loop)))))
  (define w
    (open-window #:title (kit-word 'prompt-of name) #:width 680 #:height 420 #:menu-bar? #f
      (door-read-only
       (column #:align 'stretch
               (console talk #:key 'prompt #:grow 1)
               (row #:gap 8 #:padding 6 #:align 'center
                    (text (kit-word 'evaluating) #:grow 1 #:visible? busy? #:live 'polite)
                    (button (kit-word 'clear) #:action (lambda () (transcript-clear! talk))))))))
  (prompt-own-window! p w)
  (thread (lambda ()
            (sync w (last-one-closed p))
            (kill-thread reader)
            (call-soon (lambda () (unless (window-closed? w) (window-close! w))))))
  w)

;; An event that is ready once the program had windows and has none left
(define (last-one-closed p)
  (define over (make-semaphore 0))
  (thread (lambda ()
            (let loop ([before? #f])
              (define open (call-now (lambda () (prompt-windows p))))
              (cond [(pair? open) (apply sync open) (loop #t)]
                    [before? (semaphore-post over)]
                    [else (sleep 0.5) (loop #f)]))))
  over)

(module+ main
  (require racket/cmdline)
  (define dirs '())
  (define-values (file arguments)
    (command-line #:program "rally-kit/prompt-window"
                  #:multi ["--under" dir "Reload the files under this directory too" (set! dirs (cons dir dirs))]
                  #:args (file . argument) (values (path->complete-path file) argument)))
  (define-values (folder _name _dir?) (split-path file))
  ;; at the first turn, after the program's own windows
  (run-live file #:under (cons folder dirs) #:arguments arguments #:loaded (lambda () (call-soon (lambda () (open-prompt-window file))))))
