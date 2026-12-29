#lang racket/base
;; A kitchen timer that goes on when its window is closed: what a program has outside its windows (rally/scribblings/services.scrbl).
;; The tray icon has its commands, the Dock or taskbar icon shows how far it is, a notification says when the time is up, with a
;; button that starts it again, and a global shortcut brings the window back.
;;
;;   racket rally-demo/apps/timer.rkt
;;
;; Where the desktop has no tray, closing the window ends the program. macOS shows notifications only for a program in a bundle, so there
;; the window comes to the front instead.
(module configure-runtime racket/base (require "../../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base "../../rally/main.rkt" "../../rally/system.rkt")
(provide (contract-out
          [open-timer (-> any/c)]                                ; its window, which is there once
          [start-timer! (->* () ((and/c real? positive?)) any)]  ; in minutes; without them as long as the last time
          [stop-timer! (-> any)]
          [show-everywhere! (-> any)]                            ; the tray icon and the global shortcut
          [again action?]))

;; ---- the time ------------------------------------------------------------------------------------------

(define total (signal 300))       ; seconds
(define left (signal #f))         ; seconds, or #f while it stands still
(define running? (signal-map (lambda (l) (and l #t)) left))
(define stop-ticking! void)

(define (start-timer! [minutes (/ (signal-peek total) 60)])
  (stop-ticking!)
  (signal-set! total (* 60 minutes))
  (define end (+ (current-inexact-monotonic-milliseconds) (* 60000 minutes)))
  (let tick! ()
    (define ms (- end (current-inexact-monotonic-milliseconds)))
    (cond
      [(positive? ms)
       (signal-set! left (inexact->exact (ceiling (/ ms 1000))))
       (set-app-progress! (- 1 (min 1 (/ ms (* 60000 minutes)))))
       (set! stop-ticking! (call-after (min 1000 ms) tick!))]
      [else (stop-timer!) (time-is-up!)])))
(define (stop-timer!)
  (stop-ticking!)
  (set! stop-ticking! void)
  (signal-set! left #f)
  (set-app-progress! #f))

(define (time-text s)
  (define-values (minutes seconds) (quotient/remainder (inexact->exact (ceiling s)) 60))
  (format "~a:~a~a" minutes (if (< seconds 10) "0" "") seconds))

;; ---- its commands ----------------------------------------------------------------------------------------

(define again (action 'again "Start Again" #:icon 'arrow-clockwise #:run start-timer!))
(define stop (action 'stop "Stop" #:icon 'stop #:enabled? running? #:run stop-timer!))
(define show (action 'show "Show Timer" #:run (lambda () (open-timer))))
(define quit (action 'quit "Quit" #:run quit-application!))
(define starts
  (for/list ([minutes (in-list '(1 5 25))])
    (action 'start (if (= minutes 1) "1 Minute" (format "~a Minutes" minutes)) #:run (lambda () (start-timer! minutes)))))

(define (time-is-up!)
  ;; an id, so that one that nobody clicked is replaced and they do not pile up
  (unless (notify! (notification "Time is up" #:body (format "~a have passed." (time-text (signal-peek total)))
                                 #:action show #:actions (list again) #:id 'time-is-up))
    (open-timer)))

(define tray? #f)
(define (show-everywhere!)
  (set! tray? (set-tray! (tray #:icon 'clock #:title "Timer" #:menu (list show menu-separator starts stop menu-separator quit))))
  (set-global-key! '(meta alt #\t) show))

;; ---- the window ------------------------------------------------------------------------------------------

(define window #f)
(define (open-timer)
  (cond
    [window (window-to-front! window)]
    [else
     (set! window
           (open-window #:title "Timer" #:width 340 #:height 200 #:resizable? #f
                        #:on-close (lambda () (set! window #f) (unless tray? (quit-application!)))
                        (column #:padding 16 #:gap 12
                                (text (signal-map (lambda (l) (if l (string-append (time-text l) " left") "Not running")) left) #:style-class 'heading)
                                (progress #:name "Time passed" #:value (computed (lambda ()
                                                                                    (define l (signal-ref left))
                                                                                    (if l (- 1 (/ l (max l (signal-ref total)))) 0))))
                                (apply row #:gap 8 (for/list ([a (in-list starts)]) (button (action-title a) #:action a)))
                                (row #:gap 8 (button "Start again" #:action again) (button "Stop" #:action stop)))))])
  window)

(module+ main
  (void (run-application #:id "org.rally.timer" #:name "Rally Timer" #:stay? #t
                         (lambda (files)
                           (unless tray? (show-everywhere!))
                           (open-timer)))))
