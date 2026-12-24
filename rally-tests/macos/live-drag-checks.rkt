#lang racket/base
;; Two loops that AppKit runs itself, with real events in its queue: a window's edge is dragged, and a dragging session. Real
;; time and the window server have a part in these and in nothing else, so they are apart: when one fails on a busy Mac, this
;; file is run again alone. With RALLY_NO_TURNS=1 it checks what holds without turns. What cocoa.rkt says holds for this.
(require rackunit racket/list (only-in racket/math exact-round) ffi/unsafe ffi/unsafe/objc
         "../../rally/private/tree/signal.rkt" "../../rally/private/mechanisms/layout.rkt" "../../rally/private/runtime/root.rkt" "../../rally/private/tree/drag.rkt" "../../rally/private/elements/text.rkt" "../../rally/private/theme/default.rkt"
         "../../rally/private/windows/window.rkt" (only-in "../../rally/private/host/native/driver.rkt" native-window-handle)
         "../pixels.rkt" "cocoa.rkt")

(define turns? (not (equal? (getenv "RALLY_NO_TURNS") "1")))   ; whether timers and threads run while AppKit loops
(define in-atomic-mode? (dynamic-require 'ffi/unsafe/atomic 'in-atomic-mode?))
;; Without turns nothing here runs until AppKit's loop is over, so what ends the loop is in the queue before it begins.
(unless turns?
  (test-case "RALLY_NO_TURNS: a window's edge is dragged, and then the content has its last size and the loop goes on"
    (define w2 (open-window (column (text "a")) #:title "Rally live resize" #:width 300 #:height 200 #:theme light-theme))
    (define win2 (nswin-of (native-window-handle w2)))
    (settle)
    (define ticks 0)
    (for ([i 5]) (call-after (* 10 i) (lambda () (set! ticks (add1 ticks)))))
    (post-mouse! win2 1 299 1)
    (for ([i 20]) (post-mouse! win2 6 (+ 299 (* 3 i)) 1))
    (post-mouse! win2 2 356 1)
    (step-until (lambda () (and (= ticks 5) (= (window-width w2) 357) (not (tell #:type _BOOL win2 inLiveResize)))) 5000)
    (settle)
    (check-equal? ticks 5)
    (check-= (root-width (window-root w2)) 357 1)
    (window-close! w2) (settle)))
;; Before #155 this never ended: the loop's timers post the events that end the drag.
;; A drag that goes on until what is counted during it is enough, however slow the machine is (#276), and at most for this long,
;; so that what stands still during the drag fails. A step is (move! i) every ms, at least 20 of them; then (release!).
(define longest-drag 10000)   ; ms
(define (drag-until enough? #:after after #:every ms move! release!)
  (define limit (+ (current-inexact-monotonic-milliseconds) longest-drag))
  (define (step! i)
    (cond [(or (and (>= i 20) (enough?)) (> (current-inexact-monotonic-milliseconds) limit)) (release!)]
          [else (move! (modulo i 20))
                (call-after ms (lambda () (step! (add1 i))))]))
  (call-after after (lambda () (step! 0))))
(when turns?
 (test-case "while a window's edge is dragged, timers and threads run, and the content is drawn at each size (#155)"
  (define painted '())   ; whether each paint of it was in atomic mode
  (define seen (signal 0))
  (define words (text (computed (lambda () (set! painted (cons (in-atomic-mode?) painted)) (format "~a" (signal-ref seen))))))
  (define w2 (open-window (column #:grow 1 words) #:title "Rally live resize" #:width 300 #:height 200 #:theme light-theme))
  (define win2 (nswin-of (native-window-handle w2)))
  (settle)
  (define (live?) (tell #:type _BOOL win2 inLiveResize))
  (define-values (ticks turns widths over?) (values 0 0 '() #f))
  (define other (thread (lambda () (let loop () (sleep 0.01) (when (live?) (set! turns (add1 turns))) (loop)))))
  (define (tick!)
    (when (live?)
      (set! ticks (add1 ticks))
      (signal-set! seen ticks)
      (set! widths (cons (root-width (window-root w2)) widths)))
    (unless over? (call-after 10 tick!)))
  (set! painted '())
  (tick!)
  (post-mouse! win2 1 299 1)
  (define (followed) (remove-duplicates widths))
  (drag-until #:after 60 #:every 15 (lambda () (and (> ticks 10) (> turns 10) (> (length (followed)) 5)))
              (lambda (i) (post-mouse! win2 6 (+ 299 (* 3 i)) 1))
              (lambda () (post-mouse! win2 2 356 1) (set! over? #t)))
  (step-until (lambda () (and over? (not (live?)))) (+ longest-drag 5000))
  (kill-thread other)
  (settle)
  (check-true (> ticks 10) (format "~a timers during the drag" ticks))
  (check-true (> turns 10) (format "~a turns of another thread" turns))
  (check-true (> (length (followed)) 5) (format "the content followed: ~a" (reverse (followed))))
  (check-= (root-width (window-root w2)) 357 1)
  (check-true (and (pair? painted) (not (ormap values painted))) "no signal was computed in atomic mode")
  (window-close! w2) (settle)))

;; AppKit runs a drag from inside its wait for events. The session is begun as the backend does, only with no button
;; held; it ends with the mouse-up posted here. No move is posted while it lasts: AppKit then sees that no button is held,
;; and ends the drag itself within a second, whatever has been counted by then (#276).
(test-case "while AppKit has a drag, timers and threads run, and the driver hears of its end"
  (define w2 (open-window (column (text "from" #:height 40)) #:title "Rally session" #:width 200 #:height 80 #:theme light-theme))
  (define h2 (native-window-handle w2))
  (settle)
  (define win2 (nswin-of h2))
  (define e (tell NSEvent mouseEventWithType: #:type _NSUInteger 6 location: #:type _NSPoint (make-NSPoint 100.0 60.0)
                  modifierFlags: #:type _NSUInteger 0 timestamp: #:type _double (/ (current-inexact-monotonic-milliseconds) 1000.0)
                  windowNumber: #:type _NSInteger (tell #:type _NSInteger win2 windowNumber) context: #f
                  eventNumber: #:type _NSInteger 0 clickCount: #:type _NSInteger 1 pressure: #:type _float 1.0))
  (define-values (ticks turns over?) (values 0 0 #f))
  (define session? (from "backend.rkt" 'session?))
  (define (tick!) (when (session?) (set! ticks (add1 ticks))) (unless over? (call-after 10 tick!)))
  (define other (thread (lambda () (let loop () (sleep 0.01) (when (session?) (set! turns (add1 turns))) (loop)))))
  (tick!)
  (define (post-moves! i) (post-mouse! win2 6 100 (- 60 i)))
  (define (release!) (post-mouse! win2 2 100 40))
  ((from "backend.rkt" 'start-session!) h2 e (drag-data #:text "a") '(copy move) (image-picture (make-image 40 20 #:scale 2)))
  (check-true (session?))
  (cond [turns? (drag-until #:after 100 #:every 20 (lambda () (and (> ticks 15) (> turns 15))) void release!)]
        ;; no timer may run before it is over, so all is in the queue before it begins
        [else (for ([i (in-range 20)]) (post-moves! i)) (release!)])
  (define began (current-inexact-monotonic-milliseconds))
  (step-until (lambda () (not (session?))) (+ longest-drag 5000))
  (define lasted (exact-round (- (current-inexact-monotonic-milliseconds) began)))
  (set! over? #t)
  (kill-thread other)
  (check-false (session?) "it ended")
  (when turns?
    (check-true (> ticks 15) (format "~a timers during the drag, of ~a ms" ticks lasted))
    (check-true (> turns 15) (format "~a turns of another thread, in ~a ms" turns lasted)))
  (window-close! w2) (settle))
