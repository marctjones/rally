#lang racket/base
;; What every host backend must do, as checks any backend can be given (rally #118). The contract on
;; `backend` (host/native/backend.rkt) states the types; this states the behaviour the driver relies on.
;; rally-host-contract-test.rkt runs it on the test backend everywhere, and each OS's checks run it on
;; its own backend in the process that has a window system.
;;
;;   (check-host-contract b #:clipboard? c?)   opens and closes one window of b. c?: also writes the
;;                                             clipboard, which on a person's machine is theirs
(require rackunit racket/class racket/draw "../geom.rkt" "../system-look.rkt" "../host/native/backend.rkt" "../accessibility-bridge.rkt")
(provide check-host-contract)

(define (check-host-contract b #:clipboard? [clipboard? #f])
  (define label (symbol->string (backend-name b)))
  ((backend-start! b))
  ;; events until one satisfies wanted?, for at most two seconds; every one seen, oldest first
  (define (pump-until wanted?)
    (let loop ([seen '()] [left 100])
      (sync/timeout 0.02 ((backend-event-evt b)))
      (define es (append seen ((backend-pump! b))))
      (if (or (ormap wanted? es) (zero? left)) es (loop es (sub1 left)))))
  (define h ((backend-open-window b) "Contract" 200 120))
  (define (frame? e) (and (host-frame? e) (eq? (host-frame-window e) h)))

  (test-case (string-append label ": a window has a size and a scale from the start")
    (define-values (w ht) ((backend-window-size b) h))
    (check-true (and (positive? w) (positive? ht)))
    (check-true (positive? ((backend-window-scale b) h))))

  (test-case (string-append label ": each frame asked for is answered with one frame event")
    (pump-until (lambda (e) #f))                          ; what opening the window queued
    ((backend-window-request-frame! b) h)
    (check-equal? (length (filter frame? (pump-until frame?))) 1)
    (check-equal? (length (filter frame? ((backend-pump! b)))) 0 "and with no more")
    ((backend-window-request-frame! b) h)
    (check-equal? (length (filter frame? (pump-until frame?))) 1 "the next request is answered too"))

  (test-case (string-append label ": it shows a bitmap at the window's scale, whole or in part, again and again")
    (define-values (w ht) ((backend-window-size b) h))
    (define (whole v) (inexact->exact (ceiling v)))
    (define bm (make-bitmap (whole w) (whole ht) #f #:backing-scale ((backend-window-scale b) h)))
    (define all (rect 0 0 (whole w) (whole ht)))
    (for ([damage (in-list (list (list all) (list (rect 5 5 10 10) (rect 50 50 4 4)) '() (list (rect -5 -5 5000 5000))))])
      ((backend-window-present! b) h bm damage))
    (check-true #t))

  (test-case (string-append label ": the input method, title and menu bar take every value the driver sends")
    ((backend-window-set-input-enabled! b) h #t)
    ((backend-window-set-input-rect! b) h (rect 10 10 1 16))
    ((backend-window-set-input-rect! b) h #f)
    ((backend-window-set-input-enabled! b) h #f)
    ((backend-window-set-title! b) h "Héllo ✓")
    ((backend-window-set-menu-bar! b) h #f)
    (for ([shape '(text pointer col-resize row-resize crosshair grab grabbing not-allowed default)])
      ((backend-window-set-cursor! b) h shape))
    (check-true #t))

  (test-case (string-append label ": the desktop is described")
    (check-pred system-look? ((backend-appearance b)))
    (check-true (pair? ((backend-screens b)))))

  (when clipboard?
    (test-case (string-append label ": the clipboard gives back what it was given")
      ((backend-set-clipboard-text! b) "naïve ✓\nline two")
      (check-equal? ((backend-clipboard-text b)) "naïve ✓\nline two"))

    (test-case (string-append label ": the clipboard answers a request that does not wait")
      (define got 'nothing-yet)
      ((backend-request-clipboard-text! b) (lambda (s) (set! got s)))
      (for ([_ (in-range 100)] #:when (eq? got 'nothing-yet))
        (sync/timeout 0.02 ((backend-event-evt b)))
        ((backend-pump! b)))
      (check-equal? got "naïve ✓\nline two")))

  (test-case (string-append label ": closing, even with a frame asked for, is quiet and final")
    ((backend-window-request-frame! b) h)
    ((backend-window-close! b) h)
    ((backend-window-close! b) h)
    (pump-until (lambda (e) #f))
    (check-equal? ((backend-pump! b)) '())))
