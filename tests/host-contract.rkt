#lang racket/base
;; What every host backend must do, as checks any backend can be given (rally #118). The contract on
;; `backend` (host/native/backend.rkt) states the types; this states the behaviour the driver relies on.
;; rally-host-contract-test.rkt runs it on the test backend everywhere, and each OS's checks run it on
;; its own backend in the process that has a window system.
;;
;;   (check-host-contract b #:clipboard? c? #:maximizes? m?)   opens and closes windows of b. c?: also writes the
;;                                             clipboard, which on a person's machine is theirs. m?: whether
;;                                             a window can be maximized: not on X11 with no window manager
(require rackunit racket/class racket/draw "../geom.rkt" "../host/native/backend.rkt" "../host/native/placement.rkt" "../accessibility-bridge.rkt")
(provide check-host-contract)

(define (check-host-contract b #:clipboard? [clipboard? #f] #:maximizes? [maximizes? #t])
  (define label (symbol->string (backend-name b)))
  ((backend-start! b))
  ;; events until one satisfies wanted?, for at most two seconds; every one seen, oldest first
  (define (pump-until wanted?)
    (let loop ([seen '()] [left 100])
      (sync/timeout 0.02 ((backend-event-evt b)))
      (define es (append seen ((backend-pump! b))))
      (if (or (ormap wanted? es) (zero? left)) es (loop es (sub1 left)))))
  (define open (make-keyword-procedure
                (lambda (names values . rest) ((backend-open-window b) (keyword-apply make-window-options names values rest)))))
  (define (close! w) ((backend-window-close! b) w))
  (define h (open "Contract" 200 120))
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
    (check-not-false (memq ((backend-appearance b)) '(light dark)))
    (check-true (pair? ((backend-screens b))))
    (for ([s (in-list ((backend-screens b)))])
      (define work (host-screen-work s))
      (check-true (and (<= 0 (rect-x work)) (<= (+ (rect-x work) (rect-w work)) (host-screen-w s))
                       (<= 0 (rect-y work)) (<= (+ (rect-y work) (rect-h work)) (host-screen-h s)))
                  "the work area is inside its display")))

  ;; ---- where windows are (rally #252). What a system does not say of a place is #f
  (define (settled w) (pump-until (lambda (e) #f)) ((backend-window-placement b) w))
  (define (near? a b) (or (not a) (not b) (<= (abs (- a b)) 1)))
  (define (same-place? p q)
    (and (near? (placement-x p) (placement-x q)) (near? (placement-y p) (placement-y q))
         (near? (placement-width p) (placement-width q)) (near? (placement-height p) (placement-height q))
         (eq? (placement-state p) (placement-state q))))
  (define (open-at p)
    (open "Again" (placement-width p) (placement-height p) #:x (placement-x p) #:y (placement-y p) #:screen 0
          #:maximized? (eq? (placement-state p) 'maximized)))
  (define main (car ((backend-screens b))))
  (define work (host-screen-work main))
  ;; well inside: macOS's Stage Manager keeps the left of the display for itself, and moves what opens there
  (define-values (x y) (values (+ (rect-x work) (floor (/ (rect-w work) 3))) (+ (rect-y work) 70)))

  (test-case (string-append label ": a window opens where it is told to, and says so")
    (define w (open "Placed" 300 200 #:x x #:y y))
    (define p (settled w))
    (check-true (same-place? p (placement (placement-screen p) x y 300 200 'normal)) (format "~s" p))
    (check-equal? (list (rect-w (placement-screen p)) (rect-h (placement-screen p))) (list (host-screen-w main) (host-screen-h main)))
    (define-values (cw ch) ((backend-window-size b) w))
    (check-true (and (near? cw 300) (near? ch 200)) (format "its content: ~a x ~a" cw ch))
    (close! w)
    (define again (open-at p))
    (check-true (same-place? (settled again) p) "and there again")
    (close! again))

  (test-case (string-append label ": one that would be outside its display, or is too large for it, is brought in")
    (for ([place (in-list '((-5000 -5000 300 200) (9000 9000 300 200) (0 0 20000 20000)))])
      (define w (open "Outside" (caddr place) (cadddr place) #:x (car place) #:y (cadr place)))
      (define p (settled w))
      (when (placement-x p)
        (check-true (and (>= (placement-x p) (- (rect-x work) 1)) (>= (placement-y p) (- (rect-y work) 1))
                         (<= (+ (placement-x p) (placement-width p)) (+ (rect-x work) (rect-w work) 1))
                         (<= (+ (placement-y p) (placement-height p)) (+ (rect-y work) (rect-h work) 1)))
                    (format "~s in ~s" p work)))
      (close! w)))

  (when maximizes? (test-case (string-append label ": a maximized window keeps the place it goes back to")
    (define w (open "Maximized" 300 200 #:x x #:y y #:maximized? #t))
    ;; Windows shows a window with its first frame
    (define-values (sw sh) ((backend-window-size b) w))
    ((backend-window-present! b) w (make-bitmap (inexact->exact (ceiling sw)) (inexact->exact (ceiling sh)) #f
                                                #:backing-scale ((backend-window-scale b) w))
                                 (list (rect 0 0 sw sh)))
    (define p (settled w))
    (check-equal? (placement-state p) 'maximized)
    (check-true (and (near? (placement-width p) 300) (near? (placement-height p) 200)) (format "~s" p))
    (define-values (cw ch) ((backend-window-size b) w))
    (check-true (> cw 300) "it is larger meanwhile")
    (close! w)))

  (test-case (string-append label ": limits, an owner and an icon are taken, and a window comes to the front")
    (define fixed (open "Fixed" 200 120 #:resizable? #f))
    (define least (open "Least" 200 120 #:min-width 150 #:min-height 100))
    (define owned (open "Owned" 100 80 #:owner h #:icon (make-bitmap 32 32)))
    (define modal (open "Modal" 100 80 #:owner h #:modal? #t))
    (define nested (open "Nested" 100 80 #:owner modal #:modal? #t))
    (for ([w (in-list (list fixed least owned modal nested))])
      ((backend-window-to-front! b) w)
      (settled w))
    (define-values (fw fh) ((backend-window-size b) fixed))
    (check-true (and (near? fw 200) (near? fh 120)))
    (for-each close! (list nested modal owned least fixed)))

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
