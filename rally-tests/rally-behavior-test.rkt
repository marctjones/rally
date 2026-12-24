#lang racket/base
;; The behaviours an element type composes (behavior.rkt, rally #143), in a type of a program's own.
(require rackunit racket/list
         "../rally/private/tree/element-author.rkt" "../rally/private/tree/semantics.rkt" "../rally/private/base/geom.rkt" "../rally/private/runtime/behavior.rkt" "../rally/private/mechanisms/input.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/elements/button.rkt")

(define names '("Amber" "Azure" "Beige" "New Rose" "New Sand" "Teal"))
(define log '())
(define (note! . v) (set! log (cons v log)))
(define (noted) (begin0 (reverse log) (set! log '())))

(define-element palette
  #:properties (properties [chosen #f paint] [axis 'vertical] [wrap? #f] [return? #t] [page #f] [dead '()])
  #:intrinsic (lambda (el) (size 60 60))
  #:focusable? #t
  #:role 'list-box
  #:semantics (lambda (el) (semantics #:role 'list-box))
  #:on-event
  (lambda (el e)
    (define (choose! i) (set-property! el 'chosen i))
    (define (live? i) (not (memv i (property el 'dead))))
    (or (roving-behavior el e #:count 6 #:current (property el 'chosen) #:select! choose! #:axis (property el 'axis)
                         #:wrap? (property el 'wrap?) #:page (property el 'page) #:enabled? live?)
        (type-ahead-behavior el e #:count 6 #:label (lambda (i) (list-ref names i)) #:current (property el 'chosen)
                             #:select! choose! #:enabled? live?)
        (press-behavior el e (lambda () (note! 'press)) #:return? (property el 'return?)))))

(define-element wheel
  #:intrinsic (lambda (el) (size 40 40))
  #:on-event (lambda (el e) (hold-behavior el e (lambda () (note! 'step)) #:delay 300 #:interval 100)))

(define (shown el) (define hl (make-headless el #:theme light-theme)) (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
;; the item after each key
(define (after hl el . keys) (for/list ([k (in-list keys)]) (headless-key! hl k) (property el 'chosen)))

(test-case "an element is pressed by a click, Space and Return, and hears one kind of event"
  (define p (palette)) (define hl (shown p))
  (headless-click! hl 10 10) (headless-key! hl #\space) (headless-key! hl 'enter)
  (check-equal? (noted) '((press) (press) (press)))
  (headless-key! hl 'enter #:mods '(meta))
  (check-equal? (noted) '() "a shortcut is somebody else's")
  (set-property! p 'return? #f)
  (headless-key! hl 'enter)
  (check-equal? (noted) '()))

(test-case "the arrow keys go from item to item, past those that cannot be chosen"
  (define p (palette #:dead '(1 5) #:page 2)) (define hl (shown p))
  (check-equal? (after hl p 'down 'down 'up 'end 'down 'home 'page-down 'page-up) '(0 2 0 4 4 0 3 0))
  (check-equal? (after hl p 'right) '(0) "along its axis only")
  (set-property! p 'wrap? #t)
  (check-equal? (after hl p 'up 'down) '(4 0))
  (headless-key! hl 'down #:mods '(control))
  (check-equal? (property p 'chosen) 0))

(test-case "right to left, Left goes on"
  (define p (palette #:axis 'horizontal #:direction 'rtl)) (define hl (shown p))
  (check-equal? (after hl p 'left 'left 'right) '(0 1 0)))

(test-case "letters go to the item they start, and a word may hold a space"
  (define p (palette)) (define hl (shown p))
  (check-equal? (after hl p #\a) '(0))
  (define q (palette)) (define hq (shown q))
  (check-equal? (after hq q #\n #\e #\w #\space #\s) '(3 3 3 3 4))
  (check-equal? (noted) '() "the space did not press it")
  (define r (palette #:dead '(3 4))) (define hr (shown r))
  (check-equal? (after hr r #\n) '(#f) "an item that cannot be chosen is passed over"))

(test-case "steps from an item, for a program's own keys"
  (check-equal? (roving-step 5 1 2) 3)
  (check-equal? (roving-step 5 1 9) 4)
  (check-equal? (roving-step 5 4 2 #:wrap? #t) 1)
  (check-equal? (roving-step 5 #f -1) 4)
  (check-equal? (roving-step 3 0 1 #:enabled? (lambda (i) #f)) 0)
  (check-false (roving-step 3 #f 1 #:enabled? (lambda (i) #f)))
  (check-false (roving-step 0 #f 1 #:wrap? #t)))

(test-case "a press that is held repeats, and stops with the release or when its element goes"
  (define w (wheel)) (define box (column #:align 'start w)) (define hl (make-headless box #:theme light-theme))
  (define r (headless-root hl))
  (define (wait) (define d (root-next-deadline r)) (when d (headless-tick! hl d)) (and d #t))
  (root-pointer! r 'pointer-move 10 10) (root-pointer! r 'pointer-down 10 10)
  (check-equal? (noted) '((step)) "at once")
  (wait) (wait)
  (check-equal? (length (noted)) 2)
  (root-pointer! r 'pointer-move 300 300) (wait)
  (check-equal? (noted) '() "off the element nothing runs")
  (root-pointer! r 'pointer-move 10 10) (wait)
  (check-equal? (length (noted)) 1)
  (root-pointer! r 'pointer-up 10 10) (wait)
  (check-equal? (noted) '())
  (check-false (wait) "and nothing is left waiting")
  (root-pointer! r 'pointer-down 10 10) (noted)
  (remove-child! box w) (wait)
  (check-equal? (noted) '()))

(test-case "a pinch and the wheel with the shortcut key say how much to zoom by; the plain wheel does not (#384)"
  (define el (palette))
  (define heard '())
  (define (zoom? e) (zoom-behavior el e (lambda (by) (set! heard (cons by heard)))))
  (check-true (zoom? (make-gesture-event 'pinch #:phase 'changed #:scale 1.25)))
  (check-true (zoom? (make-gesture-event 'pinch #:phase 'ended)) "used, and nothing to do")
  (check-equal? heard '(1.25))
  (check-false (zoom? (make-wheel-event #:dy 3)))
  (check-false (zoom? (make-gesture-event 'rotate #:angle 5)))
  (check-true (zoom? (make-wheel-event #:dy (- wheel-notch) #:mods (list (shortcut-mod)))))
  (check-= (car heard) 1.1 1e-9))
