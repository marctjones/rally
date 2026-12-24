#lang racket/base
;; Trackpad gestures (input.rkt's gesture-event) on their way from a host's window through the driver and the root to an
;; element: which one hears them, in whose coordinates, and which windows do not.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/mechanisms/input.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/host/headless.rkt" "../rally/private/host/native/backend.rkt" "../rally/private/host/native/driver.rkt" "../rally/private/host/native/test-backend.rkt")

;; hears: called with the element and each gesture; whether it takes it
(define-element pad
  #:properties (properties [hears (lambda (el e) #t)] [side 40])
  ;; what is in it stands 10 to the right and 5 down
  #:layout (lambda (el c)
             (for ([k (in-list (element-children el))])
               (layout-child! k (constraints 0 +inf.0 0 +inf.0))
               (place-child! k 10 5))
             (size (property el 'side) (property el 'side)))
  #:on-event (lambda (el e) (and (gesture-event? e) ((property el 'hears) el e))))

;; -> a #:hears that keeps the gestures and says took?, and a thunk that gives them, oldest first, and forgets them
(define (ear [took? #t])
  (define heard '())
  (values (lambda (el e) (set! heard (cons e heard)) took?)
          (lambda () (begin0 (reverse heard) (set! heard '())))))
(define (what e) (list (gesture-event-type e) (gesture-event-phase e) (gesture-event-x e) (gesture-event-y e)))
(define (drain! b) (native-host-step! b #:timeout 0) (native-host-step! b #:timeout 0))

(test-case "a gesture on the trackpad reaches the element under the pointer, with all the system said of it"
  (define-values (b ctl) (make-test-backend))
  (define-values (hears heard) (ear))
  (define p (pad #:hears hears))
  (open-native-window b (column #:padding 8 #:align 'start p) #:width 200 #:height 100 #:theme light-theme)
  (define h (car (ctl 'windows)))
  (drain! b)
  (ctl 'post! (make-host-gesture h 'pinch 20 30 #:phase 'began #:scale 1))
  (ctl 'post! (make-host-gesture h 'pinch 20 30 #:phase 'changed #:scale 1.25 #:mods '(shift)))
  (ctl 'post! (make-host-gesture h 'rotate 21 31 #:phase 'changed #:angle -15))
  (ctl 'post! (make-host-gesture h 'swipe 22 32 #:direction 'left))
  (drain! b)
  (define all (heard))
  (check-equal? (map what all) '((pinch began 12 22) (pinch changed 12 22) (rotate changed 13 23) (swipe #f 14 24)))
  (check-equal? (gesture-event-scale (second all)) 1.25)
  (check-equal? (gesture-event-mods (second all)) '(shift))
  (check-equal? (gesture-event-angle (third all)) -15)
  (check-equal? (gesture-event-direction (fourth all)) 'left))

(test-case "a window that waits for its modal one hears no gesture"
  (define-values (b ctl) (make-test-backend))
  (define-values (hears heard) (ear))
  (define nw (open-native-window b (pad #:hears hears) #:width 200 #:height 100 #:theme light-theme))
  (define (pinch!)
    (ctl 'post! (make-host-gesture (native-window-handle nw) 'pinch 20 20 #:scale 2))
    (drain! b)
    (length (heard)))
  (drain! b)
  (define modal (open-native-window b (column) #:width 100 #:height 50 #:owner nw #:modal? #t))
  (check-equal? (pinch!) 0)
  (native-window-close! modal)
  (check-equal? (pinch!) 1))

(test-case "a gesture that an element leaves goes to what holds it, in its own coordinates"
  (define-values (inner-hears inner-heard) (ear #f))
  (define-values (outer-hears outer-heard) (ear))
  (define-values (top-hears top-heard) (ear))
  (define inner (pad #:hears inner-hears #:side 20))
  (define hl (make-headless (pad #:hears top-hears #:side 80 (pad #:hears outer-hears inner)) #:width 80 #:height 80))
  (root-gesture! (headless-root hl) 'pinch 25 15 #:scale 2)
  (check-equal? (map what (inner-heard)) '((pinch #f 5 5)))
  (check-equal? (map what (outer-heard)) '((pinch #f 15 10)))
  (check-equal? (top-heard) '() "the one that took it is the last to hear it"))

(test-case "a gesture on nothing, or on what takes none, is no error"
  (define-values (hears heard) (ear))
  (define hl (make-headless (row (pad #:hears hears) (column #:width 40 #:height 40)) #:width 80 #:height 40))
  (define r (headless-root hl))
  (for ([at (in-list '((60 20) (-5 20) (500 500)))])
    (check-not-exn (lambda () (root-gesture! r 'pinch (first at) (second at) #:scale 2)) (format "~a" at)))
  (check-equal? (heard) '()))
