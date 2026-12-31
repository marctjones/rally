#lang racket/base
;; What the pointer, a pen, fingers on a touch screen and a touchpad do over a widget, as the window's events (layer 3,
;; Linux only; rally #383).
;;
;;   (hear-pointer! gw area click cb post! offset press!)
;;       area: the drawing area of the window gw or of a popup of it; click: the GtkGestureClick to use
;;       cb: (cb proc type), a C function that lives as long as area; offset: (-> (values x y)), where area is in the
;;       window's content; press!: called before a press is told
;;   (mods-of state)      a GdkModifierType as Rally's modifiers
;;
;; A mouse and a pen come through GTK's click and motion controllers, which count clicks; a pen says its pressure too.
;; GTK's motion controller hears no fingers, and its click gesture only the first, so fingers and the touchpad's gestures
;; are taken from GDK's own events, before any other controller has them. A drag begun with a finger is therefore Rally's own
;; and is not handed to the system.
;;
;; A touchpad tells when the fingers are lifted, and how fast they went; that the scroll runs on is for the toolkit to do,
;; so it is done here, as macOS does it for its programs: 'momentum events, slowing as in GTK's own scrolled window.
(require (rename-in racket/contract/base [-> c:->]) racket/math ffi/unsafe
         "ffi.rkt" "../native/backend.rkt" "../native/event-clock.rkt" "../native/callback.rkt" (only-in "../../mechanisms/input.rkt" wheel-step wheel-notch))
(provide (contract-out
          [hear-pointer! (c:-> any/c any/c any/c (c:-> procedure? callback-type? any/c) (c:-> any/c any) (c:-> (values real? real?)) (c:-> any) any)]
          [mods-of (c:-> exact-nonnegative-integer? list?)]))

(define-gtk gtk_event_controller_legacy_new (_fun -> _pointer))
(define-gtk gdk_event_get_event_type (_fun _pointer -> _int))
(define-gtk gdk_event_get_device (_fun _pointer -> _pointer))
(define-gtk gdk_event_get_device_tool (_fun _pointer -> _pointer))
(define-gtk gdk_device_get_source (_fun _pointer -> _int))
(define-gtk gdk_event_get_time (_fun _pointer -> _uint32))
(define-gtk gdk_event_get_modifier_state (_fun _pointer -> _uint))
(define-gtk gdk_event_get_event_sequence (_fun _pointer -> _intptr))   ; only told apart, never followed
(define-gtk gdk_event_get_position
  (_fun _pointer (x : (_ptr o _double atomic-interior)) (y : (_ptr o _double atomic-interior)) -> (ok? : _gboolean) -> (values ok? x y)))
(define-gtk gdk_event_get_axis (_fun _pointer _int (v : (_ptr o _double atomic-interior)) -> (ok? : _gboolean) -> (and ok? v)))
(define-gtk gdk_touchpad_event_get_gesture_phase (_fun _pointer -> _int))
(define-gtk gdk_touchpad_event_get_deltas
  (_fun _pointer (x : (_ptr o _double atomic-interior)) (y : (_ptr o _double atomic-interior)) -> _void -> (values x y)))
(define-gtk gdk_touchpad_event_get_pinch_scale (_fun _pointer -> _double))
(define-gtk gdk_touchpad_event_get_pinch_angle_delta (_fun _pointer -> _double))   ; radians, clockwise
;; one C function serves every scroll that runs on; its data is the scroll's number
(define-gtk gtk_widget_add_tick_callback/number (_fun _pointer _fpointer _intptr _pointer -> _uint)
  #:c-id gtk_widget_add_tick_callback)

(define GDK_TOUCH_BEGIN 17) (define GDK_TOUCH_UPDATE 18) (define GDK_TOUCH_END 19) (define GDK_TOUCH_CANCEL 20)
(define GDK_TOUCHPAD_SWIPE 21) (define GDK_TOUCHPAD_PINCH 22)
(define GDK_SOURCE_PEN 1)
(define GDK_AXIS_PRESSURE 5)
(define GTK_EVENT_CONTROLLER_SCROLL_KINETIC 8)

(define void-type (callback-type (_fun _pointer _pointer -> _void) (void)))
(define xy-type (callback-type (_fun _pointer _double _double _pointer -> _void) (void)))
(define scroll-type (callback-type (_fun _pointer _double _double _pointer -> _gboolean) #f))
(define click-type (callback-type (_fun _pointer _int _double _double _pointer -> _void) (void)))
(define event-type (callback-type (_fun _pointer _pointer _pointer -> _gboolean) #f))
(define tick-type (callback-type (_fun _pointer _pointer _intptr -> _gboolean) #f))

(define (mods-of state)
  (append (if (positive? (bitwise-and state GDK_SHIFT_MASK)) '(shift) '())
          (if (positive? (bitwise-and state GDK_CONTROL_MASK)) '(control) '())
          (if (positive? (bitwise-and state GDK_ALT_MASK)) '(alt) '())
          (if (positive? (bitwise-and state (bitwise-ior GDK_SUPER_MASK GDK_META_MASK))) '(meta) '())))

;; What is heard of one drawing area, as every device shares it: hear-pointer!'s arguments; x, y: where the pointer was last, in the window's
;; content; coasting: the number of the scroll that runs on, or #f.
(struct hearing (gw area cb post! offset press! [x #:mutable] [y #:mutable] [coasting #:mutable]))

(define (hear-pointer! gw area click cb post! offset press!)
  (define h (hearing gw area cb post! offset press! 0 0 #f))
  (hear-mouse! h click)
  (hear-scroll! h)
  (hear-raw! h))

(define (connect! h obj signal type proc) (g_signal_connect_data obj signal ((hearing-cb h) proc type) #f #f 0))
(define (tell! h event) ((hearing-post! h) event))
;; A place in area as one of the window's content, which is where the pointer is now.
(define (at h x y)
  (define-values (dx dy) ((hearing-offset h)))
  (set-hearing-x! h (+ x dx)) (set-hearing-y! h (+ y dy))
  (values (hearing-x h) (hearing-y h)))
(define (mods c) (mods-of (gtk_event_controller_get_current_event_state c)))

;; ---- the mouse and pens ---------------------------------------------------------------------------------

(define (hear-mouse! h click)
  (define area (hearing-area h))
  (define (move c x y data) (tell-mouse! h c 'pointer-move x y))
  (define motion (gtk_event_controller_motion_new))
  (connect! h motion "enter" xy-type move)
  (connect! h motion "motion" xy-type move)
  (connect! h motion "leave" void-type (lambda (c data) (tell! h (make-host-pointer (hearing-gw h) 'pointer-leave 0 0))))
  (gtk_widget_add_controller area motion)
  (gtk_gesture_single_set_button click 0)
  (connect! h click "pressed" click-type
            (lambda (g n x y data)
              (stop-coasting! h)
              ((hearing-press! h))
              (tell-mouse! h g 'pointer-down x y #:button (button-of g) #:clicks n)))
  (connect! h click "released" click-type
            (lambda (g n x y data) (tell-mouse! h g 'pointer-up x y #:button (button-of g) #:clicks n)))
  (gtk_widget_add_controller area click))
(define (tell-mouse! h c type x0 y0 #:button [button #f] #:clicks [clicks 1])
  (define-values (x y) (at h x0 y0))
  (define e (gtk_event_controller_get_current_event c))
  (define pen? (and e (pen-event? e)))
  (tell! h (make-host-pointer (hearing-gw h) type x y #:button button #:clicks clicks #:mods (mods c)
                              #:device (if pen? 'pen 'mouse) #:pressure (and pen? (pressure-of e)) #:time (time-of e))))
;; GDK's time of an event, or now where there is none
(define gdk-clock (make-event-clock #:wraps-at (expt 2 32)))
(define (time-of e)
  (define t (if e (gdk_event_get_time e) 0))
  (if (zero? t) (current-inexact-milliseconds) (event-clock-time! gdk-clock t)))
(define (button-of g) (case (gtk_gesture_single_get_current_button g) [(1) 'left] [(2) 'middle] [(3) 'right] [else 'left]))

(define (pen-event? e)
  (define device (gdk_event_get_device e))
  (or (and (gdk_event_get_device_tool e) #t) (and device (= (gdk_device_get_source device) GDK_SOURCE_PEN))))
(define (pressure-of e)
  (define v (gdk_event_get_axis e GDK_AXIS_PRESSURE))
  (and v (max 0.0 (min 1.0 v))))

;; ---- scrolling ------------------------------------------------------------------------------------------

;; A wheel's deltas are notches, a touchpad's are pixels (GTK 4.8 and later say which), and have phases.
(define (hear-scroll! h)
  (define scroll (gtk_event_controller_scroll_new (bitwise-ior GTK_EVENT_CONTROLLER_SCROLL_BOTH_AXES GTK_EVENT_CONTROLLER_SCROLL_KINETIC)))
  (define scrolling? #f)      ; fingers scroll
  (define ended? #f)          ; the scroll that has just ended was one of fingers
  ;; fingers that only rest on the touchpad begin a scroll too, for GTK: they stop one that runs on
  (connect! h scroll "scroll-begin" void-type (lambda (c data) (stop-coasting! h)))
  (connect! h scroll "scroll" scroll-type
            (lambda (c dx dy data)
              (stop-coasting! h)
              (cond
                [(and gtk_event_controller_scroll_get_unit
                      (= (gtk_event_controller_scroll_get_unit c) GDK_SCROLL_UNIT_SURFACE))
                 (define phase (if scrolling? 'changed 'began))
                 (set! scrolling? #t)
                 (tell-wheel! h phase (/ dx wheel-step) (/ dy wheel-step) (mods c))]
                [else (tell-wheel! h #f (* dx wheel-notch) (* dy wheel-notch) (mods c))])
              #t))
  (connect! h scroll "scroll-end" void-type
            (lambda (c data)
              (set! ended? scrolling?)
              (when scrolling? (set! scrolling? #f) (tell-wheel! h 'ended))))
  ;; pixels in a second: GTK's manual says a millisecond, its code divides by seconds, and its scrolled window reads it so
  (connect! h scroll "decelerate" xy-type
            (lambda (c vx vy data)
              (when (and ended? (> (speed vx vy) least-to-coast)) (run-on! h vx vy))
              (set! ended? #f)))
  (gtk_widget_add_controller (hearing-area h) scroll))
(define (tell-wheel! h phase [dx 0] [dy 0] [held '()])
  (tell! h (make-host-wheel (hearing-gw h) (hearing-x h) (hearing-y h) #:dx dx #:dy dy #:mods held #:phase phase)))
(define (run-on! h vx vy)
  (set-hearing-coasting!
   h (start-coasting! (hearing-area h) vx vy
                      (lambda (dx dy) (tell-wheel! h 'momentum (/ dx wheel-step) (/ dy wheel-step)))
                      (lambda () (set-hearing-coasting! h #f) (tell-wheel! h 'momentum-ended)))))
(define (stop-coasting! h)
  (when (hearing-coasting h)
    (hash-remove! coasts (hearing-coasting h))
    (set-hearing-coasting! h #f)
    (tell-wheel! h 'momentum-ended)))

;; ---- GDK's own events: fingers and the touchpad's gestures ----------------------------------------------

(define (hear-raw! h)
  (define raw (gtk_event_controller_legacy_new))
  (define touches (touch (make-hasheqv) #f))
  (define fingers-of-pad (pad 1.0 0.0 0.0))
  (gtk_event_controller_set_propagation_phase raw GTK_PHASE_CAPTURE)
  (connect! h raw "event" event-type
            (lambda (c e data)
              (define type (gdk_event_get_event_type e))
              (cond [(<= GDK_TOUCH_BEGIN type GDK_TOUCH_CANCEL) (touched! h touches e type) #t]
                    [(= type GDK_TOUCHPAD_PINCH) (pinched! h fingers-of-pad e) #t]
                    [(= type GDK_TOUCHPAD_SWIPE) (swiped! h fingers-of-pad e) #t]
                    [else #f])))
  (gtk_widget_add_controller (hearing-area h) raw))
;; Where a raw event is, in area's coordinates; it is told in its surface's, which has a shadow round the widget.
(define (event-place h e)
  (define-values (ok? sx sy) (gdk_event_get_position e))
  (define native (gtk_widget_get_native (hearing-area h)))
  (define-values (tx ty) (gtk_native_get_surface_transform native))
  (define-values (left top) (gtk_widget_compute_point (hearing-area h) native))
  (if ok? (at h (- sx tx left) (- sy ty top)) (values (hearing-x h) (hearing-y h))))

;; ---- fingers on a touch screen ----

;; fingers: GDK's sequence -> the finger's number, the lowest that is free while it is down. tap: the last press of finger 0,
;; (vector time x y clicks), or #f.
(struct touch (fingers [tap #:mutable]))
(define double-tap-time 400)    ; ms, GTK's own default
(define double-tap-reach 24)    ; points: a finger lands less exactly than a mouse

(define (touched! h t e type)
  (define sequence (gdk_event_get_event_sequence e))
  (define id (hash-ref (touch-fingers t) sequence #f))
  (define tap (touch-tap t))
  (cond
    [(= type GDK_TOUCH_BEGIN)
     (define down (hash-values (touch-fingers t)))
     (define new (let loop ([n 0]) (if (memv n down) (loop (add1 n)) n)))
     (hash-set! (touch-fingers t) sequence new)
     (stop-coasting! h)
     ((hearing-press! h))
     (define-values (x y) (event-place h e))
     (tell-finger! h e 'pointer-down new x y (if (zero? new) (clicks-at! t (gdk_event_get_time e) x y) 1))]
    [(not id) (void)]
    [(= type GDK_TOUCH_UPDATE) (define-values (x y) (event-place h e)) (tell-finger! h e 'pointer-move id x y 1)]
    [(= type GDK_TOUCH_END)
     (define-values (x y) (event-place h e))
     (lifted! h t e sequence id x y (if (and tap (zero? id)) (vector-ref tap 3) 1))]
    ;; the system took it for a gesture of its own
    [else (set-touch-tap! t #f) (lifted! h t e sequence id 0 0 1 #:type 'pointer-cancel)]))
(define (lifted! h t e sequence id x y clicks #:type [type 'pointer-up])
  (hash-remove! (touch-fingers t) sequence)
  (tell-finger! h e type id x y clicks)
  ;; a finger that is gone is over nothing
  (when (zero? (hash-count (touch-fingers t))) (tell! h (make-host-pointer (hearing-gw h) 'pointer-leave 0 0 #:device 'touch))))
(define (tell-finger! h e type id x y clicks)
  (tell! h (make-host-pointer (hearing-gw h) type x y #:button (if (eq? type 'pointer-move) #f 'left) #:clicks clicks
                              #:mods (mods-of (gdk_event_get_modifier_state e)) #:device 'touch #:id id #:pressure (pressure-of e)
                              #:time (time-of e))))
;; Finger 0 is pressed: how many presses in a row this one makes.
(define (clicks-at! t time x y)
  (define tap (touch-tap t))
  (define n (if (and tap (<= 0 (- time (vector-ref tap 0)) double-tap-time)
                     (<= (speed (- x (vector-ref tap 1)) (- y (vector-ref tap 2))) double-tap-reach))
                (add1 (vector-ref tap 3))
                1))
  (set-touch-tap! t (vector time x y n))
  n)

;; ---- the touchpad's gestures ----

;; scale: a pinch's so far. gone-x, gone-y: how far a swipe's fingers went.
(struct pad (scale gone-x gone-y) #:mutable)
(define least-scale 0.01)       ; a scale is never 0 or less
(define least-swipe 40)         ; points

(define (pinched! h p e)
  (define-values (x y) (event-place h e))
  (define phase (case (gdk_touchpad_event_get_gesture_phase e) [(0) 'began] [(1) 'changed] [else 'ended]))
  (when (eq? phase 'began) (set-pad-scale! p 1.0))
  ;; only an update has something new: GDK says the scale since the beginning, and Rally since the event before
  (define now (if (eq? phase 'changed) (max least-scale (gdk_touchpad_event_get_pinch_scale e)) (pad-scale p)))
  (define angle (if (eq? phase 'changed) (radians->degrees (gdk_touchpad_event_get_pinch_angle_delta e)) 0))
  (tell-gesture! h e 'pinch x y #:phase phase #:scale (/ now (pad-scale p)))
  (tell-gesture! h e 'rotate x y #:phase phase #:angle angle)
  (set-pad-scale! p now))
(define (swiped! h p e)
  (case (gdk_touchpad_event_get_gesture_phase e)
    [(0) (set-pad-gone-x! p 0.0) (set-pad-gone-y! p 0.0)]
    [(1) (define-values (dx dy) (gdk_touchpad_event_get_deltas e))
         (set-pad-gone-x! p (+ (pad-gone-x p) dx)) (set-pad-gone-y! p (+ (pad-gone-y p) dy))]
    [(2) (define-values (gone-x gone-y) (values (pad-gone-x p) (pad-gone-y p)))
         (when (> (speed gone-x gone-y) least-swipe)
           (define-values (x y) (event-place h e))
           (tell-gesture! h e 'swipe x y #:direction (if (> (abs gone-x) (abs gone-y))
                                                         (if (positive? gone-x) 'right 'left)
                                                         (if (positive? gone-y) 'down 'up))))]
    [else (void)]))   ; given up
(define (tell-gesture! h e type x y #:phase [phase #f] #:scale [by 1] #:angle [angle 0] #:direction [direction #f])
  (tell! h (make-host-gesture (hearing-gw h) type x y #:phase phase #:scale by #:angle angle #:direction direction
                              #:mods (mods-of (gdk_event_get_modifier_state e)) #:time (time-of e))))

;; ---- a scroll that runs on ------------------------------------------------------------------------------
(define friction 4.0)           ; as GtkScrolledWindow slows
(define least-to-coast 50)      ; pixels in a second
(define least-coasting 10)
(define (speed x y) (sqrt (+ (* x x) (* y y))))

;; began: ms; vx vy: pixels in a second; at: how far it has come, (cons x y); moved!, ended!: what to tell
(struct coast (began vx vy [at #:mutable] moved! ended!))
(define coasts (make-hasheqv))
(define coast-count 0)
(define coast-tick
  (foreign-callback
   (lambda (area clock n)
     (define c (hash-ref coasts n #f))
     (cond
       [c
        (define t (/ (- (current-inexact-monotonic-milliseconds) (coast-began c)) 1000))
        (define left (exp (- (* friction t))))
        (define (place v) (* (/ v friction) (- 1 left)))
        (define-values (x y) (values (place (coast-vx c)) (place (coast-vy c))))
        ((coast-moved! c) (- x (car (coast-at c))) (- y (cdr (coast-at c))))
        (set-coast-at! c (cons x y))
        (define going? (> (* left (speed (coast-vx c) (coast-vy c))) least-coasting))
        (unless going? (hash-remove! coasts n) ((coast-ended! c)))
        going?]
       [else #f]))
   tick-type))
(define (start-coasting! area vx vy moved! ended!)
  (set! coast-count (add1 coast-count))
  (hash-set! coasts coast-count (coast (current-inexact-monotonic-milliseconds) vx vy '(0 . 0) moved! ended!))
  (gtk_widget_add_tick_callback/number area coast-tick coast-count #f)
  coast-count)
