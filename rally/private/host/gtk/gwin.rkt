#lang racket/base
;; A window as the GTK host has it (layer 3, Linux only): its widgets and what is known of it, and the picture that it shows, which is what
;; was presented last, in a Cairo surface of our own at the window's device pixels.
(require (only-in ffi/unsafe memcpy) ffi/unsafe/atomic racket/list racket/math "ffi.rkt" "../../base/geom.rkt"
         (only-in "../../drawing/drawing-backend.rkt" frame-wide frame-high frame-scale frame-pointer frame-stride))
(provide (struct-out store) new-store (struct-out gwin) (struct-out visit) gtk-window-widget gtk-window-input-method gtk-window-draw-scale
         gtk-window-draw-times scale-of window-size present! draw-store free-store! keep-frame! request-frame! give-frame!)

;; What was presented last, in a Cairo surface of our own: pw x ph device pixels at scale s; surface #f before the first.
(struct store (format [surface #:mutable] [pw #:mutable] [ph #:mutable] [s #:mutable]) #:authentic)
(define (new-store format) (store format #f 0 0 1))
(struct gwin (window area im key store
              [w #:mutable] [h #:mutable] [input? #:mutable] [closed? #:mutable] [native-surface #:mutable]
              [draw-scale #:mutable] [tick #:mutable] [tick-id #:mutable] [callbacks #:mutable] [draw-times #:mutable]
              [popups #:mutable]   ; the open ones, newest first
              bar    ; the height GTK's own title bar adds to the content's
              click  ; the gesture that sees the buttons over the content: a drag begins from it
              [visit #:mutable]     ; the drag that is over the window, or was dropped and is not finished, or #f
              [asked #:mutable]     ; what the driver has yet to answer, oldest first: (cons visit 'over or 'drop)
              [composing? #:mutable]   ; the input method has a composition
              [muted? #:mutable]       ; what the input method says is for a field that has lost the focus
              [give-frame #:mutable]   ; -> any: has the driver draw the window at the loop's next turn
              [framed-at #:mutable])   ; when it last got a frame or showed one, in monotonic ms; #f before the first
  #:authentic)
;; A drag from anywhere, over a window. data: a drag-data, 'own, 'reading, or #f for one with nothing we take.
;; reads: how many more of its forms are being read; done: #f until it is over the window no more, then a box of what was done
(struct visit (drop [data #:mutable] [x #:mutable] [y #:mutable] [dropped? #:mutable] [answer #:mutable]
                    [reads #:mutable] [done #:mutable]) #:authentic)
(define (gtk-window-widget gw) (gwin-window gw))
(define (gtk-window-input-method gw) (gwin-im gw))
;; The device scale of the Cairo target GTK last gave the draw function: equal to the frame's scale
;; when the frame reaches the screen without resampling.
(define (gtk-window-draw-scale gw) (gwin-draw-scale gw))
;; Milliseconds GTK's draw function took, newest first (the last 240): the present's other half.
(define (gtk-window-draw-times gw) (gwin-draw-times gw))

(define (scale-of gw)
  (define ns (gwin-native-surface gw))
  (cond [(and ns (>= (gtk_get_minor_version) 12)) (gdk_surface_get_scale ns)]
        [else (gtk_widget_get_scale_factor (gwin-area gw))]))

(define (window-size gw)
  (define w (gtk_widget_get_width (gwin-area gw))) (define h (gtk_widget_get_height (gwin-area gw)))
  (if (and (positive? w) (positive? h)) (values w h) (values (gwin-w gw) (gwin-h gw))))

(define (present! gw bm damage)
  (unless (gwin-closed? gw)
    (keep-frame! (gwin-store gw) (gwin-area gw) bm damage)
    (set-gwin-framed-at! gw (current-inexact-monotonic-milliseconds))))
(define (draw-store st cr)
  (cairo_save cr)
  (cairo_scale cr (/ 1.0 (store-s st)) (/ 1.0 (store-s st)))
  (cairo_set_source_surface cr (store-surface st) 0.0 0.0)
  (cairo_paint cr)
  (cairo_restore cr))
(define (free-store! st)
  (when (store-surface st) (cairo_surface_destroy (store-surface st)) (set-store-surface! st #f)))
;; Copies the damaged part of a frame of pixels into st, and has area drawn again.
(define (keep-frame! st area f damage)
  (define s (frame-scale f))
  (define dw (frame-wide f)) (define dh (frame-high f))
  (start-atomic)
  (define whole?
    (cond [(and (store-surface st) (= dw (store-pw st)) (= dh (store-ph st)) (= s (store-s st))) #f]
          [else
           (free-store! st)
           (set-store-surface! st (cairo_image_surface_create (store-format st) dw dh))
           (set-store-pw! st dw) (set-store-ph! st dh) (set-store-s! st s)
           #t]))
  ;; Row by row, each from where the frame's memory is now: before Racket 9.4 a collection moves memory of 2 MB and more, 'atomic-interior or
  ;; not, so Cairo must not be given its address for longer than a call.
  (define to (cairo_image_surface_get_data (store-surface st)))
  (define to-stride (cairo_image_surface_get_stride (store-surface st)))
  (define from-stride (frame-stride f))
  (cairo_surface_flush (store-surface st))
  (for ([d (in-list (if whole? (list (rect 0 0 (/ dw s) (/ dh s))) damage))])
    (define x0 (max 0 (exact-floor (* (rect-x d) s)))) (define y0 (max 0 (exact-floor (* (rect-y d) s))))
    (define x1 (min dw (exact-ceiling (* (+ (rect-x d) (rect-w d)) s)))) (define y1 (min dh (exact-ceiling (* (+ (rect-y d) (rect-h d)) s))))
    (when (< x0 x1)
      (for ([y (in-range y0 y1)])
        (memcpy to (+ (* y to-stride) (* 4 x0)) (frame-pointer f) (+ (* y from-stride) (* 4 x0)) (* 4 (- x1 x0))))))
  (cairo_surface_mark_dirty (store-surface st))
  (gtk_widget_queue_draw area)
  (end-atomic))

;; A window that has been still gets its frame at once, and GTK, whose own clock rests too, shows it at once: a tick waited for first would
;; put what is drawn into the turn of the clock after it, 16 ms later (rally #677). A window in motion gets a frame at each tick. So does one
;; that has had none yet, for GTK tells its size before the first tick.
(define still-after 16)   ; ms without a frame, about a display's refresh
(define (give-frame! gw)
  (set-gwin-framed-at! gw (current-inexact-monotonic-milliseconds))
  ((gwin-give-frame gw)))
(define (request-frame! gw)
  (unless (gwin-closed? gw)
    (call-as-atomic
     (lambda ()
       (cond
         [(gwin-tick-id gw) (void)]   ; it already waits for the frame clock
         [(and (gwin-framed-at gw) (>= (- (current-inexact-monotonic-milliseconds) (gwin-framed-at gw)) still-after))
          (give-frame! gw)]
         [else (set-gwin-tick-id! gw (gtk_widget_add_tick_callback (gwin-area gw) (gwin-tick gw) #f #f))])))))
