#lang racket/base
;; A window as the GTK host has it (layer 3, Linux only): its widgets and what is known of it, and when it gets a frame.
(require ffi/unsafe/atomic "ffi.rkt" "strips.rkt")
(provide (struct-out gwin) (struct-out visit) gtk-window-widget gtk-window-input-method
         gtk-window-draw-times scale-of window-size window-pixels! present! request-frame! give-frame!)

(struct gwin (window area im key strips   ; strips: what it shows (strips.rkt); area is their widget
              [w #:mutable] [h #:mutable] [input? #:mutable] [closed? #:mutable] [native-surface #:mutable]
              [tick #:mutable] [tick-id #:mutable] [callbacks #:mutable]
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
;; Milliseconds that GTK's call for the drawing took, newest first (the last 240): the present's other half.
(define (gtk-window-draw-times gw) (strips-draw-times (gwin-strips gw)))

(define (scale-of gw)
  (define ns (gwin-native-surface gw))
  (cond [(and ns (>= (gtk_get_minor_version) 12)) (gdk_surface_get_scale ns)]
        [else (gtk_widget_get_scale_factor (gwin-area gw))]))

(define (window-size gw)
  (define w (gtk_widget_get_width (gwin-area gw))) (define h (gtk_widget_get_height (gwin-area gw)))
  (if (and (positive? w) (positive? h)) (values w h) (values (gwin-w gw) (gwin-h gw))))

(define (window-pixels! gw wide high) (and (not (gwin-closed? gw)) (strips-pixels! (gwin-strips gw) wide high)))
(define (present! gw bm damage)
  (unless (gwin-closed? gw)
    (begin0 (show-frame! (gwin-strips gw) bm damage)
            (set-gwin-framed-at! gw (current-inexact-monotonic-milliseconds)))))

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
