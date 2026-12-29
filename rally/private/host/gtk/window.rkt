#lang racket/base
;; A window opened and closed (layer 3, Linux only): a GtkWindow with one GtkDrawingArea, and what it hears.
;;   (open-window options)  (set-cursor! gw shape)  (close! gw)
;;   (without-crossings events)   the events, but for the leaves that only cross from a window to a popup of it
(require ffi/unsafe/atomic racket/list racket/math "ffi.rkt" "../native/backend.rkt" "../native/placement.rkt" "../native/accesskit.rkt"
         "pointer.rkt" "loop.rkt" "gwin.rkt" "displays.rkt" "text-input.rkt" "drops.rkt" "popups.rkt" "accessibility.rkt")
(provide open-window without-crossings set-cursor! close!)

;; Where a window goes is the desktop's to say: Wayland takes no position, and GTK 4 asks for none on X11.
(define (open-window o)
  (define callbacks (box '()))
  (define-values (w h)
    (cond [(window-options-place? o)
           (define-values (_x _y w h)
             (fit-window #f #f (window-options-width o) (window-options-height o)
                         (host-screen-work (list-ref (screens) (or (window-options-screen o) 0)))
                         #:min-width (window-options-min-width o) #:min-height (window-options-min-height o)))
           (values w h)]
          [else (values (window-options-width o) (window-options-height o))]))
  (parameterize ([current-keep callbacks]) (open-window* o w h callbacks)))
(define (open-window* o w h callbacks)
  (define win (gtk_window_new))
  (gtk_window_set_title win (window-options-title o))
  (define area (gtk_drawing_area_new))
  (gtk_widget_set_focusable area #t)
  (gtk_window_set_child win area)
  ;; a window that cannot be resized has the size its content asks for
  (define-values (least-w least-h)
    (if (window-options-resizable? o)
        (values (exact-ceiling (window-options-min-width o)) (exact-ceiling (window-options-min-height o)))
        (values (exact-round w) (exact-round h))))
  (gtk_widget_set_size_request area least-w least-h)
  (gtk_window_set_resizable win (window-options-resizable? o))
  (define owner (window-options-owner o))
  (when owner (gtk_window_set_transient_for win (gwin-window owner)))
  (when (window-options-modal? o) (make-modal! win (gwin-window owner)))
  ;; GTK makes its title bar as the window is realized, and counts it in the window's size
  (gtk_widget_realize win)
  (define bar (max 0 (- (gtk_widget_measure win) least-h)))
  (gtk_window_set_default_size win (exact-round w) (+ (exact-round h) bar))
  (when (window-options-maximized? o) (gtk_window_maximize win))
  (define im (gtk_im_multicontext_new))
  (define key (gtk_event_controller_key_new))
  (define click (gtk_gesture_click_new))
  (define gw (gwin win area im key (new-store CAIRO_FORMAT_RGB24) (exact-round w) (exact-round h) #f #f #f #f #f #f callbacks '() '() bar click #f '() #f #f
                   (lambda () (post! (host-frame gw))) #f))
  ;; one frame-clock callback per window, made once: a callback made per frame would be kept forever
  (set-gwin-tick! gw (cb (lambda (w clock data) (set-gwin-tick-id! gw #f) (give-frame! gw) #f) tick-type))

  (hear-draw! gw)
  (connect! area "resize" resize-type
            (lambda (a nw nh data)
              (set-gwin-w! gw nw) (set-gwin-h! gw nh)
              (post! (host-resize gw nw nh (scale-of gw)))))
  ;; the state may change after the size it brings, or without another size. GTK tells of no place
  (for ([state '("notify::maximized" "notify::fullscreened")])
    (connect! win state notify-type (lambda (o p data) (post! (host-move gw)))))
  (connect! win "close-request" close-type (lambda (wn data) (post! (host-close gw)) #t))

  ;; the pointer
  (hear-pointer! gw area click cb post! (lambda () (values 0 0))
                 (lambda ()
                   (end-composition! gw)
                   (gtk_widget_grab_focus area)))
  (hear-frame-press! gw)
  (hear-drops! gw)
  (hear-keys! gw)
  (hear-input-method! gw)

  (present-window! win)
  (define ns (gtk_native_get_surface (gtk_widget_get_native area)))
  (set-gwin-native-surface! gw ns)
  (when ns (hear-surface! gw ns))
  (connect! area "notify::scale-factor" notify-type
            (lambda (o p data) (post! (host-resize gw (gwin-w gw) (gwin-h gw) (scale-of gw)))))
  (gtk_widget_grab_focus area)
  gw)

;; Paints what was presented.
(define (hear-draw! gw)
  (gtk_drawing_area_set_draw_func
   (gwin-area gw)
   (cb (lambda (a cr cw ch data)
         (when (store-surface (gwin-store gw))
           (define t0 (current-inexact-milliseconds))
           (set-gwin-draw-scale! gw (let-values ([(x y) (cairo_surface_get_device_scale (cairo_get_target cr))]) x))
           (draw-store (gwin-store gw) cr)
           (set-gwin-draw-times! gw (let ([l (cons (- (current-inexact-milliseconds) t0) (gwin-draw-times gw))])
                                     (if (> (length l) 240) (take l 240) l)))))
       draw-type)
   #f #f))

;; A press on the window's frame closes menus. One on a popup comes by here too, from the popup's own surface
(define (hear-frame-press! gw)
  (define-values (win area) (values (gwin-window gw) (gwin-area gw)))
  (define frame-press (gtk_gesture_click_new))
  (gtk_gesture_single_set_button frame-press 0)
  (gtk_event_controller_set_propagation_phase frame-press GTK_PHASE_CAPTURE)
  (connect! frame-press "pressed" click-type
            (lambda (g n x y data)
              (define e (gtk_event_controller_get_current_event g))
              (define-values (left top) (gtk_widget_compute_point area win))
              (when (and e (equal? (gdk_event_get_surface e) (gwin-native-surface gw))
                         (not (and (<= left x (+ left (gtk_widget_get_width area))) (<= top y (+ top (gtk_widget_get_height area))))))
                (post! (host-popups-dismissed gw)))))
  (gtk_widget_add_controller win frame-press))

;; What the window's surface says: whether the window is active, and its scale.
(define (hear-surface! gw ns)
  (hear-active! gw ns)
  (connect! ns "notify::scale" notify-type
            (lambda (o p data) (post! (host-resize gw (gwin-w gw) (gwin-h gw) (scale-of gw))))))
;; Whether the desktop calls the window the active one. On Wayland the surface's state says it; GTK's own word follows the
;; keyboard, which a tablet may not have. On X11 GTK's word it is: a window manager need not set the state, and may be missing.
(define (hear-active! gw ns)
  (define win (gwin-window gw))
  (define x11? (regexp-match? #rx"X11" (g_type_name_from_instance ns)))
  (define active? #f)
  (define (look-at-state!)
    (define now? (if x11? (gtk_window_is_active win) (positive? (bitwise-and (gdk_toplevel_get_state ns) GDK_TOPLEVEL_STATE_FOCUSED))))
    (unless (eq? now? active?)
      (set! active? now?)
      (post! (host-focus gw now?))
      (define a (bridge-of gw))
      (when a (accesskit-set-window-focused! a now?))))
  (connect! (if x11? win ns) (if x11? "notify::is-active" "notify::state") notify-type (lambda (o p data) (look-at-state!)))
  (look-at-state!))

;; From the window to a popup of it GTK says leave and then enter: a leave with a move of the same window's after it is none.
(define (without-crossings q)
  (let loop ([q q])
    (cond
      [(null? q) '()]
      [(and (leaves? (car q)) (for/or ([e (in-list (cdr q))]) (moves? e (host-pointer-window (car q))))) (loop (cdr q))]
      [else (cons (car q) (loop (cdr q)))])))
(define (leaves? e) (and (host-pointer? e) (eq? (host-pointer-type e) 'pointer-leave)))
(define (moves? e w) (and (host-pointer? e) (eq? (host-pointer-type e) 'pointer-move) (eq? (host-pointer-window e) w)))

;; GTK's modal window takes the input of every window in its group, and all are in one until told: the two get a group of
;; their own, or the owner's when it has one, so other windows of the program go on.
(define (make-modal! win owner)
  (cond
    [(gtk_window_has_group owner) (gtk_window_group_add_window (gtk_window_get_group owner) win)]
    [else
     (define group (gtk_window_group_new))
     (gtk_window_group_add_window group owner)
     (gtk_window_group_add_window group win)
     (g_object_unref group)])
  (gtk_window_set_modal win #t))

;; cursor.rkt's names are CSS's, which are GTK's
(define (set-cursor! gw shape)
  (unless (gwin-closed? gw)
    (call-as-atomic
     (lambda ()
       (for ([area (in-list (cons (gwin-area gw) (map gpop-area (gwin-popups gw))))])
         (gtk_widget_set_cursor_from_name area (symbol->string shape)))))))

(define (close! gw)
  (unless (gwin-closed? gw)
    (for ([p (in-list (gwin-popups gw))]) (popup-close! p))
    (set-gwin-closed?! gw #t)
    (call-as-atomic (lambda ()
                      ;; a frame asked for and not yet due would call a tick callback that is gone
                      (when (gwin-tick-id gw)
                        (gtk_widget_remove_tick_callback (gwin-area gw) (gwin-tick-id gw))
                        (set-gwin-tick-id! gw #f))
                      (gtk_im_context_set_client_widget (gwin-im gw) #f)
                      (gtk_window_destroy (gwin-window gw))
                      (g_object_unref (gwin-im gw))))
    (when (gwin-visit gw) (call-as-atomic (lambda () (visit-over! gw))))
    (free-store! (gwin-store gw))
    ;; without this a closed window stays in what AT-SPI shows of the program
    (forget-bridge! gw)
    ;; GTK drops its handlers with the widgets, but what holds a widget a little longer (its frame
    ;; clock, a running animation) may still call one: they go after the next pump
    (retire! (gwin-callbacks gw))
    (set-gwin-callbacks! gw #f)))
