#lang racket/base
;; The GTK 4 backend (layer 3; host/native/backend.rkt): GNOME and other Linux desktops, on Wayland
;; or X11. GTK provides the window and its input only: each window is a GtkWindow holding one
;; GtkDrawingArea, and the area's draw function paints the frame the driver presented, which this
;; backend keeps in a Cairo image surface of its own at the window's device pixels.
;;
;;   gtk-backend          the backend value (GTK starts on the first window)
;;   (gtk-available?)     #t, or a string saying why not (no display, GTK 4 missing, GTK 3 loaded)
;;
;; Scale: GTK 4.12 and later report the surface's scale as a real (1.25 on Wayland with fractional
;; scaling); the frame bitmap is drawn at that scale, so a 125% desktop gets 125% pixels.
;; The event loop: GLib's default main context, iterated in atomic mode when its file descriptors
;; or timeouts are ready (racket/gui's GTK pump does the same); signal handlers only translate and
;; queue host events. GTK's own accessibility tree is turned off (GTK_A11Y=none): Rally's goes to
;; AT-SPI through AccessKit instead (host/gtk/accesskit.rkt).
;; Menus: a Linux window has no native menu bar here; Rally draws its own (rally #37,
;; elements/menu-strip.rkt, put in place by host/window.rkt), so window-set-menu-bar! does nothing.
;; Alt alone comes as the key 'alt, for the bar's Alt.
;; Drag and drop (rally #16; drag.rkt has GDK's side): every step is a signal, so nothing here waits. The driver's answer
;; to a move over the window reaches GDK when it comes, and a drop is finished with what the driver then did.
(require (rename-in racket/contract/base [-> c:->]) racket/list racket/class racket/math
         ffi/unsafe ffi/unsafe/atomic ffi/unsafe/schedule
         "../native/backend.rkt" "../native/placement.rkt" "../native/callback.rkt" "../native/accesskit.rkt" "../../geom.rkt" (only-in "../../input.rkt" wheel-step wheel-notch) "ffi.rkt" "drag.rkt")
(provide (contract-out [gtk-backend backend?]
                       [gtk-available? (c:-> (or/c #t string?))]
                       [gtk-window-widget (c:-> any/c any/c)]
                       [gtk-window-draw-scale (c:-> any/c (or/c #f real?))]
                       [gtk-window-draw-times (c:-> any/c (listof real?))]))

;; ---- the queue the signal handlers fill -------------------------------------------------------
(define queue '())          ; newest first
(define queue-sema (make-semaphore 0))
(define (post! e) (set! queue (cons e queue)) (semaphore-post queue-sema))

;; Callbacks must outlive the C objects that hold them: a window's live in its own box, retired when the
;; window is destroyed and dropped once GLib has run what was already due; the process's in `kept`.
(define kept '())
(define current-keep (make-parameter #f))
(define (keep! v)
  (define b (current-keep))
  (if b (set-box! b (cons v (unbox b))) (set! kept (cons v kept)))
  v)
(define (cb proc type) (keep! (foreign-callback proc type)))
(define retired '())   ; the boxes of windows closed since the last pump
(define (connect! obj signal type proc) (g_signal_connect_data obj signal (cb proc type) #f #f 0))

;; ---- GLib's loop as a Racket evt ----------------------------------------------------------------
(define poll-n 8)
(define poll-fds (malloc _GPollFD poll-n 'raw))
(define timeout-ms (malloc _int 'raw))
(define POLLIN 1) (define POLLOUT 4) (define POLLERR 8) (define POLLHUP 16)

(define (install-wakeups! ctx)
  (define n (g_main_context_query (g_main_context_default) #x7FFFFFFF timeout-ms poll-fds poll-n))
  (cond
    [(> n poll-n) (free poll-fds) (set! poll-n n) (set! poll-fds (malloc _GPollFD n 'raw)) (install-wakeups! ctx)]
    [else
     (define to (ptr-ref timeout-ms _int))
     (when (>= to 0) (unsafe-poll-ctx-milliseconds-wakeup ctx (+ (current-inexact-monotonic-milliseconds) to)))
     (for ([i (in-range n)])
       (define p (ptr-ref poll-fds _GPollFD i))
       (define ev (GPollFD-events p))
       (when (positive? (bitwise-and ev POLLIN)) (unsafe-poll-ctx-fd-wakeup ctx (GPollFD-fd p) 'read))
       (when (positive? (bitwise-and ev POLLOUT)) (unsafe-poll-ctx-fd-wakeup ctx (GPollFD-fd p) 'write))
       (when (positive? (bitwise-and ev (bitwise-ior POLLERR POLLHUP))) (unsafe-poll-ctx-fd-wakeup ctx (GPollFD-fd p) 'error)))]))

(struct glib-evt ()
  #:property prop:evt
  (unsafe-poller (lambda (self ctx)
                   (cond [(g_main_context_pending (g_main_context_default)) (values (list self) #f)]
                         [ctx (install-wakeups! ctx) (values #f self)]
                         [else (values #f self)]))))
(define the-glib-evt (glib-evt))

(define (run-ready!)
  (start-atomic)
  (let loop ([n 0])
    (when (and (< n 1000) (g_main_context_iteration (g_main_context_default) #f)) (loop (add1 n))))
  (end-atomic))

;; ---- starting GTK ---------------------------------------------------------------------------------
(define started? #f)

(define (gtk-available?)
  (cond
    [(not gtk-lib) "libgtk-4 is not installed"]
    [(not (or (getenv "WAYLAND_DISPLAY") (getenv "DISPLAY"))) "no display: neither WAYLAND_DISPLAY nor DISPLAY is set"]
    [(gtk3-loaded?) "GTK 3 is already loaded in this process (by the classic GUI host); GTK 4 cannot share it"]
    [else #t]))
(define (gtk3-loaded?)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (and (get-ffi-obj "gtk_widget_get_type" #f _fpointer (lambda () #f))
         (get-ffi-obj "gtk_container_add" #f _fpointer (lambda () #f))
         #t)))

(define (start!)
  (unless started?
    (define ok (gtk-available?))
    (unless (eq? ok #t) (error 'gtk-backend "cannot start GTK 4: ~a" ok))
    ;; Rally's accessibility tree is the one AT-SPI should see, not GTK's empty drawing area
    (unless (getenv "GTK_A11Y") (putenv "GTK_A11Y" "none"))
    ;; A C program's GTK takes its program name from argv; Racket's passes none, and without one GTK
    ;; writes a truncated entry into the desktop's shared recently-used.xbel after a file dialog
    (unless (g_get_prgname)
      (define-values (_dir run-file _must-be-dir?) (split-path (find-system-path 'run-file)))
      (g_set_prgname (path->string run-file)))
    (unless (gtk_init_check) (error 'gtk-backend "gtk_init_check failed"))
    ;; the name GTK files recent documents under; an application sets its own with RALLY_APP_NAME
    (unless (g_get_application_name)
      (g_set_application_name (or (getenv "RALLY_APP_NAME") "Rally")))
    (start-appearance!)
    (set! started? #t)))

;; ---- windows ------------------------------------------------------------------------------------
(struct gwin (window area im key [surface #:mutable] [pw #:mutable] [ph #:mutable] [s #:mutable]
              [w #:mutable] [h #:mutable] [input? #:mutable] [closed? #:mutable] [native-surface #:mutable]
              [draw-scale #:mutable] [tick #:mutable] [tick-id #:mutable] [callbacks #:mutable] [draw-times #:mutable]
              bar    ; the height GTK's own title bar adds to the content's
              click  ; the gesture that sees the buttons: a drag begins from it
              [visit #:mutable]     ; the drag that is over the window, or was dropped and is not finished, or #f
              [asked #:mutable])    ; what the driver has yet to answer, oldest first: (cons visit 'over or 'drop)
  #:authentic)
;; A drag from anywhere, over a window. data: a drag-data, 'own, 'reading, or #f for one with nothing we take.
(struct visit (drop [data #:mutable] [x #:mutable] [y #:mutable] [dropped? #:mutable] [answer #:mutable]) #:authentic)
(define (gtk-window-widget gw) (gwin-window gw))
;; The device scale of the Cairo target GTK last gave the draw function: equal to the frame's scale
;; when the frame reaches the screen without resampling.
(define (gtk-window-draw-scale gw) (gwin-draw-scale gw))
;; Milliseconds GTK's draw function took, newest first (the last 240): the present's other half.
(define (gtk-window-draw-times gw) (gwin-draw-times gw))

(define (scale-of gw)
  (define ns (gwin-native-surface gw))
  (cond [(and ns (>= (gtk_get_minor_version) 12)) (gdk_surface_get_scale ns)]
        [else (gtk_widget_get_scale_factor (gwin-area gw))]))

(define (mods-of state)
  (append (if (positive? (bitwise-and state GDK_SHIFT_MASK)) '(shift) '())
          (if (positive? (bitwise-and state GDK_CONTROL_MASK)) '(control) '())
          (if (positive? (bitwise-and state GDK_ALT_MASK)) '(alt) '())
          (if (positive? (bitwise-and state (bitwise-ior GDK_SUPER_MASK GDK_META_MASK))) '(meta) '())))

(define named-keys
  (hash #xff0d 'enter #xff8d 'enter #xff08 'backspace #xff09 'tab #xfe20 'tab #xff1b 'escape
        #xffff 'delete #xff9f 'delete #xff50 'home #xff57 'end #xff51 'left #xff52 'up #xff53 'right
        #xff54 'down #xff55 'page-up #xff56 'page-down #xff67 'menu #xff63 'insert
        #xff95 'home #xff9c 'end #xff96 'left #xff97 'up #xff98 'right #xff99 'down
        ;; Alt alone is a key of its own: pressed and released, it enters the drawn menu bar (rally #37)
        #xffe9 'alt #xffea 'alt))
;; A GDK keyval as Rally's key: a named symbol, a character, or #f (a modifier alone).
(define (keyval->key kv)
  (cond
    [(hash-ref named-keys kv #f)]
    [(<= #xffbe kv #xffc9) (string->symbol (format "f~a" (+ 1 (- kv #xffbe))))]
    [(<= #xffe1 kv #xffee) #f]
    [else (define u (gdk_keyval_to_unicode kv))
          (and (positive? u) (not (<= #xd800 u #xdfff)) (integer->char u))]))

;; Signal types, each with what a handler answers when it raises: not handled, or stop.
(define draw-type (callback-type (_fun _pointer _pointer _int _int _pointer -> _void) (void)))
(define resize-type (callback-type (_fun _pointer _int _int _pointer -> _void) (void)))
(define close-type (callback-type (_fun _pointer _pointer -> _gboolean) #t))   ; #t: GTK leaves the window open
(define void-type (callback-type (_fun _pointer _pointer -> _void) (void)))
(define tick-type (callback-type (_fun _pointer _pointer _pointer -> _gboolean) #f))
(define xy-type (callback-type (_fun _pointer _double _double _pointer -> _void) (void)))
(define scroll-type (callback-type (_fun _pointer _double _double _pointer -> _gboolean) #f))
(define click-type (callback-type (_fun _pointer _int _double _double _pointer -> _void) (void)))
(define key-type (callback-type (_fun _pointer _uint _uint _uint _pointer -> _gboolean) #f))
(define key-up-type (callback-type (_fun _pointer _uint _uint _uint _pointer -> _void) (void)))
(define commit-type (callback-type (_fun _pointer _string/utf-8 _pointer -> _void) (void)))
(define drag-over-type (callback-type (_fun _pointer _pointer _double _double _pointer -> _uint) 0))
(define drag-leave-type (callback-type (_fun _pointer _pointer _pointer -> _void) (void)))
(define drop-type (callback-type (_fun _pointer _pointer _double _double _pointer -> _gboolean) #f))
(define cancel-type (callback-type (_fun _pointer _int _pointer -> _void) (void)))
(define notify-type (callback-type (_fun _pointer _pointer _pointer -> _void) (void)))

;; Where a window goes is the desktop's to say: Wayland takes no position, and GTK 4 asks for none on X11.
(define (open-window o)
  (start!)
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
  (define gw (gwin win area im key #f 0 0 1 (exact-round w) (exact-round h) #f #f #f #f #f #f callbacks '() bar click #f '()))
  ;; one frame-clock callback per window, made once: a callback made per frame would be kept forever
  (set-gwin-tick! gw (cb (lambda (w clock data) (set-gwin-tick-id! gw #f) (post! (host-frame gw)) #f) tick-type))

  ;; drawing: paint what was presented
  (gtk_drawing_area_set_draw_func
   area (cb (lambda (a cr cw ch data)
              (define s (gwin-surface gw))
              (when s
                (define t0 (current-inexact-milliseconds))
                (set-gwin-draw-scale! gw (let-values ([(x y) (cairo_surface_get_device_scale (cairo_get_target cr))]) x))
                (cairo_save cr)
                (cairo_scale cr (/ 1.0 (gwin-s gw)) (/ 1.0 (gwin-s gw)))
                (cairo_set_source_surface cr s 0.0 0.0)
                (cairo_paint cr)
                (cairo_restore cr)
                (set-gwin-draw-times! gw (let ([l (cons (- (current-inexact-milliseconds) t0) (gwin-draw-times gw))])
                                          (if (> (length l) 240) (take l 240) l)))))
            draw-type)
   #f #f)
  (connect! area "resize" resize-type
            (lambda (a nw nh data)
              (set-gwin-w! gw nw) (set-gwin-h! gw nh)
              (post! (host-resize gw nw nh (scale-of gw)))))
  (connect! win "close-request" close-type (lambda (wn data) (post! (host-close gw)) #t))

  ;; the pointer
  (define motion (gtk_event_controller_motion_new))
  (connect! motion "motion" xy-type
            (lambda (c x y data)
              (post! (host-pointer gw 'pointer-move x y #f 0 (mods-of (gtk_event_controller_get_current_event_state c))))))
  (connect! motion "leave" void-type (lambda (c data) (post! (host-pointer gw 'pointer-leave 0 0 #f 0 '()))))
  (gtk_widget_add_controller area motion)
  (gtk_gesture_single_set_button click 0)
  (define (button-of g) (case (gtk_gesture_single_get_current_button g) [(1) 'left] [(2) 'middle] [(3) 'right] [else 'left]))
  (connect! click "pressed" click-type
            (lambda (g n x y data)
              (gtk_widget_grab_focus area)
              (post! (host-pointer gw 'pointer-down x y (button-of g) n (mods-of (gtk_event_controller_get_current_event_state g))))))
  (connect! click "released" click-type
            (lambda (g n x y data)
              (post! (host-pointer gw 'pointer-up x y (button-of g) n (mods-of (gtk_event_controller_get_current_event_state g))))))
  (gtk_widget_add_controller area click)
  (define scroll (gtk_event_controller_scroll_new GTK_EVENT_CONTROLLER_SCROLL_BOTH_AXES))
  (define last-xy (box '(0 . 0)))
  (connect! motion "motion" xy-type (lambda (c x y data) (set-box! last-xy (cons x y))))
  (connect! scroll "scroll" scroll-type
            (lambda (c dx dy data)
              ;; a wheel's deltas are notches, a touchpad's are pixels (GTK 4.8 and later say which)
              (define pixels? (and gtk_event_controller_scroll_get_unit
                                   (= (gtk_event_controller_scroll_get_unit c) GDK_SCROLL_UNIT_SURFACE)))
              (define (steps v) (if pixels? (/ v wheel-step) (* v wheel-notch)))
              (post! (host-wheel gw (car (unbox last-xy)) (cdr (unbox last-xy)) (steps dx) (steps dy)
                                 (mods-of (gtk_event_controller_get_current_event_state c))))
              #t))
  (gtk_widget_add_controller area scroll)

  ;; drags over the window
  (define drops (gtk_drop_target_async_new #f (actions->mask '(copy move))))
  (connect! drops "drag-enter" drag-over-type (lambda (c drop x y data) (drag-enters! gw drop x y) 0))
  (connect! drops "drag-motion" drag-over-type
            (lambda (c drop x y data)
              (define v (gwin-visit gw))
              (cond [v (set-visit-x! v x) (set-visit-y! v y) (ask-over! gw v) (action->mask (visit-answer v))]
                    [else 0])))
  (connect! drops "drag-leave" drag-leave-type
            (lambda (c drop data)
              (define v (gwin-visit gw))
              ;; one that was dropped leaves too, before it is finished
              (when (and v (not (visit-dropped? v))) (visit-over! gw) (post! (host-drag-leave gw)))))
  (connect! drops "drop" drop-type (lambda (c drop x y data) (dropped! gw x y) #t))
  (gtk_widget_add_controller area drops)

  ;; keys, through the input method while a text field has the focus
  (connect! key "key-pressed" key-type
            (lambda (c kv code state data)
              (define k (keyval->key kv))
              (and k (begin (post! (host-key gw 'key-down k (mods-of state))) #t))))
  (connect! key "key-released" key-up-type
            (lambda (c kv code state data)
              (define k (keyval->key kv))
              (when k (post! (host-key gw 'key-up k (mods-of state))))))
  (gtk_widget_add_controller area key)
  (gtk_im_context_set_client_widget im area)
  (gtk_im_context_set_use_preedit im #t)
  (connect! im "commit" commit-type (lambda (ctx s data) (post! (host-text gw 'commit s 0 0))))
  (connect! im "preedit-changed" void-type
            (lambda (ctx data)
              (define-values (p attrs cursor) (gtk_im_context_get_preedit_string ctx))
              (define s (cast p _pointer _string/utf-8))
              (g_free p)
              (when attrs (pango-attr-list-unref attrs))
              (post! (host-text gw 'compose s cursor 0))))
  (connect! im "preedit-end" void-type (lambda (ctx data) (post! (host-text gw 'compose "" 0 0))))
  (define focus (gtk_event_controller_focus_new))
  (connect! focus "enter" void-type (lambda (c data) (when (gwin-input? gw) (gtk_im_context_focus_in im)) (post! (host-focus gw #t)) (let ([a (bridge-of gw)]) (when a (accesskit-set-window-focused! a #t)))))
  (connect! focus "leave" void-type (lambda (c data) (when (gwin-input? gw) (gtk_im_context_focus_out im)) (post! (host-focus gw #f)) (let ([a (bridge-of gw)]) (when a (accesskit-set-window-focused! a #f)))))
  (gtk_widget_add_controller area focus)

  (gtk_window_present win)
  (define ns (gtk_native_get_surface (gtk_widget_get_native area)))
  (set-gwin-native-surface! gw ns)
  (when ns
    (connect! ns "notify::scale" notify-type
              (lambda (o p data) (post! (host-resize gw (gwin-w gw) (gwin-h gw) (scale-of gw))))))
  (connect! area "notify::scale-factor" notify-type
            (lambda (o p data) (post! (host-resize gw (gwin-w gw) (gwin-h gw) (scale-of gw)))))
  (gtk_widget_grab_focus area)
  gw)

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

(define (window-place gw)
  (call-as-atomic
   (lambda ()
     (define win (gwin-window gw))
     (define-values (w h) (gtk_window_get_default_size win))
     (define display (gdk_display_get_default))
     (define m (and (gwin-native-surface gw) (gdk_display_get_monitor_at_surface display (gwin-native-surface gw))))
     (define all (screens))
     (placement (cond [m (monitor-rect m)]
                      [(pair? all) (let ([s (car all)]) (rect (host-screen-x s) (host-screen-y s) (host-screen-w s) (host-screen-h s)))]
                      [else (rect 0 0 1 1)])
                #f #f (max 1 w) (max 1 (- h (gwin-bar gw)))
                (cond [(gtk_window_is_fullscreen win) 'fullscreen] [(gtk_window_is_maximized win) 'maximized] [else 'normal])))))
(define (to-front! gw)
  (unless (gwin-closed? gw) (call-as-atomic (lambda () (gtk_window_present (gwin-window gw))))))

(define pango-attr-list-unref
  (let ([f (with-handlers ([exn:fail? (lambda (e) #f)])
             (get-ffi-obj "pango_attr_list_unref" (ffi-lib "libpango-1.0" '("0" "")) (_fun _pointer -> _void)))])
    (or f void)))

(define (window-size gw)
  (define w (gtk_widget_get_width (gwin-area gw))) (define h (gtk_widget_get_height (gwin-area gw)))
  (if (and (positive? w) (positive? h)) (values w h) (values (gwin-w gw) (gwin-h gw))))

;; Copies the damaged part of bm (racket/draw, at scale s) into the window's own surface.
(define (present! gw bm damage)
  (unless (gwin-closed? gw)
    (define s (send bm get-backing-scale))
    (define pw (send bm get-width)) (define ph (send bm get-height))
    (define dw (exact-ceiling (* pw s))) (define dh (exact-ceiling (* ph s)))
    (define src (send bm get-handle))
    (start-atomic)
    (define whole?
      (cond [(and (gwin-surface gw) (= dw (gwin-pw gw)) (= dh (gwin-ph gw)) (= s (gwin-s gw))) #f]
            [else
             (when (gwin-surface gw) (cairo_surface_destroy (gwin-surface gw)))
             (set-gwin-surface! gw (cairo_image_surface_create CAIRO_FORMAT_RGB24 dw dh))
             (set-gwin-pw! gw dw) (set-gwin-ph! gw dh) (set-gwin-s! gw s)
             #t]))
    (cairo_surface_flush src)
    (define cr (cairo_create (gwin-surface gw)))
    (define-values (ds _y) (cairo_surface_get_device_scale src))
    ;; user space = the source's own units, so the source's pixels land 1:1 on ours
    (cairo_scale cr ds ds)
    (cairo_set_operator cr CAIRO_OPERATOR_SOURCE)
    (cairo_set_source_surface cr src 0.0 0.0)
    (cairo_pattern_set_filter (cairo_get_source cr) CAIRO_FILTER_NEAREST)
    (define k (/ s ds))
    (for ([d (in-list (if whole? (list (rect 0 0 pw ph)) damage))])
      (define x0 (floor (* (rect-x d) s))) (define y0 (floor (* (rect-y d) s)))
      (define x1 (ceiling (* (+ (rect-x d) (rect-w d)) s))) (define y1 (ceiling (* (+ (rect-y d) (rect-h d)) s)))
      (cairo_rectangle cr (exact->inexact (/ x0 ds)) (exact->inexact (/ y0 ds))
                       (exact->inexact (/ (- x1 x0) ds)) (exact->inexact (/ (- y1 y0) ds))))
    (cairo_fill cr)
    (cairo_destroy cr)
    (gtk_widget_queue_draw (gwin-area gw))
    (end-atomic)))

(define (request-frame! gw)
  (unless (gwin-closed? gw)
    (call-as-atomic
     (lambda ()
       (unless (gwin-tick-id gw)   ; one already waits for the frame clock
         (set-gwin-tick-id! gw (gtk_widget_add_tick_callback (gwin-area gw) (gwin-tick gw) #f #f)))))))

(define (close! gw)
  (unless (gwin-closed? gw)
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
    (when (gwin-surface gw) (cairo_surface_destroy (gwin-surface gw)) (set-gwin-surface! gw #f))
    (set! bridges (filter (lambda (b) (not (eq? (car b) gw))) bridges))
    ;; GTK drops its handlers with the widgets, but what holds a widget a little longer (its frame
    ;; clock, a running animation) may still call one: they go after the next pump
    (set! retired (cons (gwin-callbacks gw) retired))
    (set-gwin-callbacks! gw #f)))

(define (set-input-rect! gw r)
  (when r
    (gtk_im_context_set_cursor_location
     (gwin-im gw) (make-GdkRectangle (exact-round (rect-x r)) (exact-round (rect-y r))
                                     (max 1 (exact-round (rect-w r))) (max 1 (exact-round (rect-h r)))))))

(define (set-input-enabled! gw on?)
  (unless (eq? on? (gwin-input? gw))
    (set-gwin-input?! gw on?)
    (call-as-atomic
     (lambda ()
       (cond [on? (gtk_event_controller_key_set_im_context (gwin-key gw) (gwin-im gw))
                  (gtk_im_context_focus_in (gwin-im gw))]
             [else (gtk_im_context_reset (gwin-im gw))
                   (gtk_im_context_focus_out (gwin-im gw))
                   (gtk_event_controller_key_set_im_context (gwin-key gw) #f)])))))

;; ---- the clipboard --------------------------------------------------------------------------------
(define (clipboard) (gdk_display_get_clipboard (gdk_display_get_default)))
;; A paste does not wait (rally #61): request-clipboard-text! asks, and the answer reaches on-text from
;; the pump once GTK has it, however long the clipboard's owner takes. The callback runs atomically
;; inside a GLib iteration, so it only files the answer.
;; A GAsyncReadyCallback whose user data is a number: which request it answers.
(define async-type (callback-type (_fun _pointer _pointer _intptr -> _void) (void)))
(define (finish-read source result)
  (define p (gdk_clipboard_read_text_finish source result #f))
  (and p (begin0 (cast p _pointer _string/utf-8) (g_free p))))

(define requests (make-hasheqv)) ; number -> on-text, until the answer comes
(define requested 0)
(define answers '())             ; (on-text . text), newest first
(define answers-sema (make-semaphore 0))
(define answer-cb (cb (lambda (source result n)
                        (define text (finish-read source result))
                        (define on-text (hash-ref requests n #f))
                        (when on-text
                          (hash-remove! requests n)
                          (set! answers (cons (cons on-text text) answers))
                          (semaphore-post answers-sema)))
                      async-type))
(define (request-clipboard-text! on-text)
  (call-as-atomic
   (lambda ()
     (set! requested (add1 requested))
     (hash-set! requests requested on-text)
     (gdk_clipboard_read_text_async (clipboard) #f answer-cb requested))))
(define (deliver-clipboard-answers!)
  (define ready (reverse answers))
  (set! answers '())
  (for ([a (in-list ready)])
    (semaphore-try-wait? answers-sema)
    ((car a) (cdr a))))

(define (set-clipboard-text! s) (call-as-atomic (lambda () (gdk_clipboard_set_text (clipboard) s))))

;; ---- drag and drop ----------------------------------------------------------------------------------
;; The data is read as the drag comes over the window, so that a target can say whether it takes it. Until it has come,
;; the drag is refused, and a drop waits.
(define (drag-enters! gw drop x y)
  (when (gwin-visit gw) (visit-over! gw))
  (g_object_ref drop)
  (define v (visit drop 'reading x y #f #f))
  (set-gwin-visit! gw v)
  (define (known! data)
    (when (eq? (gwin-visit gw) v)   ; it may have gone
      (set-visit-data! v data)
      (if (visit-dropped? v) (ask-drop! gw v) (ask-over! gw v))))
  (if (own-drop? drop) (known! 'own) (read-drop! drop known!)))

;; Posts what the driver answers with window-answer-drag!, one answer for each, in order.
(define (ask! gw v make kind)
  (define data (visit-data v))
  (define actions (mask->actions (gdk_drop_get_actions (visit-drop v))))
  (and data (not (eq? data 'reading)) (pair? actions)
       (begin
         (set-gwin-asked! gw (append (gwin-asked gw) (list (cons v kind))))
         (post! (make gw (visit-x v) (visit-y v) data actions (mods-of (keyboard-state))))
         #t)))
(define (ask-over! gw v) (ask! gw v host-drag-over 'over))
(define (ask-drop! gw v) (unless (ask! gw v host-drop 'drop) (visit-over! gw)))
(define (dropped! gw x y)
  (define v (gwin-visit gw))
  (when v
    (set-visit-x! v x) (set-visit-y! v y) (set-visit-dropped?! v #t)
    (unless (eq? (visit-data v) 'reading) (ask-drop! gw v))))

(define (answer-drag! gw action)
  (define asked (gwin-asked gw))
  (when (pair? asked)
    (set-gwin-asked! gw (cdr asked))
    (define v (car (car asked)))
    (when (eq? v (gwin-visit gw))
      (call-as-atomic
       (lambda ()
         (cond
           [(eq? (cdr (car asked)) 'drop) (visit-over! gw action)]
           [else
            (set-visit-answer! v action)
            ;; GDK tells only of moves, so it hears the answer now, not at the next one
            (unless (visit-dropped? v)
              (define mask (action->mask action))
              (gdk_drop_status (visit-drop v) mask mask))]))))))

;; It is over the window no more: a drop is finished with what was done.
(define (visit-over! gw [action #f])
  (define v (gwin-visit gw))
  (set-gwin-visit! gw #f)
  (when (visit-dropped? v) (gdk_drop_finish (visit-drop v) (action->mask action)))
  (g_object_unref (visit-drop v)))

;; The drag one of our windows handed out: (cons gw GdkDrag), or #f. There is one pointer to drag with.
(define outgoing #f)
(define (begin-drag! gw data actions picture)
  (call-as-atomic
   (lambda ()
     (define click (gwin-click gw))
     (define drag
       (and (not outgoing) (not (gwin-closed? gw)) (gwin-native-surface gw) (gtk_gesture_is_active click)   ; a button is down
            (begin-gdk-drag! (gwin-native-surface gw) (gtk_gesture_get_device click) data actions picture)))
     (when drag
       (set! outgoing (cons gw drag))
       (g_signal_connect_data drag "dnd-finished" drag-finished #f #f 0)
       (g_signal_connect_data drag "cancel" drag-cancelled #f #f 0)
       ;; GDK has the pointer from here: the gesture will see no release
       (gtk_event_controller_reset click))
     (and drag #t))))
(define (drag-ended! drag done?)
  (when (and outgoing (ptr-equal? (cdr outgoing) drag))
    (define gw (car outgoing))
    (set! outgoing #f)
    (define done (if done? (mask->actions (gdk_drag_get_selected_action drag)) '()))
    (gdk_drag_drop_done drag done?)
    (g_object_unref drag)
    (post! (host-drag-ended gw (and (pair? done) (car done))))))
(define drag-finished (cb (lambda (drag data) (drag-ended! drag #t)) void-type))
(define drag-cancelled (cb (lambda (drag reason data) (drag-ended! drag #f)) cancel-type))

;; ---- file dialogs: GtkFileDialog (through the FileChooser portal where GTK uses portals) -----
;; One callback for every dialog; its user data is the dialog's number in `dialogs`.
(define dialogs (make-hasheqv))   ; n -> (list gw mode multiple? token dialog)
(define dialog-count 0)
;; A file's path as a string, or #f for one with no local path (on a phone or a network share GVfs
;; does not mount); f's reference is released.
(define (take-path! f)
  (define p (g_file_get_path f))
  (g_object_unref f)
  (cond [p (begin0 (path->string (cast p _pointer _path)) (g_free p))]
        [else (log-warning "rally gtk: a chosen file has no local path, so it is left out") #f]))
(define dialog-done
  (cb (lambda (src res n)
        (define d (hash-ref dialogs n #f))
        (hash-remove! dialogs n)
        (when d
          (define-values (gw mode multiple? token dialog) (apply values d))
          ;; whatever goes wrong in reading the answer, one is posted: the caller may be waiting on it
          (define paths
            (guarded '()
              (cond
                [multiple?
                 (define m (gtk_file_dialog_open_multiple_finish src res #f))
                 (if m
                     (begin0 (for*/list ([i (in-range (g_list_model_get_n_items m))]
                                         [p (in-value (take-path! (g_list_model_get_item m i)))] #:when p)
                               p)
                             (g_object_unref m))
                     '())]
                [else
                 (define f ((case mode [(save) gtk_file_dialog_save_finish] [(folder) gtk_file_dialog_select_folder_finish]
                                  [else gtk_file_dialog_open_finish])
                            src res #f))
                 (define p (and f (take-path! f)))
                 (if p (list p) '())])))
          (g_object_unref dialog)
          (post! (host-file-chosen gw token (and (pair? paths) paths)))))
      async-type))

(define (choose-file! gw mode title dir name filters multiple? token)
  (call-as-atomic
   (lambda ()
     (define d (gtk_file_dialog_new))
     (when title (gtk_file_dialog_set_title d title))
     (when dir (let ([f (g_file_new_for_path dir)]) (gtk_file_dialog_set_initial_folder d f) (g_object_unref f)))
     (when name (gtk_file_dialog_set_initial_name d name))
     (unless (null? filters)
       (define store (g_list_store_new (gtk_file_filter_get_type)))
       (for ([f (in-list filters)])
         (define ff (gtk_file_filter_new))
         (gtk_file_filter_set_name ff (car f))
         (for ([g (in-list (cadr f))]) (gtk_file_filter_add_pattern ff g))
         (g_list_store_append store ff)
         (g_object_unref ff))
       (gtk_file_dialog_set_filters d store)
       (g_object_unref store))
     (set! dialog-count (add1 dialog-count))
     (hash-set! dialogs dialog-count (list gw mode multiple? token d))
     ((case mode [(save) gtk_file_dialog_save] [(folder) gtk_file_dialog_select_folder] [else (if multiple? gtk_file_dialog_open_multiple gtk_file_dialog_open)])
      d (and gw (not (gwin-closed? gw)) (gwin-window gw)) #f dialog-done dialog-count))))

;; ---- alerts: GtkAlertDialog, modal on the window ----------------------------------------------
;; GNOME's alerts have no title, so `title` is not shown. No cancel button is set: Escape or closing
;; the alert dismisses it, choose_finish fails with GTK_DIALOG_ERROR_DISMISSED and returns -1, and the
;; driver gets #f, as backend.rkt's contract says.
(define alerts (make-hasheqv))   ; n -> (list gw token dialog)
(define alert-count 0)
(define alert-done
  (cb (lambda (src res n)
        (define a (hash-ref alerts n #f))
        (hash-remove! alerts n)
        (when a
          (define-values (gw token dialog) (apply values a))
          (define i (guarded -1 (gtk_alert_dialog_choose_finish src res #f)))
          (g_object_unref dialog)
          (post! (host-choice-made gw token (and (>= i 0) i)))))
      async-type))

(define (ask-choice! gw message detail buttons default title token)
  (call-as-atomic
   (lambda ()
     (define d (gtk_alert_dialog_new "%s" message))
     (when detail (gtk_alert_dialog_set_detail d detail))
     (gtk_alert_dialog_set_buttons d (append buttons (list #f)))
     (when default (gtk_alert_dialog_set_default_button d default))
     (gtk_alert_dialog_set_modal d #t)
     (set! alert-count (add1 alert-count))
     (hash-set! alerts alert-count (list gw token d))
     (gtk_alert_dialog_choose d (and gw (not (gwin-closed? gw)) (gwin-window gw)) #f alert-done alert-count))))

;; ---- light and dark: the desktop settings portal ------------------------------------------------
(define mode 'light)
(define (scheme->mode v) (if (= v 1) 'dark 'light))   ; 0 no preference, 1 prefer dark, 2 prefer light
(define (unwrap v) (if (equal? (g_variant_get_type_string v) "v") (unwrap (g_variant_get_variant v)) v))
(define dbus-type (callback-type (_fun _pointer _string _string _string _string _pointer _pointer -> _void) (void)))
(define (start-appearance!)
  (define bus (g_bus_get_sync G_BUS_TYPE_SESSION #f #f))
  (when bus
    (define reply
      (g_dbus_connection_call_sync bus "org.freedesktop.portal.Desktop" "/org/freedesktop/portal/desktop"
                                   "org.freedesktop.portal.Settings" "Read"
                                   (g_variant_new_parsed "('org.freedesktop.appearance', 'color-scheme')")
                                   #f 0 1000 #f #f))
    (when reply
      (define v (unwrap (g_variant_get_child_value reply 0)))
      (when (equal? (g_variant_get_type_string v) "u") (set! mode (scheme->mode (g_variant_get_uint32 v)))))
    (g_dbus_connection_signal_subscribe
     bus #f "org.freedesktop.portal.Settings" "SettingChanged" "/org/freedesktop/portal/desktop"
     "org.freedesktop.appearance" 0
     (cb (lambda (conn sender path iface signal params data)
           (define key (g_variant_get_string (g_variant_get_child_value params 1) #f))
           (when (equal? key "color-scheme")
             (define v (unwrap (g_variant_get_child_value params 2)))
             (when (equal? (g_variant_get_type_string v) "u")
               (define m (scheme->mode (g_variant_get_uint32 v)))
               (unless (eq? m mode) (set! mode m) (post! (host-appearance m))))))
         dbus-type)
     #f #f)))

;; ---- accessibility: AccessKit's AT-SPI adapter, one per window -----------------------------------
(define bridges '())   ; (list gw evt pump! ak)
(define (attach-accessibility gw full)
  (cond
    [(eq? (accesskit-available?) #t)
     (define-values (adapter evt pump! a)
       (make-accesskit-adapter (lambda (id action arg) (post! (host-accessibility-action gw id action arg)))
                               #:window-name (lambda () (gtk_window_get_title (gwin-window gw)))))
     (set! bridges (cons (list gw evt pump! a) bridges))
     (accesskit-set-window-focused! a #t)
     adapter]
    [else (log-info "rally gtk: no accessibility bridge: ~a" (accesskit-available?)) #f]))
(define (bridge-of gw) (for/first ([b (in-list bridges)] #:when (eq? (car b) gw)) (cadddr b)))

;; ---- displays and full screen ---------------------------------------------------------------------

;; Each monitor, in GDK's order, with what to do with it: (proc monitor) -> v, the monitor's reference
;; released after.
(define (map-monitors proc)
  (call-as-atomic
   (lambda ()
     (define display (gdk_display_get_default))
     (if (not display)
         '()
         (let ([model (gdk_display_get_monitors display)])
           (for/list ([i (in-range (g_list_model_get_n_items model))])
             (define m (g_list_model_get_item model i))
             (begin0 (proc m) (g_object_unref m))))))))

(define (monitor-rect m)
  (define r (make-GdkRectangle 0 0 0 0))
  (gdk_monitor_get_geometry m r)
  (rect (GdkRectangle-x r) (GdkRectangle-y r) (GdkRectangle-width r) (GdkRectangle-height r)))
;; GTK 4 does not say what panels leave free: the work area is the whole display
(define (screens)
  (map-monitors (lambda (m)
                  (define r (monitor-rect m))
                  (host-screen (rect-x r) (rect-y r) (rect-w r) (rect-h r) (gdk_monitor_get_scale_factor m)
                               (rect 0 0 (rect-w r) (rect-h r))))))

(define (set-fullscreen! gw i)
  (call-as-atomic
   (lambda ()
     (cond
       [i (define model (gdk_display_get_monitors (gdk_display_get_default)))
          (define m (g_list_model_get_item model i))
          (gtk_window_fullscreen_on_monitor (gwin-window gw) m)
          (g_object_unref m)]
       [else (gtk_window_unfullscreen (gwin-window gw))]))))

;; ---- the backend ------------------------------------------------------------------------------------

(define gtk-backend
  (backend 'gtk start!
           (lambda () (apply choice-evt the-glib-evt (semaphore-peek-evt queue-sema) (semaphore-peek-evt answers-sema)
                               (map cadr bridges)))
           (lambda ()
             (define closed retired)
             (run-ready!)
             (set! retired (remq* closed retired))
             (deliver-clipboard-answers!)
             (for ([b (in-list bridges)]) ((caddr b)))
             (define q (reverse queue))
             (set! queue '())
             (for ([_ (in-list q)]) (semaphore-try-wait? queue-sema))
             q)
           open-window present! window-size scale-of
           (lambda (gw s) (call-as-atomic (lambda () (gtk_window_set_title (gwin-window gw) s))))
           close! request-frame! set-input-rect! set-input-enabled!
           (lambda (gw menus) (void))
           attach-accessibility
           set-clipboard-text!
           (lambda () mode)
           choose-file!
           ask-choice!
           screens set-fullscreen!
           ;; cursor.rkt's names are CSS's, which are GTK's
           (lambda (gw shape)
             (unless (gwin-closed? gw)
               (call-as-atomic (lambda () (gtk_widget_set_cursor_from_name (gwin-area gw) (symbol->string shape))))))
           request-clipboard-text!
           window-place to-front! begin-drag! answer-drag!))
