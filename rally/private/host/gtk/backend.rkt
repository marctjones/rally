#lang racket/base
;; The GTK 4 backend (layer 3; host/native/backend.rkt): GNOME and other Linux desktops, on Wayland
;; or X11. GTK provides the window and its input only: each window is a GtkWindow holding one
;; GtkDrawingArea, and the area's draw function paints the frame the driver presented, which this
;; backend keeps in a Cairo image surface of its own at the window's device pixels.
;;
;;   gtk-backend          the backend value (GTK starts on the first window)
;;   (gtk-window-widget h)  (gtk-window-popup-widgets h)   its GtkWindow, and the GtkPopovers open on it, for tests
;;   (gtk-window-input-method h)   its GtkIMContext, for tests
;;   (gtk-window-popup-frames h)   the device pixels, across and down, and the scale of what each of those shows, for tests
;;   (gtk-available?)     #t, or a string saying why not (no display, GTK 4 missing, GTK 3 loaded)
;;
;; Scale: GTK 4.12 and later report the surface's scale as a real (1.25 on Wayland with fractional
;; scaling); the frame is drawn at that scale, so a 125% desktop gets 125% pixels.
;; The event loop: GLib's default main context, iterated in atomic mode when its file descriptors
;; or timeouts are ready (racket/gui's GTK pump does the same); signal handlers only translate and
;; queue host events. GTK's own accessibility tree is turned off (GTK_A11Y=none): Rally's goes to
;; AT-SPI through AccessKit instead (host/gtk/accesskit.rkt).
;; Menus: a Linux window has no native menu bar here; Rally draws its own (rally #37,
;; elements/menu-strip.rkt, put in place by windows/window.rkt), so window-set-menu-bar! does nothing.
;; Alt alone comes as the key 'alt, for the bar's Alt.
;; Drag and drop (rally #16; drag.rkt has GDK's side): every step is a signal, so nothing here waits. The driver's answer
;; to a move over the window reaches GDK when it comes, and a drop is finished with what the driver then did.
(require (rename-in racket/contract/base [-> c:->]) racket/list racket/math (only-in "../../drawing/drawing-backend.rkt" frame-wide frame-high frame-scale frame-pointer frame-stride)
         ffi/unsafe ffi/unsafe/atomic ffi/unsafe/schedule
         "../native/backend.rkt" "../native/placement.rkt" "../native/callback.rkt" "../native/event-queue.rkt" "../native/accesskit.rkt" "../../base/geom.rkt" "../../drawing/system-look.rkt" "../../tree/clipboard.rkt" "../../tree/drag.rkt" "../native/clip-parts.rkt" "ffi.rkt" "clip.rkt" "drag.rkt" "pointer.rkt" "print.rkt" (only-in "global-keys.rkt" gtk-global-keys) (only-in "notifications.rkt" gtk-notifications) (only-in "tray.rkt" gtk-tray) (only-in "app-progress.rkt" gtk-app-progress))
(provide gtk-backend gtk-set-app-name! gtk-set-activation-token!      ; loaded late, so plain names (base/late.rkt)
         (contract-out [gtk-available? (c:-> (or/c #t string?))]
                       [gtk-window-widget (c:-> any/c any/c)]
                       [gtk-window-popup-widgets (c:-> any/c (listof any/c))]
                       [gtk-window-input-method (c:-> any/c any/c)]
                       [gtk-window-popup-frames (c:-> any/c (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? real?)))]
                       [gtk-window-draw-scale (c:-> any/c (or/c #f real?))]
                       [gtk-window-draw-times (c:-> any/c (listof real?))]))

;; ---- the queue the signal handlers fill -------------------------------------------------------
(define queue (make-event-queue))
(define (post! e) (event-post! queue e))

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

;; The name a program gave itself; GTK takes one, before the first window
(define app-name #f)
(define (gtk-set-app-name! s) (set! app-name s))
(define (start!)
  (unless started?
    (define ok (gtk-available?))
    (unless (eq? ok #t) (error 'gtk-backend "cannot start GTK 4: ~a" ok))
    ;; Rally's accessibility tree is the one AT-SPI should see, not GTK's empty drawing area
    (unless (getenv "GTK_A11Y") (putenv "GTK_A11Y" "none"))
    ;; GTK only shows the picture that Rally drew, and Cairo does that as well as OpenGL, whose driver takes 59 MB when it draws in software
    (unless (getenv "GSK_RENDERER") (putenv "GSK_RENDERER" "cairo"))
    ;; A C program's GTK takes its program name from argv; Racket's passes none, and without one GTK
    ;; writes a truncated entry into the desktop's shared recently-used.xbel after a file dialog
    (unless (g_get_prgname)
      (define-values (_dir run-file _must-be-dir?) (split-path (find-system-path 'run-file)))
      (g_set_prgname (path->string run-file)))
    (unless (gtk_init_check) (error 'gtk-backend "gtk_init_check failed"))
    ;; the name GTK files recent documents under: set-app-name!'s, else RALLY_APP_NAME. Set unasked, since
    ;; g_get_application_name answers with the program name when none is set.
    (g_set_application_name (or app-name (getenv "RALLY_APP_NAME") "Rally"))
    (start-appearance!)
    (strip-popovers!)
    (set! started? #t)))

;; ---- windows ------------------------------------------------------------------------------------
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
              [muted? #:mutable])      ; what the input method says is for a field that has lost the focus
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

;; What the key at code types with no modifier held, in the layout group in use, or #f.
(define (unshifted-char code group)
  (define-values (found? kv) (gdk_display_translate_key (gdk_display_get_default) code 0 group #f #f #f))
  (define k (and found? (keyval->key kv)))
  (and (char? k) k))

;; Signal types, each with what a handler answers when it raises: not handled, or stop.
(define draw-type (callback-type (_fun _pointer _pointer _int _int _pointer -> _void) (void)))
(define resize-type (callback-type (_fun _pointer _int _int _pointer -> _void) (void)))
(define close-type (callback-type (_fun _pointer _pointer -> _gboolean) #t))   ; #t: GTK leaves the window open
(define void-type (callback-type (_fun _pointer _pointer -> _void) (void)))
(define tick-type (callback-type (_fun _pointer _pointer _pointer -> _gboolean) #f))
(define closed-type (callback-type (_fun _pointer _pointer -> _void) (void)))
(define layout-type (callback-type (_fun _pointer _int _int _pointer -> _void) (void)))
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
  (define gw (gwin win area im key (new-store CAIRO_FORMAT_RGB24) (exact-round w) (exact-round h) #f #f #f #f #f #f callbacks '() '() bar click #f '() #f #f))
  ;; one frame-clock callback per window, made once: a callback made per frame would be kept forever
  (set-gwin-tick! gw (cb (lambda (w clock data) (set-gwin-tick-id! gw #f) (post! (host-frame gw)) #f) tick-type))

  ;; drawing: paint what was presented
  (gtk_drawing_area_set_draw_func
   area (cb (lambda (a cr cw ch data)
              (when (store-surface (gwin-store gw))
                (define t0 (current-inexact-milliseconds))
                (set-gwin-draw-scale! gw (let-values ([(x y) (cairo_surface_get_device_scale (cairo_get_target cr))]) x))
                (draw-store (gwin-store gw) cr)
                (set-gwin-draw-times! gw (let ([l (cons (- (current-inexact-milliseconds) t0) (gwin-draw-times gw))])
                                          (if (> (length l) 240) (take l 240) l)))))
            draw-type)
   #f #f)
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
  ;; a press on the window's frame closes menus. One on a popup comes by here too, from the popup's own surface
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
  (gtk_widget_add_controller win frame-press)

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

  ;; keys, through the input method while a text field has the focus. A key the input method took is
  ;; not told as pressed, so it is not told as released either (rally #60).
  (define down (make-hasheqv))   ; keycode -> the key told as pressed
  (connect! key "key-pressed" key-type
            (lambda (c kv code state data)
              (define k (keyval->key kv))
              (define mods (mods-of state))
              (define unshifted
                (and (char? k) (memq 'shift mods) (unshifted-char code (gtk_event_controller_key_get_group c))))
              (and k (begin (hash-set! down code k) (post! (host-key gw 'key-down k mods unshifted)) #t))))
  (connect! key "key-released" key-up-type
            (lambda (c kv code state data)
              ;; the key as it was pressed: a modifier let go first must not change its name
              (define k (hash-ref down code #f))
              (when k (hash-remove! down code) (post! (host-key gw 'key-up k (mods-of state) #f)))))
  (gtk_widget_add_controller area key)
  (gtk_im_context_set_client_widget im area)
  (gtk_im_context_set_use_preedit im #t)
  (connect! im "commit" commit-type
            (lambda (ctx s data) (unless (gwin-muted? gw) (set-gwin-composing?! gw #f) (post! (host-text gw 'commit s 0 0)))))
  ;; GTK ends a composition with an empty change and then an end: one empty 'compose says it
  (define (compose! s start len)
    (when (and (not (gwin-muted? gw)) (or (gwin-composing? gw) (not (string=? s ""))))
      (set-gwin-composing?! gw (not (string=? s "")))
      (post! (host-text gw 'compose s start len))))
  (connect! im "preedit-changed" void-type
            (lambda (ctx data)
              (define-values (p attrs cursor) (gtk_im_context_get_preedit_string ctx))
              (define s (cast p _pointer _string/utf-8))
              (g_free p)
              (define-values (start len) (if attrs (clause attrs s cursor) (values cursor 0)))
              (when attrs (pango-attr-list-unref attrs))
              (compose! s start len)))
  (connect! im "preedit-end" void-type (lambda (ctx data) (compose! "" 0 0)))
  (define focus (gtk_event_controller_focus_new))
  (connect! focus "enter" void-type (lambda (c data) (when (gwin-input? gw) (gtk_im_context_focus_in im))))
  (connect! focus "leave" void-type (lambda (c data) (when (gwin-input? gw) (gtk_im_context_focus_out im))))
  (gtk_widget_add_controller area focus)

  (present-window! win)
  (define ns (gtk_native_get_surface (gtk_widget_get_native area)))
  (set-gwin-native-surface! gw ns)
  (when ns
    ;; Whether the desktop calls the window the active one. On Wayland the surface's state says it; GTK's own word follows the
    ;; keyboard, which a tablet may not have. On X11 GTK's word it is: a window manager need not set the state, and may be missing.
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
    (look-at-state!)
    (connect! ns "notify::scale" notify-type
              (lambda (o p data) (post! (host-resize gw (gwin-w gw) (gwin-h gw) (scale-of gw))))))
  (connect! area "notify::scale-factor" notify-type
            (lambda (o p data) (post! (host-resize gw (gwin-w gw) (gwin-h gw) (scale-of gw)))))
  (gtk_widget_grab_focus area)
  gw)

;; From the window to a popup of it GTK says leave and then enter: a leave with a move of the same window's after it is none.
(define (without-crossings q)
  (let loop ([q q])
    (cond
      [(null? q) '()]
      [(and (leaves? (car q)) (for/or ([e (in-list (cdr q))]) (moves? e (host-pointer-window (car q))))) (loop (cdr q))]
      [else (cons (car q) (loop (cdr q)))])))
(define (leaves? e) (and (host-pointer? e) (eq? (host-pointer-type e) 'pointer-leave)))
(define (moves? e w) (and (host-pointer? e) (eq? (host-pointer-type e) 'pointer-move) (eq? (host-pointer-window e) w)))

;; ---- popups ---------------------------------------------------------------------------------------
;; A GtkPopover without its look, its arrow and its own idea of when to close. GDK places it, on Wayland the compositor,
;; by popup-position's rules: flip, then slide. Its parent is the window and not the drawing area: what a popover hears,
;; its parents hear too, and the area would hear each press twice. A Wayland compositor takes no anchor outside the parent's
;; surface, so the parent of one whose anchor is on another popup, past the window's edge, is that popup.
;; parent: a gpop, or #f for the window; at: where it is and size: how large, in the window's content; margins: how much
;; further its area reaches on each side, (list left top right bottom); asked: what aim! was last told;
;; waiting: the popups on it that are shown when it has its new size.
(struct gpop (window parent popover area store [at #:mutable] [size #:mutable] [margins #:mutable] [asked #:mutable] [waiting #:mutable] [open? #:mutable] callbacks) #:authentic)
(define (gtk-window-popup-widgets gw) (map gpop-popover (gwin-popups gw)))
(define (gtk-window-popup-frames gw)
  (for/list ([p (in-list (gwin-popups gw))]) (let ([st (gpop-store p)]) (list (store-pw st) (store-ph st) (store-s st)))))

(define (strip-popovers!) (add-css! #"popover.rally-popup, popover.rally-popup > contents { background: none; border: none; box-shadow: none; outline: none; border-radius: 0; padding: 0; margin: 0; min-width: 0; min-height: 0; }"))
(define (add-css! text)
  (define css (gtk_css_provider_new))
  (gtk_css_provider_load_from_data css text)
  (gtk_style_context_add_provider_for_display (gdk_display_get_default) css GTK_STYLE_PROVIDER_PRIORITY_USER)
  (g_object_unref css))
;; The CSS class for margins, of a popover's contents and of the area in it. GTK makes the surface of a popover larger by the reach of its contents' box-shadow,
;; which it leaves out of its place, its size for the compositor and its input. So the contents has a shadow that reaches as far
;; as margins and is transparent, and the area, which draws the real one, reaches as far past the contents by its own margin.
;; min-width and min-height keep its least size from being less than nothing.
(define margin-classes (make-hash))
(define (margin-class margins)
  (hash-ref! margin-classes margins
    (lambda ()
      (define-values (left top right bottom) (apply values margins))
      (define name (format "rally-margins-~a-~a-~a-~a" left top right bottom))
      (add-css! (string->bytes/utf-8
                 (string-append
                  (format "popover.rally-popup > contents.~a { box-shadow: -~apx -~apx transparent, ~apx ~apx transparent; } "
                          name left top right bottom)
                  (format "popover.rally-popup > contents > .~a { margin: -~apx -~apx -~apx -~apx; min-width: ~apx; min-height: ~apx; }"
                          name top right bottom left (+ left right) (+ top bottom)))))
      name)))
;; Each widget has the class itself, and is measured again: a new class on the popover would reach them with the next frame
;; only, and a popover that is shown with its old size and then finds itself too small closes.
(define (set-margins! p margins)
  (define area (gpop-area p))
  (for ([widget (in-list (list (gtk_widget_get_parent area) area))])
    (gtk_widget_remove_css_class widget (margin-class (gpop-margins p)))
    (gtk_widget_add_css_class widget (margin-class margins)))
  (gtk_widget_queue_resize area)
  (set-gpop-margins! p margins))

(define (popup-room gw)
  (define r (placement-screen (window-place gw)))
  (values (rect-w r) (rect-h r)))

;; The popup that has the anchor when the window's content does not: the newest, which is on top.
(define (parent-of gw anchor)
  (define (has? x y w h)   ; to the point: GDK places in whole points
    (and (<= (- x 1) (rect-x anchor)) (<= (rect-right anchor) (+ x w 1)) (<= (- y 1) (rect-y anchor)) (<= (rect-bottom anchor) (+ y h 1))))
  (and (not (has? 0 0 (gwin-w gw) (gwin-h gw)))
       (for/first ([p (in-list (gwin-popups gw))]
                   #:when (has? (car (gpop-at p)) (cdr (gpop-at p)) (car (gpop-size p)) (cdr (gpop-size p))))
         p)))

(define (popup-open! gw anchor w h placement direction margins)
  (define callbacks (box '()))
  (parameterize ([current-keep callbacks])
    (call-as-atomic
     (lambda ()
       (define popover (gtk_popover_new))
       (define area (gtk_drawing_area_new))
       (define parent (parent-of gw anchor))
       (define p (gpop gw parent popover area (new-store CAIRO_FORMAT_ARGB32) '(0 . 0) '(0 . 0) '(0 0 0 0) '() '() #t callbacks))
       (gtk_widget_add_css_class popover "rally-popup")
       (gtk_popover_set_autohide popover #f)
       (gtk_popover_set_has_arrow popover #f)
       (gtk_widget_set_can_focus popover #f)
       (gtk_popover_set_child popover area)
       (gtk_widget_set_overflow (gtk_widget_get_parent area) GTK_OVERFLOW_VISIBLE)   ; the contents would cut the margins off
       (gtk_drawing_area_set_draw_func
        area (cb (lambda (a cr cw ch data) (when (store-surface (gpop-store p)) (draw-store (gpop-store p) cr))) draw-type) #f #f)
       (hear-pointer! gw area (gtk_gesture_click_new) cb post!
                      (lambda () (values (- (car (gpop-at p)) (car (gpop-margins p))) (- (cdr (gpop-at p)) (cadr (gpop-margins p)))))
                      (lambda () (end-composition! gw)))
       (connect! popover "closed" closed-type (lambda (w data) (when (gpop-open? p) (post! (host-popups-dismissed gw)))))
       (gtk_widget_set_parent popover (if parent (gpop-popover parent) (gwin-window gw)))
       (set-gwin-popups! gw (cons p (gwin-popups gw)))
       (aim! p anchor w h placement direction margins)
       (gtk_popover_popup popover)
       (note-place! p)
       (define s (gtk_native_get_surface popover))
       ;; the compositor may move it later, as when the window goes to another display
       (when s
         (connect! s "layout" layout-type
                   (lambda (s w h data)
                     (when (gpop-open? p)
                       (show-waiting! p)
                       ;; those on it move with it, and an older one is noted before what is on it
                       (define popups (reverse (gwin-popups gw)))
                       (define was (map gpop-at popups))
                       (for-each note-place! popups)
                       (unless (equal? was (map gpop-at popups)) (post! (host-popup-moved gw)))))))
       p))))
(define (popup-place! p anchor w h placement direction margins)
  (when (gpop-open? p)
    (call-as-atomic
     (lambda ()
       (define (aim-it!) (aim! p anchor w h placement direction margins))
       (cond
         [(equal? margins (gpop-margins p)) (aim-it!) (gtk_popover_present (gpop-popover p)) (note-place! p)]
         [else (show-again! p aim-it!)])))))
(define (popups-on p) (filter (lambda (q) (eq? (gpop-parent q) p)) (gwin-popups (gpop-window p))))
;; Hides p, calls aim-it!, and shows p again, and the popups on it when it has its size: GDK keeps an anchor inside it. On Wayland GDK reads a popup's margins only when the popup
;; is shown: one that stays gets a surface too small for new ones, and closes. Margins move nothing, so p counts as where it
;; was until GDK tells of its place.
(define (show-again! p aim-it!)
  (define on-it (popups-on p))
  (hide! p)
  (aim-it!)
  (gtk_popover_popup (gpop-popover p))
  (set-gpop-waiting! p (reverse on-it)))
(define (show-waiting! p)
  (define on-it (gpop-waiting p))
  (set-gpop-waiting! p '())
  (for ([q (in-list on-it)] #:when (gpop-open? q)) (show-again! q (lambda () (apply aim! q (gpop-asked q))))))
;; Hides p, those on it first, which GTK wants, and says nothing of it.
(define (hide! p)
  (for-each hide! (popups-on p))
  (set-gpop-open?! p #f)
  (gtk_popover_popdown (gpop-popover p))
  (set-gpop-open?! p #t))

;; Where the content's corner is in the widget the popup belongs to, in that widget's points.
(define (content-corner p)
  (define gw (gpop-window p)) (define parent (gpop-parent p))
  (cond
    [parent (define-values (left top) (gtk_widget_compute_point (gpop-area parent) (gpop-popover parent)))
            (values (- (+ left (car (gpop-margins parent))) (car (gpop-at parent)))
                    (- (+ top (cadr (gpop-margins parent))) (cdr (gpop-at parent))))]
    [else (gtk_widget_compute_point (gwin-area gw) (gwin-window gw))]))
;; Tells GTK where the popup goes and how large it is.
(define (aim! p anchor w h placement direction margins)
  (define popover (gpop-popover p))
  (set-gpop-asked! p (list anchor w h placement direction margins))
  (unless (equal? margins (gpop-margins p)) (set-margins! p margins))
  (define rtl? (eq? direction 'rtl))
  (define-values (left top) (content-corner p))
  (set-gpop-size! p (cons w h))
  ;; a rectangle has at least one point's extent: for a pointer, the point whose corner is the pointer's
  (define-values (x y aw ah)
    (if (eq? placement 'pointer)
        (values (- (rect-x anchor) (if rtl? 1 0)) (- (rect-y anchor) 1) 1 1)
        (values (rect-x anchor) (rect-y anchor) (rect-w anchor) (rect-h anchor))))
  (gtk_widget_set_size_request (gpop-area p) (exact-ceiling w) (exact-ceiling h))
  (gtk_popover_set_pointing_to popover (make-GdkRectangle (exact-round (+ left x)) (exact-round (+ top y))
                                                          (max 1 (exact-round aw)) (max 1 (exact-round ah))))
  (gtk_popover_set_position popover (cond [(not (eq? placement 'right)) GTK_POS_BOTTOM] [rtl? GTK_POS_LEFT] [else GTK_POS_RIGHT]))
  (gtk_widget_set_halign popover (if rtl? GTK_ALIGN_END GTK_ALIGN_START))
  (gtk_widget_set_valign popover GTK_ALIGN_START))
;; Where GDK put it, in the window's content. A surface's place is that of its margins' corner.
(define (note-place! p)
  (define popover (gpop-popover p)) (define parent (gpop-parent p))
  (define s (gtk_native_get_surface popover))
  (when s
    (define-values (left top) (content-corner p))
    (define-values (sx sy) (gtk_native_get_surface_transform (if parent (gpop-popover parent) (gwin-window (gpop-window p)))))
    (define-values (px py) (gtk_native_get_surface_transform popover))
    (set-gpop-at! p (cons (- (+ (gdk_popup_get_position_x s) px (car (gpop-margins p))) sx left)
                          (- (+ (gdk_popup_get_position_y s) py (cadr (gpop-margins p))) sy top)))))

(define (popup-present! p bm damage)
  (when (gpop-open? p) (keep-frame! (gpop-store p) (gpop-area p) bm damage)))
(define (popup-close! p)
  (when (gpop-open? p)
    (set-gpop-open?! p #f)
    (define gw (gpop-window p))
    (for-each popup-close! (popups-on p))   ; GTK wants them gone first
    (set-gwin-popups! gw (remq p (gwin-popups gw)))
    (call-as-atomic (lambda ()
                      (gtk_popover_popdown (gpop-popover p))
                      (gtk_widget_unparent (gpop-popover p))))
    (free-store! (gpop-store p))
    (set! retired (cons (gpop-callbacks p) retired))))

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
;; A request: the compositor has the last word on a window's size, and gives no way to move it, so one that grows may
;; reach past the display's edge.
(define (resize! gw w h)
  (unless (gwin-closed? gw)
    (define work
      (let ([at (placement-screen (window-place gw))])
        (for/or ([s (in-list (screens))])
          (and (= (host-screen-x s) (rect-x at)) (= (host-screen-y s) (rect-y at)) (host-screen-work s)))))
    (define-values (_x _y w1 h1) (if work (fit-window #f #f w h work) (values #f #f w h)))
    (define-values (dw dh) (values (exact-ceiling w1) (exact-ceiling h1)))
    (call-as-atomic
     (lambda ()
       ;; a window that cannot be resized has the size its content asks for
       (unless (gtk_window_get_resizable (gwin-window gw)) (gtk_widget_set_size_request (gwin-area gw) dw dh))
       (gtk_window_set_default_size (gwin-window gw) dw (+ dh (gwin-bar gw)))))))
(define (to-front! gw)
  (unless (gwin-closed? gw) (call-as-atomic (lambda () (present-window! (gwin-window gw))))))
;; A desktop lets a program put a window in front only when a person asked for it. The one that starts a program gives it a
;; token that says so; a second start hands its token over with its files (windows/application.rkt), for the window that shows next.
(define activation-token #f)
(define (gtk-set-activation-token! s) (set! activation-token s))
(define (present-window! win)
  (when activation-token
    (gtk_window_set_startup_id win activation-token)
    (set! activation-token #f))
  (gtk_window_present win))

(define pango-attr-list-unref
  (let ([f (with-handlers ([exn:fail? (lambda (e) #f)])
             (get-ffi-obj "pango_attr_list_unref" (ffi-lib "libpango-1.0" '("0" "")) (_fun _pointer -> _void)))])
    (or f void)))

;; The part of a composition that is being converted, as its start and length in characters: GTK says only the cursor, and
;; the input methods show the clause by a background, or, on Wayland with an older GTK, in bold. One that is the whole
;; composition is no part of it, and then the cursor says more: Korean marks the syllable it is making.
(define-cstruct _PangoAttribute ([class _pointer] [start _uint] [end _uint]))
(define-pango pango_attr_list_get_attributes (_fun _pointer -> _pointer))   ; a GSList of copies, ours
(define-pango pango_attribute_destroy (_fun _pointer -> _void))
(define PANGO_ATTR_WEIGHT 4) (define PANGO_ATTR_BACKGROUND 10)
(define (clause attrs s cursor)
  (define bytes (string->bytes/utf-8 s))
  (define end (bytes-length bytes))
  (define all (pango_attr_list_get_attributes attrs))
  (define marks                    ; (list type from to), in bytes
    (let loop ([l all])
      (cond [l (define a (cast (ptr-ref l _pointer 0) _pointer _PangoAttribute-pointer))
               (define mark (list (ptr-ref (PangoAttribute-class a) _int) (min end (PangoAttribute-start a)) (min end (PangoAttribute-end a))))
               (pango_attribute_destroy a)
               (cons mark (loop (ptr-ref l _pointer 1)))]
            [else '()])))
  (when all (g_slist_free all))
  (define (range type)
    (define those (filter (lambda (m) (and (= (car m) type) (< (cadr m) (caddr m)))) marks))
    (and (pair? those) (cons (apply min (map cadr those)) (apply max (map caddr those)))))
  (define r (or (range PANGO_ATTR_BACKGROUND) (range PANGO_ATTR_WEIGHT)))
  (define (characters n) (bytes-utf-8-length bytes #\? 0 n))
  (if (and r (not (equal? r (cons 0 end))))
      (values (characters (car r)) (- (characters (cdr r)) (characters (car r))))
      (values cursor 0)))

(define (window-size gw)
  (define w (gtk_widget_get_width (gwin-area gw))) (define h (gtk_widget_get_height (gwin-area gw)))
  (if (and (positive? w) (positive? h)) (values w h) (values (gwin-w gw) (gwin-h gw))))

(define (present! gw bm damage)
  (unless (gwin-closed? gw) (keep-frame! (gwin-store gw) (gwin-area gw) bm damage)))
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
  (define src (cairo_image_surface_create_for_data (frame-pointer f) CAIRO_FORMAT_ARGB32 dw dh (frame-stride f)))
  (define cr (cairo_create (store-surface st)))      ; whose units are pixels, as the source's are
  (cairo_set_operator cr CAIRO_OPERATOR_SOURCE)
  (cairo_set_source_surface cr src 0.0 0.0)
  (cairo_pattern_set_filter (cairo_get_source cr) CAIRO_FILTER_NEAREST)
  (for ([d (in-list (if whole? (list (rect 0 0 (/ dw s) (/ dh s))) damage))])
    (define x0 (floor (* (rect-x d) s))) (define y0 (floor (* (rect-y d) s)))
    (define x1 (ceiling (* (+ (rect-x d) (rect-w d)) s))) (define y1 (ceiling (* (+ (rect-y d) (rect-h d)) s)))
    (cairo_rectangle cr (exact->inexact x0) (exact->inexact y0) (exact->inexact (- x1 x0)) (exact->inexact (- y1 y0))))
  (cairo_fill cr)
  (cairo_destroy cr)
  (cairo_surface_destroy src)
  (gtk_widget_queue_draw area)
  (end-atomic))

(define (request-frame! gw)
  (unless (gwin-closed? gw)
    (call-as-atomic
     (lambda ()
       (unless (gwin-tick-id gw)   ; one already waits for the frame clock
         (set-gwin-tick-id! gw (gtk_widget_add_tick_callback (gwin-area gw) (gwin-tick gw) #f #f)))))))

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
    (let ([a (bridge-of gw)]) (when a (accesskit-close! a)))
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
             [else ;; the field has lost the focus already, so what the input method still says would go to the next one
                   (set-gwin-muted?! gw #t)
                   (gtk_im_context_reset (gwin-im gw))
                   (gtk_im_context_focus_out (gwin-im gw))
                   (gtk_event_controller_key_set_im_context (gwin-key gw) #f)
                   (set-gwin-composing?! gw #f)
                   (set-gwin-muted?! gw #f)])))))
;; Before a press is told, as GTK's own text field does: the input method commits or gives up its composition while the field
;; it is for still has the focus, and its events come before the press.
(define (end-composition! gw)
  (when (and (gwin-input? gw) (gwin-composing? gw)) (gtk_im_context_reset (gwin-im gw))))

;; An input method learns and suggests what is typed: it is told of a password (rally #339). An on-screen keyboard hears of
;; it too. Other programs do not see a window's keys on Wayland; on X11 there is no way to keep them out.
(define GTK_INPUT_PURPOSE_FREE_FORM 0) (define GTK_INPUT_PURPOSE_PASSWORD 8)
(define GTK_INPUT_HINT_NONE 0) (define GTK_INPUT_HINT_PRIVATE 2048)
(define (set-secure-input! gw on?)
  (unless (gwin-closed? gw)
    (call-as-atomic
     (lambda ()
       (set-int-property! (gwin-im gw) "input-purpose" (if on? GTK_INPUT_PURPOSE_PASSWORD GTK_INPUT_PURPOSE_FREE_FORM))
       (set-int-property! (gwin-im gw) "input-hints" (if on? GTK_INPUT_HINT_PRIVATE GTK_INPUT_HINT_NONE))))))

;; the type of every GAsyncReadyCallback here; its user data is a number
(define async-type (callback-type (_fun _pointer _pointer _intptr -> _void) (void)))

;; ---- the clipboard --------------------------------------------------------------------------------
(define (gdk-clipboard) (gdk_display_get_clipboard (gdk_display_get_default)))
;; A paste does not wait (rally #61): the answer reaches on-answer from the pump once GTK has it, however long the
;; clipboard's owner takes. What reads it (clip.rkt) runs atomically inside a GLib iteration, so it only files the answer;
;; what a drag still holds is asked for in the same way.
(define answers '())             ; (vector on-answer form raw), newest first
(define answers-sema (make-semaphore 0))
(define (answer-later! on-answer form raw)
  (set! answers (cons (vector on-answer form raw) answers))
  (semaphore-post answers-sema))
(define (deliver-answers!)
  (define ready (reverse answers))
  (set! answers '())
  (for ([a (in-list ready)])
    (semaphore-try-wait? answers-sema)
    (define form (vector-ref a 1))
    (call-with-decoded form (lambda () (and form (decoded form (vector-ref a 2))))
                       (lambda (value) ((vector-ref a 0) (and value form) value)))))

(define system-clipboard
  (clipboard
   (lambda (wanted on-answer)
     (call-as-atomic
      (lambda ()
        (read-forms! (clipboard-source (gdk-clipboard)) wanted (lambda (form raw) (answer-later! on-answer form raw))))))
   (lambda (c)
     (define made (made-parts c))
     (call-as-atomic
      (lambda ()
        (define content (made->content made #f))
        (gdk_clipboard_set_content (gdk-clipboard) content)
        (g_object_unref content))))
   (lambda (on-forms)
     (on-forms (call-as-atomic (lambda () (formats->forms (gdk_clipboard_get_formats (gdk-clipboard)))))))))

;; ---- drag and drop ----------------------------------------------------------------------------------
;; The data is read as the drag comes over the window, so that a target can say whether it takes it. Until it has come,
;; the drag is refused, and a drop waits.
(define (drag-enters! gw drop x y)
  (when (gwin-visit gw) (visit-over! gw))
  (g_object_ref drop)
  (define v (visit drop 'reading x y #f #f 0 #f))
  (set-gwin-visit! gw v)
  (define (known! data)
    (when (eq? (gwin-visit gw) v)   ; it may have gone
      (set-visit-data! v data)
      (if (visit-dropped? v) (ask-drop! gw v) (ask-over! gw v))))
  (if (own-drop? drop) (known! 'own) (read-drop! drop (lambda (wanted folder on-answer) (read-visit! v wanted on-answer)) known!)))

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
  (set-visit-done! v (box action))
  (close-visit! v))
;; Its other application stops answering once the drop is finished, so that waits for what a target asked for.
(define (close-visit! v)
  (when (and (visit-done v) (zero? (visit-reads v)))
    (when (visit-dropped? v) (gdk_drop_finish (visit-drop v) (action->mask (unbox (visit-done v)))))
    (g_object_unref (visit-drop v))))
;; For request-drag-data. A target that asks when the drag has gone gets nothing.
(define (read-visit! v wanted on-answer)
  (call-as-atomic
   (lambda ()
     (cond
       [(visit-done v) (answer-later! on-answer #f #f)]
       [else
        (set-visit-reads! v (add1 (visit-reads v)))
        (read-forms! (drop-source (visit-drop v)) wanted
                     (lambda (form raw)
                       (answer-later! on-answer form raw)
                       (set-visit-reads! v (sub1 (visit-reads v)))
                       (close-visit! v)))]))))

;; The drag one of our windows handed out: (cons gw GdkDrag), or #f. There is one pointer to drag with.
(define outgoing #f)
(define (begin-drag! gw data actions picture)
  (define made (made-parts (drag-data-clip data)))
  (call-as-atomic
   (lambda ()
     (define click (gwin-click gw))
     (define drag
       (and (not outgoing) (not (gwin-closed? gw)) (gwin-native-surface gw) (gtk_gesture_is_active click)   ; a button is down
            (begin-gdk-drag! (gwin-native-surface gw) (gtk_gesture_get_device click) made actions picture)))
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

;; ---- what the desktop says of looks: the settings portal, and GTK's settings ---------------------
;; What the portal says is read as the window system starts, and heard of as it changes; GTK's own settings are asked
;; each time, once there are any.
(define look (make-system-look))
(define portal-has (hash "color-scheme" 0 "contrast" 0 "accent-color" '()))    ; what each means when unset
(define (with-variant v proc) (begin0 (proc v) (g_variant_unref v)))
;; -> a number, a list of three, or #f for a type none of the keys has
(define (portal-value v)
  (define type (g_variant_get_type_string v))
  (cond [(equal? type "v") (with-variant (g_variant_get_variant v) portal-value)]
        [(equal? type "u") (g_variant_get_uint32 v)]
        [(equal? type "(ddd)") (for/list ([i 3]) (with-variant (g_variant_get_child_value v i) g_variant_get_double))]
        [else #f]))
(define (keep-portal-value! key held)
  (define v (with-variant held portal-value))
  (when v (set! portal-has (hash-set portal-has key v))))
(define (read-look)
  (define settings (gtk_settings_get_default))
  (define accent (hash-ref portal-has "accent-color"))
  (define-values (face size) (if settings (interface-font settings) (values #f #f)))
  (make-system-look #:scheme (if (eqv? (hash-ref portal-has "color-scheme") 1) 'dark 'light)   ; 0 none, 2 light
                    #:high-contrast? (eqv? (hash-ref portal-has "contrast") 1)
                    ;; a colour out of range is the portal's word for none
                    #:accent (and (pair? accent) (andmap (lambda (c) (<= 0 c 1)) accent) (apply unit-rgb->hex accent))
                    #:font-face face
                    #:text-scale (if size (max 1/2 (min 4 (/ size usual-text-size))) 1)
                    #:reduced-motion? (and settings (not (gtk-setting settings "gtk-enable-animations" _gboolean)))))
;; The interface font's family, and its size in pixels or #f: its points at the resolution text has, which is how GNOME's
;; "Large Text" comes. So Rally's text is as large as the other applications'.
(define (interface-font settings)
  (define name (gtk-setting settings "gtk-font-name" _pointer))
  (cond
    [name
     (define d (pango_font_description_from_string name))
     (g_free name)
     (define size (/ (pango_font_description_get_size d) 1024))
     (define dpi (gtk-setting settings "gtk-xft-dpi" _int))              ; in 1024ths; -1 for the default
     (define family (pango_font_description_get_family d))
     (define px (cond [(zero? size) #f]
                      [(pango_font_description_get_size_is_absolute d) size]
                      [else (* size (/ (if (positive? dpi) (/ dpi 1024) 96) 72))]))
     (pango_font_description_free d)
     ;; the first of a list of families
     (values (and family (not (string=? family "")) (car (regexp-match #rx"^[^,]*" family))) px)]
    [else (values #f #f)]))
(define (look-again!)
  (define now (read-look))
  (unless (equal? now look) (set! look now) (post! (host-appearance now))))

(define dbus-type (callback-type (_fun _pointer _string _string _string _string _pointer _pointer -> _void) (void)))
(define (start-appearance!)
  (define bus (g_bus_get_sync G_BUS_TYPE_SESSION #f #f))
  (when bus
    ;; when nobody answers for the portal, asking for the other keys would only wait again
    (for/and ([key '("color-scheme" "contrast" "accent-color")])
      (define-values (reply portal?) (portal-read bus key))
      (when reply (with-variant reply (lambda (r) (keep-portal-value! key (g_variant_get_child_value r 0)))))
      portal?)
    (g_dbus_connection_signal_subscribe
     bus "org.freedesktop.portal.Desktop" "org.freedesktop.portal.Settings" "SettingChanged" "/org/freedesktop/portal/desktop"
     "org.freedesktop.appearance" 0
     (cb (lambda (conn sender path iface signal params data)
           (define key (with-variant (g_variant_get_child_value params 1) (lambda (v) (g_variant_get_string v #f))))
           (when (hash-has-key? portal-has key)
             (keep-portal-value! key (g_variant_get_child_value params 2))
             (look-again!)))
         dbus-type)
     #f #f))
  (define settings (gtk_settings_get_default))
  (when settings
    (for ([name '("gtk-font-name" "gtk-xft-dpi" "gtk-enable-animations")])
      (connect! settings (string-append "notify::" name) notify-type (lambda (s spec data) (look-again!)))))
  (set! look (read-look)))
;; -> the reply or #f, and whether there is a portal: one that lacks a key replies with an error of its own.
(define (portal-read bus key)
  (define-values (reply e)
    (g_dbus_connection_call_sync bus "org.freedesktop.portal.Desktop" "/org/freedesktop/portal/desktop"
                                 "org.freedesktop.portal.Settings" "Read"
                                 (g_variant_new_parsed (format "('org.freedesktop.appearance', '~a')" key))
                                 #f 0 1000 #f))
  (define name (and e (g_dbus_error_get_remote_error e)))
  (define own? (and name (regexp-match? #rx"^org[.]freedesktop[.]portal[.]Error[.]" (cast name _pointer _string/utf-8))))
  (when name (g_free name))
  (when e (g_error_free e))
  (values reply (or (and reply #t) own?)))

;; ---- accessibility: AccessKit's AT-SPI adapter, one per window -----------------------------------
(define bridges '())   ; (list gw evt pump! ak)
(define (attach-accessibility gw start!)
  (cond
    [(eq? (accesskit-available?) #t)
     (define-values (adapter evt pump! a)
       (make-accesskit-adapter (lambda (id action arg) (post! (host-accessibility-action gw id action arg)))
                               #:on-asked start!   ; pump! calls it, on the driver's thread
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
  (make-backend
   #:name 'gtk #:frame-kinds '() #:start! start!
   #:event-evt (lambda () (apply choice-evt the-glib-evt (event-queue-evt queue) (semaphore-peek-evt answers-sema)
                                  (map cadr bridges)))
   #:pump! (lambda ()
             (define closed retired)
             (run-ready!)
             (set! retired (remq* closed retired))
             (deliver-answers!)
             (for ([b (in-list bridges)]) ((caddr b)))
             (without-crossings (event-take! queue)))
   #:open-window open-window #:window-present! present! #:window-size window-size #:window-scale scale-of
   #:window-set-title! (lambda (gw s) (call-as-atomic (lambda () (gtk_window_set_title (gwin-window gw) s))))
   #:window-close! close! #:window-request-frame! request-frame!
   #:window-set-input-rect! set-input-rect! #:window-set-input-enabled! set-input-enabled!
   #:window-set-menu-bar! (lambda (gw menus) (void))
   #:window-attach-accessibility! attach-accessibility
   #:appearance (lambda () look)
   #:choose-file! choose-file! #:ask-choice! ask-choice!
   #:screens screens #:window-set-fullscreen! set-fullscreen!
   ;; cursor.rkt's names are CSS's, which are GTK's
   #:window-set-cursor! (lambda (gw shape)
                          (unless (gwin-closed? gw)
                            (call-as-atomic (lambda ()
                                              (for ([area (in-list (cons (gwin-area gw) (map gpop-area (gwin-popups gw))))])
                                                (gtk_widget_set_cursor_from_name area (symbol->string shape)))))))
   #:window-placement window-place #:window-to-front! to-front! #:window-begin-drag! begin-drag!
   #:window-answer-drag! answer-drag!
   #:popups (popup-surfaces popup-room popup-open! popup-place! (lambda (p) (values (car (gpop-at p)) (cdr (gpop-at p))))
                            popup-present! popup-close!)
   #:window-set-edited! #f #:window-set-file! #f #:window-resize! resize! #:window-set-secure-input! set-secure-input!
   #:services (list system-clipboard
                    (gtk-global-keys post!) (gtk-notifications post!) gtk-app-progress
                    ;; GNOME's panel is dark whatever the scheme
                    (gtk-tray post! (lambda () (or (eq? (system-look-scheme look) 'dark) (regexp-match? #rx"GNOME" (or (getenv "XDG_CURRENT_DESKTOP") "")))))
                    (gtk-print-service post! (lambda (gw) (and (not (gwin-closed? gw)) (gwin-window gw)))))
   #:capabilities (make-host-capabilities #:os 'linux #:native-menu-bar? #f)))
