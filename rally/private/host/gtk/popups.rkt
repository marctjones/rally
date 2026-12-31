#lang racket/base
;; Popups (layer 3, Linux only), each a surface of the system's own.
;;   gtk-popups                 what the backend gives for them
;;   (strip-popovers!)          takes away the look that GTK gives them, once
(require ffi/unsafe/atomic racket/math "ffi.rkt" "../native/backend.rkt" "../native/placement.rkt" "../../base/geom.rkt" "pointer.rkt"
         "loop.rkt" "gwin.rkt" "strips.rkt" "displays.rkt" "text-input.rkt")
(provide (struct-out gpop) gtk-window-popup-widgets gtk-window-popup-frames strip-popovers! popup-close! gtk-popups)

;; A GtkPopover without its look, its arrow and its own idea of when to close. GDK places it, on Wayland the compositor,
;; by popup-position's rules: flip, then slide. Its parent is the window and not the drawing area: what a popover hears,
;; its parents hear too, and the area would hear each press twice. A Wayland compositor takes no anchor outside the parent's
;; surface, so the parent of one whose anchor is on another popup, past the window's edge, is that popup.
;; parent: a gpop, or #f for the window; at: where it is and size: how large, in the window's content; margins: how much
;; further its area reaches on each side, (list left top right bottom); asked: what aim! was last told;
;; waiting: the popups on it that are shown when it has its new size.
(struct gpop (window parent popover area strips [at #:mutable] [size #:mutable] [margins #:mutable] [asked #:mutable] [waiting #:mutable] [open? #:mutable] callbacks) #:authentic)
(define (gtk-window-popup-widgets gw) (map gpop-popover (gwin-popups gw)))
(define (gtk-window-popup-frames gw)
  (for/list ([p (in-list (gwin-popups gw))]) (let ([st (gpop-strips p)]) (list (strips-wide st) (strips-high st) (strips-scale st)))))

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

;; A tenth of the display's height is for the desktop's panels, of which GTK 4 does not say how high they are: GTK closes a popup that they
;; leave too little room for.
(define (popup-room gw)
  (define r (placement-screen (window-place gw)))
  (values (rect-w r) (* 9/10 (rect-h r))))
;; Whether a popup so high may have room neither below its anchor nor above it. GTK does not slide one there: it cuts it, finds it too small
;; and closes it. The larger side is almost half of the display, and the panels take of that.
(define (needs-to-slide? gw h)
  (> h (* 2/5 (rect-h (placement-screen (window-place gw))))))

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
       (define shown (new-strips #f))
       (define area (strips-area shown))
       (define parent (parent-of gw anchor))
       (define p (gpop gw parent popover area shown '(0 . 0) '(0 . 0) '(0 0 0 0) '() '() #t callbacks))
       (gtk_widget_add_css_class popover "rally-popup")
       (gtk_popover_set_autohide popover #f)
       (gtk_popover_set_has_arrow popover #f)
       (gtk_widget_set_can_focus popover #f)
       (gtk_popover_set_child popover area)
       (gtk_widget_set_overflow (gtk_widget_get_parent area) GTK_OVERFLOW_VISIBLE)   ; the contents would cut the margins off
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
  ;; beside what it points to GTK slides a popup up and down, so a high one goes beside the point before the corner that it would have below
  (define slides? (and (not (eq? placement 'right)) (needs-to-slide? (gpop-window p) h)))
  (define-values (px py pw ph)
    (if slides?
        (values (if rtl? (+ x aw) (- x 1)) (+ y ah) 1 1)
        (values x y aw ah)))
  (gtk_popover_set_pointing_to popover (make-GdkRectangle (exact-round (+ left px)) (exact-round (+ top py))
                                                          (max 1 (exact-round pw)) (max 1 (exact-round ph))))
  (gtk_popover_set_position popover (cond [(not (or slides? (eq? placement 'right))) GTK_POS_BOTTOM] [rtl? GTK_POS_LEFT] [else GTK_POS_RIGHT]))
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

(define (popup-pixels! p wide high) (and (gpop-open? p) (strips-pixels! (gpop-strips p) wide high)))
(define (popup-present! p bm damage)
  (when (gpop-open? p) (show-frame! (gpop-strips p) bm damage)))
(define (popup-close! p #:with-another? [with-another? #f])
  (when (gpop-open? p)
    (set-gpop-open?! p #f)
    (define gw (gpop-window p))
    ;; GTK wants them gone first. The driver may not know yet, and draw on one
    (for ([q (in-list (popups-on p))]) (popup-close! q #:with-another? #t))
    (set-gwin-popups! gw (remq p (gwin-popups gw)))
    (call-as-atomic (lambda ()
                      (gtk_popover_popdown (gpop-popover p))
                      (gtk_widget_unparent (gpop-popover p))))
    (define free! (drop-strips! (gpop-strips p)))
    (unless with-another? (retire! free!))
    (retire! (gpop-callbacks p))))

;; For make-backend.
(define gtk-popups
  (popup-surfaces popup-room popup-open! popup-place! (lambda (p) (values (car (gpop-at p)) (cdr (gpop-at p))))
                  popup-pixels! popup-present! popup-close!))
