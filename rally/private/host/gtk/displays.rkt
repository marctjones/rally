#lang racket/base
;; The displays, and where a window is on them (layer 3, Linux only): its size, full screen, and the front.
(require racket/math "ffi.rkt" "../native/backend.rkt" "../native/placement.rkt" "../../base/geom.rkt" ffi/unsafe/atomic "gwin.rkt")
(provide window-place resize! to-front! gtk-set-activation-token! present-window! screens set-fullscreen!)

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
