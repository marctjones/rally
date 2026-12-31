#lang racket/base
;; The desktop's look (layer 3, Linux only): what the settings portal says of colours, and GTK's settings of the font and motion.
;;   (start-appearance!)   reads it and hears of its changes, which come as host-appearance; (current-look)   the last one, a system-look
(require ffi/unsafe "ffi.rkt" "../native/backend.rkt" "../native/callback.rkt" "../../drawing/system-look.rkt" "loop.rkt")
(provide current-look start-appearance! on-look-change!)

;; What the portal says is read as the window system starts, and heard of as it changes; GTK's own settings are asked
;; each time, once there are any.
(define look (make-system-look))
(define (current-look) look)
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
;; proc is called, in atomic mode, when what the desktop says of looks has changed; for as long as the program runs
(define hearing '())
(define (on-look-change! proc) (set! hearing (cons proc hearing)))
(define (look-again!)
  (define now (read-look))
  (unless (equal? now look) (set! look now) (post! (host-appearance now)) (for ([proc (in-list hearing)]) (proc))))

(define dbus-type (callback-type (c-type "GDBusSignalCallback" (_fun _pointer _string _string _string _string _pointer _pointer -> _void)) (void)))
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
