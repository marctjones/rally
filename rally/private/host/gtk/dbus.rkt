#lang racket/base
;; The session's D-Bus for the host services on Linux (layer 3; rally #361). GLib's loop, which the backend turns, brings the answers
;; and the signals; both are heard in atomic mode, so a service queues a host-call and does its work there.
;;
;;   (session-bus) -> the connection or #f       asked for once
;;   (bus-call! name path interface method arguments on-reply)    never waits; (on-reply reply) with the reply, a GVariant tuple
;;       that is freed after, or #f when it failed. arguments: a tuple in GVariant's text form, as "('a', uint32 1)", or #f
;;   (bus-ask name path interface method arguments) -> reply or #f    waits, one second at most; the caller's to free
;;   (bus-listen! name path interface signal on-signal) -> id     (on-signal arguments); path #f: any
;;   (bus-ignore! id)
;;   (bus-has? name) -> whether somebody owns the name now; one second at most
;;   (portal-has? interface) -> whether the desktop's portal, at portal and portal-path, has this interface; asked for once
;;   (bus-own-name) -> string                    this connection's name on the bus
;;   (bus-serve! path xml interface on-call property) -> id    an object others call, as the interface of this name in the introspection
;;       xml; (on-call method arguments) -> the reply, a tuple's text, or #f for an empty one; (property name) -> its text
;;   (bus-unserve! id)
;;   (bus-signal! path interface signal arguments)    says it to all; arguments: a tuple's text, or #f
;;   (gv-string s)                               s as GVariant text
;;   (gv-child v i)                              a child: a reference of the caller's
;;   (gv-lookup dictionary key) -> the value's text or #f, for a string in an a{sv}
;;   (gv-text v)                                 a string's text
;;   (gv-count v)                                how many children
;;   (gv-texts v)                                the texts of an array of strings
(require ffi/unsafe "ffi.rkt" "../native/callback.rkt")
(provide session-bus bus-call! bus-ask bus-has? portal portal-path portal-has? bus-listen! bus-ignore! bus-own-name bus-serve! bus-unserve! bus-signal! gv-string gv-child gv-lookup gv-text gv-texts gv-count)

(define G_BUS_TYPE_SESSION 2)
(define-gio g_dbus_connection_call
  (_fun _pointer _string _string _string _string _pointer _pointer _int _int _pointer _fpointer _pointer -> _void))
(define-gio g_dbus_connection_call_finish (_fun _pointer _pointer (e : (_ptr io _pointer atomic-interior) = #f) -> (reply : _pointer) -> (values reply e)))
(define-gio g_dbus_connection_signal_unsubscribe (_fun _pointer _uint -> _void))
(define-gio g_dbus_connection_get_unique_name (_fun _pointer -> _string))
(define-glib g_variant_parse (_fun _pointer _string/utf-8 _pointer _pointer (e : (_ptr io _pointer atomic-interior) = #f) -> (v : _pointer) -> (values v e)))
(define-glib g_variant_n_children (_fun _pointer -> _size))
(define-glib g_variant_lookup_value (_fun _pointer _string/utf-8 _pointer -> _pointer))

(define bus 'unasked)
(define (session-bus)
  (when (eq? bus 'unasked) (set! bus (g_bus_get_sync G_BUS_TYPE_SESSION #f #f)))
  bus)
(define (bus-own-name) (g_dbus_connection_get_unique_name (session-bus)))

(define (gv-string s)
  (define out (open-output-string))
  (write-char #\' out)
  (for ([c (in-string s)])
    (cond [(memv c '(#\' #\\)) (write-char #\\ out) (write-char c out)]
          [(char=? c #\nul) (write-char #\uFFFD out)]      ; a text of GVariant's has none, and GLib ends the program for one
          [(char<? c #\space) (fprintf out "\\u~a" (~hex4 (char->integer c)))]
          [else (write-char c out)]))
  (write-char #\' out)
  (get-output-string out))
(define (~hex4 n) (let ([s (number->string n 16)]) (string-append (make-string (- 4 (string-length s)) #\0) s)))

(define (parse text)
  (define-values (v e) (g_variant_parse #f text #f #f))
  (when e (g_error_free e))
  (or v (raise-arguments-error 'bus-call! "not a value in GVariant's text form" "text" text)))
(define (gv-text v) (g_variant_get_string v #f))
(define (gv-child v i) (g_variant_get_child_value v i))
(define (gv-count v) (g_variant_n_children v))
(define (gv-texts v)
  (for/list ([i (in-range (gv-count v))])
    (define c (gv-child v i))
    (begin0 (gv-text c) (g_variant_unref c))))
(define (gv-lookup dictionary key)
  (define v (g_variant_lookup_value dictionary key #f))
  (and v (begin0 (and (equal? (g_variant_get_type_string v) "s") (gv-text v)) (g_variant_unref v))))

;; A callback lives until its answer has come. Freeing it while C runs it is not possible, so the next call lets it go.
(define reply-type (callback-type (c-type "GAsyncReadyCallback" (_fun #:atomic? #t _pointer _pointer _pointer -> _void)) (void)))
(define waiting (make-hasheq))
(define answered '())
(define (bus-call! name path interface method arguments on-reply)
  (for ([k (in-list answered)]) (hash-remove! waiting k))
  (set! answered '())
  (define b (session-bus))
  (cond
    [b
     (define token (gensym))
     (define callback
       (foreign-callback (lambda (source result data)
                           (set! answered (cons token answered))
                           (define-values (reply e) (g_dbus_connection_call_finish source result))
                           (when e (g_error_free e))
                           (on-reply reply)
                           (when reply (g_variant_unref reply)))
                         reply-type))
     (hash-set! waiting token callback)
     (define v (and arguments (parse arguments)))
     (g_dbus_connection_call b name path interface method v #f 0 -1 #f callback #f)
     (when v (g_variant_unref v))]
    [else (on-reply #f)]))

(define (bus-ask name path interface method arguments)
  (define b (session-bus))
  (define v (and arguments (parse arguments)))
  (define-values (reply e)
    (if b (g_dbus_connection_call_sync b name path interface method v #f 0 1000 #f) (values #f #f)))
  (when e (g_error_free e))
  (when v (g_variant_unref v))
  reply)

(define (bus-has? name)
  (define reply (bus-ask "org.freedesktop.DBus" "/org/freedesktop/DBus" "org.freedesktop.DBus" "NameHasOwner" (format "(~a,)" (gv-string name))))
  (and reply
       (let ([v (gv-child reply 0)])
         (begin0 (g_variant_get_boolean v)
                 (g_variant_unref v)
                 (g_variant_unref reply)))))

(define portal "org.freedesktop.portal.Desktop")
(define portal-path "/org/freedesktop/portal/desktop")
(define portals (make-hash))   ; interface -> whether it is there
(define (portal-has? interface)
  (hash-ref! portals interface
             (lambda ()
               (define reply (bus-ask portal portal-path "org.freedesktop.DBus.Properties" "Get" (format "('~a', 'version')" interface)))
               (when reply (g_variant_unref reply))
               (and reply #t))))

(define signal-type (callback-type (c-type "GDBusSignalCallback" (_fun #:atomic? #t _pointer _string _string _string _string _pointer _pointer -> _void)) (void)))
(define listeners (make-hasheqv))   ; id -> its callback, kept for the process: a signal on its way may still call it
(define (bus-listen! name path interface signal on-signal)
  (define callback (foreign-callback (lambda (conn sender path interface signal arguments data) (on-signal arguments)) signal-type))
  (define id (g_dbus_connection_signal_subscribe (session-bus) name interface signal path #f 0 callback #f #f))
  (hash-set! listeners id callback)
  id)
(define (bus-ignore! id) (g_dbus_connection_signal_unsubscribe (session-bus) id))

;; ---- an object of ours -------------------------------------------------------------------------------------
(define-gio g_dbus_node_info_new_for_xml (_fun _string _pointer -> _pointer))
(define-gio g_dbus_node_info_lookup_interface (_fun _pointer _string -> _pointer))
(define-gio g_dbus_connection_register_object (_fun _pointer _string _pointer _pointer _pointer _pointer _pointer -> _uint))
(define-gio g_dbus_connection_unregister_object (_fun _pointer _uint -> _gboolean))
(define-gio g_dbus_method_invocation_return_value (_fun _pointer _pointer -> _void))
(define-gio g_dbus_method_invocation_return_dbus_error (_fun _pointer _string _string -> _void))
(define-gio g_dbus_error_quark (_fun -> _uint32))
(define-glib g_error_new_literal (_fun _uint32 _int _string -> _pointer))
(define G_DBUS_ERROR_FAILED 0)
(define-gio g_dbus_connection_emit_signal (_fun _pointer _string _string _string _string _pointer _pointer -> _gboolean))

(define call-type (callback-type (c-type "GDBusInterfaceMethodCallFunc" (_fun #:atomic? #t _pointer _string _string _string _string _pointer _pointer _pointer -> _void)) (void)))
(define property-type (callback-type (c-type "GDBusInterfaceGetPropertyFunc" (_fun #:atomic? #t _pointer _string _string _string _string _pointer _pointer -> _pointer)) #f))
;; What GLib calls for an object: called for a method, asked for a property; we have none that is set
(define-abi-fact VTABLE-SIZE 88 #:c "sizeof(GDBusInterfaceVTable)")
(define-abi-fact GET-PROPERTY-AT 8 #:c "offsetof(GDBusInterfaceVTable, get_property)")
(define served (make-hasheqv))   ; id -> its callbacks and their table, kept for the process: a call on its way may still come
(define (bus-serve! path xml interface on-call property)
  (define called
    (foreign-callback (lambda (conn sender path interface method arguments invocation data)
                        ;; the caller waits, so it is answered whatever happened
                        (define v (guarded 'failed (let ([text (on-call method arguments)]) (and text (parse text)))))
                        (cond
                          [(eq? v 'failed)
                           (g_dbus_method_invocation_return_dbus_error invocation "org.freedesktop.DBus.Error.Failed" "the program could not answer")]
                          [else
                           (g_dbus_method_invocation_return_value invocation v)
                           (when v (g_variant_unref v))]))
                      call-type))
  (define asked (foreign-callback (lambda (conn sender path interface name problem data)
                                    ;; GLib ends the program when there is neither a value nor an error
                                    (or (guarded #f (parse (property name)))
                                        (begin (ptr-set! problem _pointer (g_error_new_literal (g_dbus_error_quark) G_DBUS_ERROR_FAILED "the program could not answer"))
                                               #f)))
                                  property-type))
  (define table (malloc 'raw VTABLE-SIZE))
  (memset table 0 VTABLE-SIZE)
  (ptr-set! table _pointer called)
  (ptr-set! table _pointer 'abs GET-PROPERTY-AT asked)
  (define info (g_dbus_node_info_lookup_interface (g_dbus_node_info_new_for_xml xml #f) interface))
  (define id (g_dbus_connection_register_object (session-bus) path info table #f #f #f))
  (hash-set! served id (list called asked table))
  id)
(define (bus-unserve! id) (void (g_dbus_connection_unregister_object (session-bus) id)))
(define (bus-signal! path interface signal arguments)
  (define v (and arguments (parse arguments)))
  (when (session-bus) (void (g_dbus_connection_emit_signal (session-bus) #f path interface signal v #f)))
  (when v (g_variant_unref v)))
