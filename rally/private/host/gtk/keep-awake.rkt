#lang racket/base
;; Keeping the display on or the computer awake on Linux (layer 3; rally #494): the Inhibit portal, which a program in a sandbox reaches
;; too, and without one the older services that desktops have under names they share. A desktop with none of them keeps nothing awake.
;;
;;   gtk-keeper    the service the backend lists (tree/keep-awake.rkt)
(require "ffi.rkt" "dbus.rkt" "../../tree/keep-awake.rkt" (only-in "../../tree/service.rkt" program-id program-name))
(provide gtk-keeper)

;; An inhibition is asked for with one call, whose answer names it, and ended with another that names it. The answer is not waited
;; for: a hold that ends before it has come is ended when it comes.
(define (hold-with ask! end!)
  (define name #f)
  (define over? #f)
  (ask! (lambda (given)
          (cond [(not given) (void)] [over? (end! given)] [else (set! name given)])))
  (lambda ()
    (set! over? #t)
    (when name (end! name))))

(define inhibit "org.freedesktop.portal.Inhibit")
(define suspend 4) (define idle 8)   ; the portal's flags
(define (portal-hold! reason display?)
  (hold-with (lambda (named)
               (bus-call! portal portal-path inhibit "Inhibit"
                          (format "('', uint32 ~a, {'reason': <~a>})" (if display? (bitwise-ior suspend idle) suspend) (gv-string reason))
                          (lambda (reply) (named (and reply (first-of reply gv-text))))))
             (lambda (request) (bus-call! portal request "org.freedesktop.portal.Request" "Close" #f void))))

;; for the display; for the computer
(define services
  (hash #t '("org.freedesktop.ScreenSaver" "/org/freedesktop/ScreenSaver" "org.freedesktop.ScreenSaver")
        #f '("org.freedesktop.PowerManagement" "/org/freedesktop/PowerManagement/Inhibit" "org.freedesktop.PowerManagement.Inhibit")))
(define ((service-hold! name path interface) reason)
  (hold-with (lambda (named)
               (bus-call! name path interface "Inhibit" (format "(~a, ~a)" (gv-string (or (program-name) (program-id) "Rally")) (gv-string reason))
                          (lambda (reply) (named (and reply (first-of reply g_variant_get_uint32))))))
             (lambda (cookie) (bus-call! name path interface "UnInhibit" (format "(uint32 ~a,)" cookie) void))))
(define (first-of reply read)
  (define v (gv-child reply 0))
  (begin0 (read v) (g_variant_unref v)))

(define (service-there? display?) (bus-has? (car (hash-ref services display?))))
(define (hold! reason display?)
  (cond [(portal-has? inhibit) (portal-hold! reason display?)]
        [(service-there? display?) ((apply service-hold! (hash-ref services display?)) reason)]
        [else #f]))
(define gtk-keeper (make-keeper hold! (lambda () (or (portal-has? inhibit) (service-there? #t) (service-there? #f)))))
