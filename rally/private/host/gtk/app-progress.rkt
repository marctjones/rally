#lang racket/base
;; Progress on the taskbar icon on Linux (layer 3; rally #361): the signal of Unity's launcher, which KDE and Ubuntu's dock hear and
;; plain GNOME does not. The one that hears it owns the name com.canonical.Unity. It knows the program by its .desktop file, and has
;; nothing for work with no end in sight, which then shows no bar.
;;
;;   gtk-app-progress    the service the backend lists (tree/app-progress.rkt)
(require "ffi.rkt" "dbus.rkt" "../../tree/app-progress.rkt" (only-in "../../tree/service.rkt" program-id))
(provide gtk-app-progress)

(define (show! value)
  (define id (program-id))
  (when id
    (bus-signal! "/com/canonical/unity/launcherentry/1" "com.canonical.Unity.LauncherEntry" "Update"
                 (format "(~a, @a{sv} {'progress': <double ~a>, 'progress-visible': <~a>})" (gv-string (format "application://~a.desktop" id))
                         (if (real? value) (real->double-flonum value) 0.0) (if (real? value) "true" "false")))))

(define (offered?)
  (define reply
    (and (program-id)
         (bus-ask "org.freedesktop.DBus" "/org/freedesktop/DBus" "org.freedesktop.DBus" "NameHasOwner" "('com.canonical.Unity',)")))
  (and reply
       (let ([v (gv-child reply 0)])
         (begin0 (g_variant_get_boolean v)
                 (g_variant_unref v)
                 (g_variant_unref reply)))))

(define gtk-app-progress (make-app-progress show! offered?))
