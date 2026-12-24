#lang racket/base
;; Global shortcuts on Linux (layer 3; rally #361): the GlobalShortcuts portal, which GNOME (48 and later) and KDE have. The desktop
;; shows the person the shortcuts, who may change or refuse them.
;;
;;   (gtk-global-keys post!) -> the service the backend lists (tree/global-keys.rkt); post! queues a host event
;;
;; A session binds its shortcuts once, all together. So keys that are added in one event are bound after it, and a change later
;; closes the session and opens another with what is wanted then. The portal must know which program asks: a packaged one it knows,
;; another tells it the application's id, which must be the name of an installed .desktop file.
(require racket/string "ffi.rkt" "dbus.rkt" "../../tree/global-keys.rkt" (only-in "../../tree/service.rkt" program-id)
         (only-in "../../mechanisms/menu-bar.rkt" menu-label-text) (only-in "../native/backend.rkt" host-call))
(provide gtk-global-keys)

(define portal "org.freedesktop.portal.Desktop")
(define portal-path "/org/freedesktop/portal/desktop")
(define shortcuts "org.freedesktop.portal.GlobalShortcuts")

;; The XDG shortcuts specification's text for a chord: modifiers, and the key's xkb name.
(define key-names
  (hasheq 'enter "Return" 'escape "Escape" 'tab "Tab" 'backspace "BackSpace" 'delete "Delete" 'insert "Insert" 'left "Left"
          'right "Right" 'up "Up" 'down "Down" 'home "Home" 'end "End" 'page-up "Page_Up" 'page-down "Page_Down" 'menu "Menu" 'help "Help"))
(define (key-name key)
  (cond [(eqv? key #\space) "space"]
        [(and (char? key) (or (char-alphabetic? key) (char-numeric? key)) (char<? key #\u7F)) (string key)]
        [(char? key) (string-append "U" (string-upcase (number->string (char->integer key) 16)))]
        [else (hash-ref key-names key (lambda () (string-upcase (symbol->string key))))]))
(define (trigger chord)
  (if (pair? chord)
      (string-join (for/list ([k (in-list chord)])
                     (case k [(control) "CTRL"] [(alt) "ALT"] [(shift) "SHIFT"] [else (key-name k)]))
                   "+")
      (key-name chord)))

(define (gtk-global-keys post!)
  (define wanted (make-hash))      ; chord -> (cons title pressed)
  (define session #f)              ; the open session's path
  (define round 0)                 ; counts the bindings; an answer to an earlier one is too late
  (define planned? #f)
  (define set-up? #f)
  (define (later! thunk) (post! (host-call thunk)))

  (define (set-up!)
    (unless set-up?
      (set! set-up? #t)
      (define id (program-id))
      ;; a portal that has no registry, or knows the program already, says no, and that is no harm
      (when id
        (bus-call! portal portal-path "org.freedesktop.host.portal.Registry" "Register" (format "(~a, @a{sv} {})" (gv-string id)) void))
      (void (bus-listen! portal portal-path shortcuts "Activated"
                         (lambda (arguments)
                           (define from (gv-child arguments 0))
                           (define which (gv-child arguments 1))
                           (define-values (path name) (values (gv-text from) (gv-text which)))
                           (g_variant_unref from)
                           (g_variant_unref which)
                           (later! (lambda ()
                                     (when (equal? path session)
                                       (for ([(chord what) (in-hash wanted)] #:when (equal? (trigger chord) name)) ((cdr what)))))))))))

  ;; A portal's method answers with a Response signal from an object whose name is known before: on-results gets the string
  ;; session_handle of its results, or #f; or is not called when the person or the portal said no.
  (define (request! method arguments token on-results)
    (define path (format "~a/request/~a/~a" portal-path (string-replace (substring (bus-own-name) 1) "." "_") token))
    (define heard
      (bus-listen! portal path "org.freedesktop.portal.Request" "Response"
                   (lambda (arguments)
                     (define code (gv-child arguments 0))
                     (define results (gv-child arguments 1))
                     (define ok? (zero? (g_variant_get_uint32 code)))
                     (define handle (gv-lookup results "session_handle"))
                     (g_variant_unref code)
                     (g_variant_unref results)
                     (later! (lambda ()
                               (bus-ignore! heard)
                               (when ok? (on-results handle)))))))
    (bus-call! portal portal-path shortcuts method arguments
               (lambda (reply) (unless reply (later! (lambda () (bus-ignore! heard)))))))

  (define (close-session! path)
    (bus-call! portal path "org.freedesktop.portal.Session" "Close" #f void))
  (define (bind!)
    (set! planned? #f)
    (set! round (add1 round))
    (define this round)
    (when session (close-session! session) (set! session #f))
    (unless (zero? (hash-count wanted))
      (set-up!)
      (define token (format "rally~a" this))
      (request! "CreateSession" (format "({'handle_token': <'~a'>, 'session_handle_token': <'~a'>},)" token token) token
                (lambda (handle)
                  (cond
                    [(not handle) (void)]
                    [(= this round)
                     (set! session handle)
                     (define list-text
                       (string-join (for/list ([(chord what) (in-hash wanted)])
                                      (format "(~a, {'description': <~a>, 'preferred_trigger': <~a>})" (gv-string (trigger chord))
                                              (gv-string (menu-label-text (car what))) (gv-string (trigger chord))))
                                    ", "))
                     (define bind-token (string-append token "bind"))
                     (request! "BindShortcuts"
                               (format "(objectpath ~a, @a(sa{sv}) [~a], '', {'handle_token': <'~a'>})" (gv-string handle) list-text bind-token)
                               bind-token void)]
                    [else (close-session! handle)])))))
  (define (plan!) (unless planned? (set! planned? #t) (later! bind!)))

  (define has-portal 'unasked)
  (define (offered?)
    (when (eq? has-portal 'unasked)
      (define reply (bus-ask portal portal-path "org.freedesktop.DBus.Properties" "Get" (format "('~a', 'version')" shortcuts)))
      (when reply (g_variant_unref reply))
      (set! has-portal (and reply #t)))
    has-portal)
  (make-global-keys (lambda (chord title pressed)
                      (and (offered?)
                           (begin (hash-set! wanted chord (cons title pressed)) (plan!) #t)))
                    (lambda (chord) (hash-remove! wanted chord) (plan!))
                    offered?))
