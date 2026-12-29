#lang racket/base
;; Notifications on Linux (layer 3; rally #361, #570): the desktop's notification server, org.freedesktop.Notifications, or its
;; notification portal. A program in a sandbox reaches the server only when its package says so, and the portal always. Another
;; program has the server first: it says when a notification was closed, and the portal does not.
;;
;;   (gtk-notifications post! #:sandboxed? (sandboxed?)) -> the service the backend lists (mechanisms/notifications.rkt); post! queues a
;;                                                          host event
(require racket/string "ffi.rkt" "dbus.rkt" "../../mechanisms/notifications.rkt" (only-in "../../tree/service.rkt" program-id program-name)
         (only-in "../native/backend.rkt" host-call))
(provide gtk-notifications)

;; Whether this program runs in a Flatpak or a Snap
(define (sandboxed?) (or (file-exists? "/.flatpak-info") (and (getenv "SNAP") #t)))
;; What makes a notifications, as mechanisms/notifications.rkt says
(struct way (show! withdraw! offered?))
(define (gtk-notifications post! #:sandboxed? [sandboxed? (sandboxed?)])
  (define ways (if sandboxed? (list (by-portal post!) (by-server post!)) (list (by-server post!) (by-portal post!))))
  (define found #f)                      ; the first that is there; none is looked for again
  (define (the-way)
    (unless found (set! found (for/first ([w (in-list ways)] #:when ((way-offered? w))) w)))
    found)
  (make-notifications (lambda (key title body buttons answer!)
                        (define w (the-way))
                        (and w ((way-show! w) key title body buttons answer!)))
                      (lambda (key) (define w (the-way)) (when w ((way-withdraw! w) key)))
                      (lambda () (and (the-way) #t))))

;; ---- the portal ------------------------------------------------------------------------------------------

;; A notification is known by the program's key, and what is pressed by the name of an action: "open", or a button's index.
(define notification-portal "org.freedesktop.portal.Notification")
(define (by-portal post!)
  (define shown (make-hash))             ; key -> its answer!
  (define listening? #f)
  (define (listen!)
    (unless listening?
      (set! listening? #t)
      (void (bus-listen! portal portal-path notification-portal "ActionInvoked"
                         (lambda (arguments)
                           (define-values (first second) (values (gv-child arguments 0) (gv-child arguments 1)))
                           (define-values (key pressed) (values (gv-text first) (gv-text second)))
                           (g_variant_unref first)
                           (g_variant_unref second)
                           (post! (host-call (lambda ()
                                               (define answer! (hash-ref shown key #f))
                                               (when answer!
                                                 (withdraw! key)      ; some desktops leave it
                                                 (answer! (or (string->number pressed) 'open)))))))))))
  (define (show! key title body buttons answer!)
    (listen!)
    (hash-set! shown key answer!)
    (bus-call! portal portal-path notification-portal "AddNotification"
               (format "(~a, {'title': <~a>, 'body': <~a>, 'default-action': <'open'>~a})" (gv-string key) (gv-string title) (gv-string body)
                       (if (null? buttons)
                           ""
                           (format ", 'buttons': <[~a]>"
                                   (string-join (for/list ([b (in-list buttons)] [i (in-naturals)])
                                                  (format "{'label': <~a>, 'action': <'~a'>}" (gv-string b) i))
                                                ", "))))
               (lambda (reply)
                 (unless reply
                   (post! (host-call (lambda ()
                                       (when (eq? answer! (hash-ref shown key #f))
                                         (hash-remove! shown key)
                                         (answer! 'gone))))))))
    #t)
  (define (withdraw! key)
    (hash-remove! shown key)
    (bus-call! portal portal-path notification-portal "RemoveNotification" (format "(~a,)" (gv-string key)) void))
  (way show! withdraw! (lambda () (portal-has? notification-portal))))

;; ---- the server ------------------------------------------------------------------------------------------

;; It gives each a number, which comes with its answer. What is asked of one before that waits for it.
(define server "org.freedesktop.Notifications")
(define server-path "/org/freedesktop/Notifications")

(define (plain->markup s)
  (string-replace (string-replace (string-replace s "&" "&amp;") "<" "&lt;") ">" "&gt;"))

;; number: the server's, or #f until it has answered; next: what to do with it then, given it
(struct shown (key [answer! #:mutable] [number #:mutable] [next #:mutable]))
(define (by-server post!)
  (define all '())                       ; the shown ones
  (define (later! thunk) (post! (host-call thunk)))
  (define (forget! s) (set! all (remq s all)))
  (define (numbered n) (for/first ([s (in-list all)] #:when (eqv? n (shown-number s))) s))
  (define (with-number s proc)
    (if (shown-number s) (proc (shown-number s)) (set-shown-next! s proc)))

  (define listening? #f)
  (define (listen!)
    (unless listening?
      (set! listening? #t)
      ;; both signals begin with the notification's number
      (define (on signal heard)
        (void (bus-listen! server server-path server signal
                           (lambda (arguments)
                             (define-values (first second) (values (gv-child arguments 0) (gv-child arguments 1)))
                             (define n (g_variant_get_uint32 first))
                             (define what (and (equal? (g_variant_get_type_string second) "s") (gv-text second)))
                             (g_variant_unref first)
                             (g_variant_unref second)
                             (later! (lambda ()
                                       (define s (numbered n))
                                       (when s
                                         (forget! s)
                                         ((shown-answer! s) (heard what)))))))))
      (on "ActionInvoked" (lambda (what) (or (string->number what) 'open)))
      (on "NotificationClosed" (lambda (what) 'gone))))

  (define (send! s replaced title body buttons)
    (define actions
      (append (if (memq 'actions (capabilities)) (list "default" "") '())
              (if (memq 'actions (capabilities))
                  (for*/list ([(b i) (in-parallel (in-list buttons) (in-naturals))] [text (in-list (list (number->string i) b))]) text)
                  '())))
    (define id (program-id))
    (bus-call! server server-path server "Notify"
               (format "(~a, uint32 ~a, '', ~a, ~a, @as [~a], @a{sv} {~a}, int32 -1)"
                       (gv-string (or (program-name) "")) replaced (gv-string title)
                       (gv-string (if (memq 'body-markup (capabilities)) (plain->markup body) body))
                       (string-join (map gv-string actions) ", ")
                       (if id (format "'desktop-entry': <~a>" (gv-string id)) ""))
               (lambda (reply)
                 (define v (and reply (gv-child reply 0)))
                 (define n (and v (g_variant_get_uint32 v)))
                 (when v (g_variant_unref v))
                 (later! (lambda ()
                           (define next (shown-next s))
                           (set-shown-next! s #f)
                           (set-shown-number! s n)
                           (cond [(not n) (forget! s) ((shown-answer! s) 'gone)]
                                 [next (next n)]))))))

  (define (show! key title body buttons answer!)
    (cond
      [(offered?)
       (listen!)
       (define old (for/first ([s (in-list all)] #:when (equal? key (shown-key s))) s))
       (cond
         [old
          (set-shown-answer!! old answer!)
          (with-number old (lambda (n) (send! old n title body buttons)))]
         [else
          (define s (shown key answer! #f #f))
          (set! all (cons s all))
          (send! s 0 title body buttons)])
       #t]
      [else #f]))
  (define (withdraw! key)
    (define s (for/first ([s (in-list all)] #:when (equal? key (shown-key s))) s))
    (when s
      (with-number s (lambda (n)
                       (forget! s)
                       (bus-call! server server-path server "CloseNotification" (format "(uint32 ~a,)" n) void)))))

  (define known 'unasked)                ; what the server can do, symbols, or #f without one
  (define (capabilities)
    (when (eq? known 'unasked)
      (define reply (bus-ask server server-path server "GetCapabilities" #f))
      (set! known
            (and reply
                 (let ([names (gv-child reply 0)])
                   (begin0 (map string->symbol (gv-texts names))
                           (g_variant_unref names)
                           (g_variant_unref reply))))))
    known)
  (define (offered?) (and (capabilities) #t))
  (way show! withdraw! offered?))
