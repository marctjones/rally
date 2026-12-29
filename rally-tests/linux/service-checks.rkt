#lang racket/base
;; What the GTK backend asks of the desktop over D-Bus (rally #570, #494), with a stand-in for the desktop, fake-desktop.py. It needs
;; GTK's library and a session bus of its own, and no display: run by rally-tests/rally-linux-services-test.rkt.
;;
;;   racket service-checks.rkt KIND ...      the kinds fake-desktop.py is told to be
(require rackunit racket/list racket/match racket/port json racket/runtime-path
         "../../rally/private/host/gtk/notifications.rkt" "../../rally/private/host/gtk/keep-awake.rkt" "../../rally/private/host/gtk/ffi.rkt"
         "../../rally/private/mechanisms/notifications.rkt" "../../rally/private/tree/keep-awake.rkt" "../../rally/private/tree/service.rkt"
         "../../rally/private/tree/action.rkt" (only-in "../../rally/private/host/native/backend.rkt" host-call-thunk))
(define-runtime-path fake-desktop "fake-desktop.py")
(define python (or (find-executable-path "python3.12") (find-executable-path "python3")))

(define kinds (vector->list (current-command-line-arguments)))
(define-values (desktop out in _errors) (apply subprocess #f #f (current-error-port) python fake-desktop kinds))
(define said (make-channel))
(void (thread (lambda () (for ([line (in-lines out)]) (channel-put said (string->jsexpr line))))))
(define queue '())
(define (post! e) (set! queue (append queue (list e))))
(define (turn!)
  (let loop () (when (g_main_context_iteration (g_main_context_default) #f) (loop)))
  (define now queue)
  (set! queue '())
  (for ([e (in-list now)]) ((host-call-thunk e)))
  (sleep 0.005))
(define (wait what ready)
  (define end (+ (current-inexact-milliseconds) 30000))
  (let loop ()
    (turn!)
    (or (ready)
        (if (< (current-inexact-milliseconds) end) (loop) (error 'service-checks "nothing came: ~a" what)))))
(define (next what) (wait what (lambda () (sync/timeout 0 said))))
(define (tell! . words) (writeln* words) (flush-output in))
(define (writeln* words) (for ([w (in-list words)]) (write-string w in) (write-string " " in)) (newline in))
(check-equal? (next "the stand-in") '("ready"))

(define notes (gtk-notifications post! #:sandboxed? (and (memq 'sandboxed (map string->symbol kinds)) #t)))
(set-host-service-source! (lambda (_start?) (list notes gtk-keeper)) values)

(define heard '())
(define (hear what) (action what (symbol->string what) #:run (lambda () (set! heard (cons what heard)))))
(define report (notification "Export <1> 'done'" #:body "a & b" #:id 'export #:action (hear 'show) #:actions (list (hear 'open) (hear 'folder))))

(when (and (member "portal" kinds) (or (member "sandboxed" kinds) (not (member "server" kinds))))
  (test-case "notifications go through the portal in a sandbox, or where there is no server (#570)"
    (check-true (host-offers? 'notifications))
    (check-true (notify! report))
    (match (next "AddNotification")
      [(list "AddNotification" "export" said)
       (check-equal? said (hasheq 'title "Export <1> 'done'" 'body "a & b" 'default-action "open"
                                  'buttons (list (hasheq 'label "open" 'action "0") (hasheq 'label "folder" 'action "1"))))]
      [other (fail (format "~s" other))])
    (tell! "press" "export" "1")
    (wait "the button's action" (lambda () (pair? heard)))
    (check-equal? heard '(folder))
    (check-equal? (next "RemoveNotification") '("RemoveNotification" "export"))
    (set! heard '())
    (check-true (notify! report))
    (void (next "AddNotification again"))
    (tell! "press" "export" "open")
    (wait "the click's action" (lambda () (pair? heard)))
    (check-equal? heard '(show))
    (void (next "RemoveNotification"))
    (check-true (notify! report))
    (void (next "AddNotification a third time"))
    (withdraw-notification! report)
    (check-equal? (next "RemoveNotification") '("RemoveNotification" "export"))))

(when (and (member "server" kinds) (not (member "sandboxed" kinds)))
  (test-case "outside a sandbox notifications go to the server, also where there is a portal"
    (check-true (host-offers? 'notifications))
    (check-true (notify! report))
    (check-equal? (next "GetCapabilities") '("GetCapabilities"))
    (check-equal? (take (next "Notify") 5) '("Notify" "" 0 "" "Export <1> 'done'"))
    (withdraw-notification! report)
    (check-equal? (next "CloseNotification") '("CloseNotification" 7))))

(when (null? (remove "sandboxed" kinds))
  (test-case "with neither, there are none, and nothing is kept awake"
    (check-false (host-offers? 'notifications))
    (check-false (notify! report))
    (check-false (host-offers? 'keep-awake))
    (check-false (keep-awake! #:reason "Showing slides"))))

(when (member "portal" kinds)
  (test-case "the portal keeps the display on, or the computer awake, until each hold ends (#494)"
    (check-true (host-offers? 'keep-awake))
    (define show (keep-awake! #:reason "It's a show"))
    (check-equal? (next "Inhibit") (list "Inhibit" "" 12 (hasheq 'reason "It's a show")))
    (define export (keep-awake! #:reason "Exporting" #:display? #f))
    (check-equal? (next "Inhibit") (list "Inhibit" "" 4 (hasheq 'reason "Exporting")))
    (for ([_ 20]) (turn!))
    (let-sleep! show) (let-sleep! show)
    (check-equal? (next "Close") '("Close"))
    (let-sleep! export)
    (check-equal? (next "Close") '("Close")))
  (test-case "the end of a custodian ends its hold, and one that ends before the desktop has answered is ended then"
    (define c (make-custodian))
    (parameterize ([current-custodian c]) (void (keep-awake! #:reason "In a part")))
    (custodian-shutdown-all c)
    (check-equal? (car (next "Inhibit")) "Inhibit")
    (check-equal? (next "Close") '("Close"))))

(when (and (member "screensaver" kinds) (not (member "portal" kinds)))
  (test-case "without a portal the screen saver's service keeps the display on, and nothing the computer alone"
    (check-true (host-offers? 'keep-awake))
    (define show (keep-awake! #:reason "Showing slides"))
    (check-equal? (cddr (next "Inhibit")) '("Showing slides"))
    (for ([_ 20]) (turn!))
    (let-sleep! show)
    (check-equal? (next "UnInhibit") '("UnInhibit" 7))
    (check-false (keep-awake! #:reason "Exporting" #:display? #f))))

(close-output-port in)
(subprocess-wait desktop)
