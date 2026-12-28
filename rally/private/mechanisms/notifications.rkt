#lang racket/base
;; Notifications (layer 2; rally #361): what the desktop shows the person while they are in another program.
;;
;;   (notify! (notification "Export finished" #:body "report.pdf" #:action show-file #:actions (list open-file)))
;;       -> #t when the desktop was given it, or #f when the host has none
;;   (withdraw-notification! n)
;;   (host-offers? 'notifications)
;;
;; action runs when the person clicks the notification, and each of actions is a button of it. All are actions (action.rkt), run as an
;; event of the program's, also when it has no window by then. The person may have turned them off, so nothing important may depend
;; on one.
;;
;; id, a symbol, is for one that follows another: it takes the place of the one with the same id.
;;
;; A host service (tree/service.rkt): a notifications, made of
;;   (show! key title body buttons answer!) -> whether the desktop was given it; key: a string, whose earlier one this replaces;
;;       buttons: their titles; (answer! choice) is for the interface thread, to be queued as a host-call, with choice
;;           'open     the person clicked the notification
;;           index     the button they pressed
;;           'only     they clicked it, and this system shows no buttons: action, or without one the first button's
;;           'gone     it was closed
;;   (withdraw! key)
;;   (offered?)        whether this program can show any now
(require "../base/contract.rkt" "../tree/service.rkt" "../tree/action.rkt" (only-in "menu-bar.rkt" menu-label-text))
(define choice/c (or/c 'open 'only 'gone exact-nonnegative-integer?))
(provide
 (contract-out
  [notification (->* (string?) (#:body string? #:action (or/c #f action?) #:actions (listof action?) #:id (or/c #f symbol?)) notification?)]
  [notification? (-> any/c boolean?)]
  [notification-title (-> notification? string?)]
  [notification-body (-> notification? string?)]
  [notification-action (-> notification? (or/c #f action?))]
  [notification-actions (-> notification? (listof action?))]
  [notification-id (-> notification? (or/c #f symbol?))]
  [notify! (-> notification? boolean?)]
  [withdraw-notification! (-> notification? void?)]
  [make-notifications (->* ((-> string? string? string? (listof string?) (-> choice/c any) boolean?) (-> string? any)) ((-> boolean?)) notifications?)]
  [memory-notifications (-> notifications?)]
  [notifications? (-> any/c boolean?)]
  [headless-notifications (-> (listof notification?))]
  [headless-click-notification! (->* (notification?) ((or/c #f action?)) boolean?)]))

;; key: names it to the desktop. One without an id has a key no other has, nor one left from an earlier run.
(struct notification* (title body action actions id key) #:transparent #:property prop:object-name (lambda (n) 'notification))
(define notification? notification*?)
(define notification-title notification*-title)
(define notification-body notification*-body)
(define notification-action notification*-action)
(define notification-actions notification*-actions)
(define notification-id notification*-id)
(define count 0)
(define (fresh-key)
  (set! count (add1 count))
  (format "~a-~a" (current-inexact-milliseconds) count))
(define (notification title #:body [body ""] #:action [action #f] #:actions [actions '()] #:id [id #f])
  (notification* title body action actions id (if id (symbol->string id) (fresh-key))))

;; shown: the notifications the desktop has, newest first, each a held
(struct notifications (show! withdraw! offered? [shown #:mutable])
  #:property prop:host-service (lambda (s) (and ((notifications-offered? s)) 'notifications)))
(define (make-notifications show! withdraw! [offered? (lambda () #t)]) (notifications show! withdraw! offered? '()))
(define (memory-notifications) (make-notifications (lambda (key title body buttons answer!) #t) void))

;; open: what a click runs, or #f; buttons: what each runs. All are events of the program's
(struct held (note open buttons))
(define (held-of s key)
  (for/first ([h (in-list (notifications-shown s))] #:when (equal? key (notification*-key (held-note h)))) h))
(define (forget! s key)
  (set-notifications-shown! s (remq (held-of s key) (notifications-shown s))))

;; A choice for one that is gone is for one from an earlier run, or came twice.
(define (answer! s key choice)
  (define h (held-of s key))
  (when h
    (forget! s key)
    (define buttons (held-buttons h))
    (define run
      (case choice
        [(open) (held-open h)]
        [(only) (or (held-open h) (and (pair? buttons) (car buttons)))]
        [(gone) #f]
        [else (and (< choice (length buttons)) (list-ref buttons choice))]))
    (when run (run))))

(define (notify! n)
  (define s (host-service notifications? #:start? #t))
  (define key (notification*-key n))
  (define action (notification-action n))
  (define given?
    (and s
         ((notifications-show! s) key (notification-title n) (notification-body n)
                                  (for/list ([a (in-list (notification-actions n))]) (menu-label-text (action-title a)))
                                  (lambda (choice) (answer! s key choice)))))
  (when given?
    (forget! s key)
    (set-notifications-shown! s (cons (held n (and action (host-callback action)) (map host-callback (notification-actions n)))
                                      (notifications-shown s))))
  given?)

(define (withdraw-notification! n)
  (define s (host-service notifications?))
  (define key (notification*-key n))
  (when (and s (held-of s key))
    (forget! s key)
    ((notifications-withdraw! s) key))
  (void))

;; The headless host: what the desktop shows, oldest first; and the person clicks one, or its button for act.
;; -> whether it showed, with such a button
(define (headless-notifications)
  (define s (host-service notifications?))
  (if s (reverse (map held-note (notifications-shown s))) '()))
(define (headless-click-notification! n [act #f])
  (define s (host-service notifications?))
  (define key (notification*-key n))
  (define h (and s (held-of s key)))
  (define choice
    (and h
         (if act
             (for/first ([a (in-list (notification-actions (held-note h)))] [i (in-naturals)] #:when (equal? a act)) i)
             'open)))
  (when choice (answer! s key choice))
  (and choice #t))
