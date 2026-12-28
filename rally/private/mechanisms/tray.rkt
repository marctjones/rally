#lang racket/base
;; The tray icon (layer 2; rally #361): the program's icon in the menu bar (macOS), the notification area (Windows) or the panel
;; (Linux), for one that goes on with no window.
;;
;;   (set-tray! (tray #:icon 'note #:title "Notes" #:menu (list new-note menu-separator quit)))
;;       -> #t, or #f when the desktop has no place for one
;;   (set-tray! #f)
;;   (host-offers? 'tray)
;;
;; icon    an icon's name (icon.rkt), which is drawn in the colour that is read there, or a picture (picture.rkt) as it is
;; title   what the pointer over it says, and assistive technology
;; menu    a menu's entries (menu-bar.rkt): actions, commands, separators, submenus and signals of entries. It follows them
;; action  what a click runs; the menu is then for the other button. Without one a click opens the menu
;;
;; A host service (tree/service.rkt): a tray-service, made of
;;   (show! icon title items click? press!) -> whether it shows; items are menu-bar.rkt's as commands; called again with what
;;       changed. (press! what) is for the interface thread, to be queued as a host-call: a command's action, or 'click
;;   (hide!)
;;   (offered?)
;; For the hosts: (tray-icon-picture icon size color) -> the picture to show, a name's drawn size x size
(require "../base/contract.rkt" "../tree/service.rkt" "../tree/action.rkt" "../tree/signal.rkt" "menu-bar.rkt" "../drawing/picture.rkt"
         (only-in "../drawing/icon.rkt" icon-name? draw-icon!) (only-in "../drawing/gfx.rkt" render-picture) (only-in "../drawing/color.rkt" color/c)
         (only-in "../tree/owner.rkt" check-program))
(define icon/c (or/c icon-name? picture?))
(provide
 (contract-out
  [tray (->* (#:icon icon/c #:title string?) (#:menu list? #:action (or/c #f action?)) tray?)]
  [tray? (-> any/c boolean?)]
  [set-tray! (-> (or/c #f tray?) boolean?)]
  [make-tray-service (->* ((-> icon/c string? list? boolean? (-> any/c any) boolean?) (-> any)) ((-> boolean?)) tray-service?)]
  [memory-tray (-> tray-service?)]
  [tray-service? (-> any/c boolean?)]
  [tray-icon-picture (-> icon/c exact-positive-integer? color/c picture?)]
  [headless-tray-menu (-> (or/c #f list?))]
  [headless-click-tray! (->* () ((or/c #f action?)) boolean?)]))

;; menu: a bar-menu, which has checked the entries
(struct tray* (icon title menu action) #:transparent #:property prop:object-name (lambda (t) 'tray))
(define tray? tray*?)
(define (tray #:icon icon #:title title #:menu [menu '()] #:action [action #f])
  (tray* icon title (apply bar-menu title menu) action))

;; items: what shows now, or #f; press!: what it runs; stop: ends the following of the menu's signals
(struct tray-service (show! hide! offered? [items #:mutable] [press! #:mutable] [stop #:mutable])
  #:property prop:host-service (lambda (s) (and ((tray-service-offered? s)) 'tray)))
(define (make-tray-service show! hide! [offered? (lambda () #t)]) (tray-service show! hide! offered? #f void void))
(define (memory-tray) (make-tray-service (lambda (icon title items click? press!) #t) void))

(define (clear! s)
  ((tray-service-stop s))
  (set-tray-service-stop! s void)
  (when (tray-service-items s)
    (set-tray-service-items! s #f)
    ((tray-service-hide! s))))

(define (set-tray! t)
  (check-program 'set-tray!)
  (define s (host-service tray-service? #:start? (and t #t)))
  (cond
    [(not s) #f]
    [(not t) (clear! s) #t]
    [else
     (define click (tray*-action t))
     (define press!
       (host-callback (lambda (what)
                        (cond [(not (eq? what 'click)) (what)]
                              [click (click)]))))
     (define items (computed (lambda () (bar-menu*-items (car (menu-bar*-menus (menu-bar-commands (menu-bar (tray*-menu t)))))))))
     (define (show! now)
       (define shown? ((tray-service-show! s) (tray*-icon t) (tray*-title t) now (and click #t) press!))
       (set-tray-service-items! s (and shown? now))
       shown?)
     ((tray-service-stop s))
     (set-tray-service-stop! s void)
     (define shown? (show! (signal-ref items)))
     (when shown?
       (set-tray-service-press!! s press!)
       (set-tray-service-stop! s (signal-observe! items show!)))
     shown?]))

(define (tray-icon-picture icon size color)
  (if (picture? icon) icon (render-picture size size (lambda (g) (draw-icon! g icon 0 0 size color)))))

;; The headless host: the menu as commands, or #f with no tray; and the person clicks the icon, or chooses act in its menu.
;; -> whether there is such a one, and it is enabled
(define (headless-tray-menu)
  (define s (host-service tray-service?))
  (and s (tray-service-items s)))
(define (headless-click-tray! [act #f])
  (define s (host-service tray-service?))
  (define items (and s (tray-service-items s)))
  (define what
    (and items
         (if act
             (for/first ([c (in-list (bar-items-commands items))] #:when (equal? act (menu-command*-action c))) (and (menu-command*-enabled? c) act))
             'click)))
  (when what ((tray-service-press! s) what))
  (and what #t))
