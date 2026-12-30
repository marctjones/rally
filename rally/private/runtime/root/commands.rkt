#lang racket/base
;; What a menu, a shortcut or a right press does at an element: editing commands, and context menus.
(require "../../base/geom.rkt" "../../tree/element.rkt" "../../tree/action.rkt" (only-in "../../tree/request.rkt" call-at) "../../mechanisms/input.rkt" (only-in "../../mechanisms/accessibility.rkt" held-from-door?) (only-in "../../tree/paste-check.rkt" chosen-paste? call-as-paste call-as-hearing) (only-in "../../mechanisms/menu-bar.rkt" menu-separator) "../menu-service.rkt" "state.rkt" "route.rkt" "objects.rkt" "object-at.rkt" "offers.rkt" "overlays.rkt")
(provide root-perform! root-edits root-menus* context-menu!)

;; Runs what a menu item holds. An action that is a standard editing command goes first to the element with the
;; focus and up from it, or to from and up (what a context menu opened at); the action itself runs when none takes it.
;; For a door's client nothing is edited where it may only read, whatever menu or button the command came from.
(define (root-perform! r f #:from [from #f])
  (end-keys! r)
  (define edit (and (action? f) (action-edit f)))
  (define el (or (still-in r from) (root-focused r)))
  (define (go!)
    (unless (and edit el (or (held-from-door? el) (route! r el (make-edit-event edit))))
      (if el (call-as-hearing el (lambda () (perform f))) (perform f))))
  (call-at (or el (root-element r)) (lambda () (if (chosen-paste? f) (call-as-paste go!) (go!)))))

;; The editing commands that elements take now, as root-perform! offers them, each with whether there is anything
;; for it to do: the nearest element that takes one answers for it.
(define (root-edits r #:from [from #f])
  (define el (or (still-in r from) (root-focused r)))
  (for*/fold ([h (hasheq)]) ([a (in-list (if el (cons el (element-ancestors el)) '()))]
                             [(k ready?) (in-hash (call-hook a event edits element-type-edits (hasheq) #:check hash?))])
    (if (hash-has-key? h k) h (hash-set h k ready?))))

;; What a 'context-menu property asks for, as a menu element or #f: a list of actions and separators,
;; or a procedure, of nothing or of el, that gives a list, an element or #f. What a list becomes is the menu service's.
(define (context-menu-of r m el edits)
  (define v (cond [(not (procedure? m)) m]
                  [(procedure-arity-includes? m 0) (perform #:default #f #:element el #:name 'context-menu m)]
                  [else (perform #:default #f #:element el #:name 'context-menu m el)]))
  (cond [(not (or (pair? v) (element? v))) #f]
        [(and (element? v) (not (root-menus r))) v]
        [else ((menu-service-for-context (root-menus* r)) v edits)]))
(define (root-menus* r)
  (or (root-menus r) (error 'root-menus "the root has no menus: (root-set-menus! r menus), with controls/menu.rkt's menus")))

;; What is offered for the thing that is shown at (x, y), or that the keyboard is on in el: a non-empty list, or #f. The commands that
;; apply to it, and then what the nearest #:object-menu gives, both from the element that shows the thing outwards, which over an
;; extension's view may be the program's.
(define (object-entries r el x y key?)
  (define (menu-from el) (findf (lambda (a) (and (property a 'object-menu) (element-enabled? a))) (cons el (element-ancestors el))))
  (define (any-from? el) (or (menu-from el) (pair? (commands-around el))))
  (define found (cond [key? (and (any-from? el) (let ([s (object-focused el values)]) (and s (cons s el))))]
                      [else (object-at r x y values)]))
  (cond
    [found
     (define thing (shown-object-value (car found)))
     (define declared (thing-actions r (cdr found) thing))
     (define a (menu-from (cdr found)))
     (define given (and a (perform #:default #f #:element a #:name 'object-menu (property a 'object-menu) thing)))
     (define entries (if (pair? given) (append declared given) declared))
     (and (pair? entries) entries)]
    [else #f]))
;; The list of entries that the nearest #:context-menu gives, to stand under those; one that makes a menu of its own gives none.
(define (own-entries el)
  (define a (findf (lambda (a) (and (property a 'context-menu) (element-enabled? a))) (cons el (element-ancestors el))))
  (define m (and a (property a 'context-menu)))
  (define v (cond [(not (procedure? m)) m]
                  [(procedure-arity-includes? m 0) (perform #:default #f #:element a #:name 'context-menu m)]
                  [else (perform #:default #f #:element a #:name 'context-menu m a)]))
  (and (pair? v) v))

;; 'context-menu to el; when nothing takes it, the nearest 'context-menu property builds a menu,
;; opened at (x, y) in surface coordinates. #t when a menu opened or a handler took it.
(define (context-menu! r el x y e)
  (define ce (if (pointer-event? e)
                 (struct-copy pointer-event e [type 'context-menu] [x x] [y y] [clicks 1])
                 (make-pointer-event 'context-menu #:x x #:y y #:mods (event-mods e))))
  (cond
    [(route! r el ce) #t]
    [(object-entries r el x y (key-event? e))
     => (lambda (entries)
          (define own (own-entries el))
          (define menu ((menu-service-for-context (root-menus* r)) (if (pair? own) (append entries (list menu-separator) own) entries) (root-edits r #:from el)))
          (hash-set! (element-data menu) 'opened-at el)
          (add-state! el 'menu)
          (root-open-overlay! r menu #:anchor (rect x y 0 0) #:placement 'pointer #:focus menu #:from el)
          #t)]
    [(for/or ([a (in-list (cons el (element-ancestors el)))])
       (define m (property a 'context-menu))
       (and m (element-enabled? a) (cons m a)))
     => (lambda (found)
          (define menu (context-menu-of r (car found) (cdr found) (root-edits r #:from el)))
          (cond
            [menu
                  ;; one that a key opened is used by keys, so it shows the letters that choose its items (#555)
                  (when (and (key-event? e) (root-menus r)) ((menu-service-show-mnemonics! (root-menus* r)) menu #t))
                  (hash-set! (element-data menu) 'opened-at el)
                  (add-state! el 'menu)
                  (root-open-overlay! r menu #:anchor (rect x y 0 0) #:placement 'pointer #:focus menu #:from el)
                  #t]
            [else #f]))]
    [else #f]))
