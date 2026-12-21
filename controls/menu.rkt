#lang racket/base
;; Menus (layer 4): a function over the items primitive with role 'menu. An element's
;; 'context-menu property builds one, and the root opens it at the pointer (root.rkt):
;;
;;   (button "Copy" #:context-menu (lambda (el e) (menu (list (menu-item "Copy" copy!)
;;                                                            menu-separator
;;                                                            (menu-item "Paste" paste! #:enabled? #f)))))
;;
;;   (menu-item label action #:enabled? #t #:shortcut #f)   a command: action is a thunk, run after
;;                                                          the menu closes
;;   menu-separator                                         a line between groups
;;   (menu entries #:on-close thunk)                        the element; (menu-entries m) gives them back
;;
;; Keys and pointer are the items primitive's menu profile: Up and Down over the enabled items,
;; wrapping; Home, End; a letter jumps; Return, Space or a click runs; Escape closes (the root's).
(require racket/contract/base "../element.rkt" "../root.rkt" "../item-source.rkt"
         "../elements/list-view.rkt")
(provide (contract-out
          [menu (->* ((listof (or/c menu-item? 'separator))) (#:on-close (or/c #f (-> any))) element?)]
          [rename make-menu-item menu-item
                  (->* (string? (-> any)) (#:enabled? boolean? #:shortcut (or/c #f string?)) menu-item?)]
          [menu? (-> any/c boolean?)]
          [menu-entries (-> menu? (listof (or/c menu-item? 'separator)))]
          [menu-highlight (-> menu? (or/c #f exact-nonnegative-integer?))])
         menu-separator menu-item? menu-item-label menu-item-enabled? menu-item-shortcut menu-item-action)

(struct menu-item (label action enabled? shortcut) #:transparent)
(define (make-menu-item label action #:enabled? [enabled? #t] #:shortcut [shortcut #f])
  (menu-item label action enabled? shortcut))
(define menu-separator 'separator)

(define (menu entries #:on-close [on-close #f])
  ;; entries are keyed by position, so two items with the same label stay distinct
  (define indexed (for/list ([e (in-list entries)] [i (in-naturals)]) (cons i e)))
  (define (command p) (and (menu-item? (cdr p)) (cdr p)))
  (define src (list-source indexed
                           #:key car
                           #:label (lambda (p) (if (command p) (menu-item-label (command p)) ""))
                           #:enabled? (lambda (p) (and (command p) (menu-item-enabled? (command p))))
                           #:detail (lambda (p) (and (command p) (menu-item-shortcut (command p))))
                           #:separator? (lambda (p) (eq? (cdr p) menu-separator))))
  (define el
    (list-view #:source src #:role 'menu #:style 'menu
               #:on-activate (lambda (p)
                               (root-close-overlay! ((element-owner (element-root el)) 'root) el)
                               (when on-close (on-close))
                               ((menu-item-action (command p))))))
  (hash-set! (element-data el) 'menu-entries entries)
  el)

(define (menu? v)
  (and (list-view? v) (eq? (list-view-role v) 'menu) (hash-has-key? (element-data v) 'menu-entries)))
(define (menu-entries m) (hash-ref (element-data m) 'menu-entries))
;; The index of the highlighted entry, or #f.
(define (menu-highlight m) (property m 'selected))
