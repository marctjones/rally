#lang racket/base
;; One line of a menu as the menu shows it: Rally's own, made of an application's actions and of a bar's commands. Data only;
;; controls/menu.rkt is the menu.
;;   (menu-item label action #:enabled? #t #:shortcut #f #:check #f #:icon #f)
;;       a command: action is a thunk, run after the menu closes. shortcut: the text shown at the
;;       right ("Ctrl+O"). check: #f, or 'off or 'on for a check item (a mark shows when 'on).
;;       enabled?: also an off-because (tree/action.rkt), and menu-item-off-because then gives it.
;;       icon: #f or an icon's name, shown before the label; a check item shows its mark there instead.
;;       The label may mark a mnemonic with "&" (menu-bar.rkt's menu-label-text): the mark is not
;;       shown, and the letter alone runs the item.
(require "../base/contract.rkt" (only-in "../tree/action.rkt" enabled/c enabled-value? off-because?) (only-in "../drawing/icon.rkt" icon-name?))
(provide (contract-out
          [rename make-menu-item menu-item
                  (->* (string? (-> any)) (#:enabled? enabled/c #:shortcut (or/c #f string?)
                                           #:check (or/c #f 'off 'on) #:icon (or/c #f icon-name?))
                       menu-item?)])
         menu-item? menu-item-label menu-item-enabled? menu-item-shortcut menu-item-action menu-item-check menu-item-icon
         menu-item-with-enabled menu-item-off-because)

(struct menu-item (label action on shortcut check icon) #:transparent)
(define (make-menu-item label action #:enabled? [enabled? #t] #:shortcut [shortcut #f] #:check [check #f] #:icon [icon #f])
  (menu-item label action enabled? shortcut check icon))
(define (menu-item-enabled? i) (enabled-value? (menu-item-on i)))
(define (menu-item-off-because i) (let ([v (menu-item-on i)]) (and (off-because? v) v)))
(define (menu-item-with-enabled i enabled?) (struct-copy menu-item i [on enabled?]))
