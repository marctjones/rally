#lang racket/base
;; One line of a menu as the menu shows it: Rally's own, made of an application's actions and of a bar's commands. Data only;
;; controls/menu.rkt is the menu.
;;   (menu-item label action #:enabled? #t #:shortcut #f #:check #f #:icon #f)
;;       a command: action is a thunk, run after the menu closes. shortcut: the text shown at the
;;       right ("Ctrl+O"). check: #f, or 'off or 'on for a check item (a mark shows when 'on).
;;       icon: #f or an icon's name, shown before the label; a check item shows its mark there instead.
;;       The label may mark a mnemonic with "&" (menu-bar.rkt's menu-label-text): the mark is not
;;       shown, and the letter alone runs the item.
(require "../base/contract.rkt" (only-in "../drawing/icon.rkt" icon-name?))
(provide (contract-out
          [rename make-menu-item menu-item
                  (->* (string? (-> any)) (#:enabled? boolean? #:shortcut (or/c #f string?)
                                           #:check (or/c #f 'off 'on) #:icon (or/c #f icon-name?))
                       menu-item?)])
         menu-item? menu-item-label menu-item-enabled? menu-item-shortcut menu-item-action menu-item-check menu-item-icon
         menu-item-with-enabled)

(struct menu-item (label action enabled? shortcut check icon) #:transparent)
(define (make-menu-item label action #:enabled? [enabled? #t] #:shortcut [shortcut #f] #:check [check #f] #:icon [icon #f])
  (menu-item label action enabled? shortcut check icon))
(define (menu-item-with-enabled i on?) (struct-copy menu-item i [enabled? on?]))
