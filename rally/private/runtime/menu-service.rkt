#lang racket/base
;; What a root's elements and its context menus need of menus, which are controls and so a layer above (docs/DESIGN.md section 3, #457).
;; Who makes a root gives it one: a window's is controls/menu.rkt's `menus`.
;;
;;   make              (make entries #:on-close thunk #:keys hash) -> a menu element of these entries: actions, a bar's commands,
;;                     items (mechanisms/menu-item.rkt), separators and submenus
;;   for-context       (given edits) -> the menu that an element's #:context-menu gives, a list of entries or an element, with its
;;                     editing commands enabled as edits says
;;   set-entries!      (menu entries): new entries for an open menu, in place
;;   show-mnemonics!   (menu on?): underlines the letters that run its items, in an open submenu too
;;   close-submenu!    (menu): closes the submenu that is open, if one is
;;   explanation       (why offer take! close! live?) -> the panel that says why something is off (root/off.rkt): the reason, and a button for the
;;                     action offer that calls take!. live?: assistive technology says it, since the focus does not go into it
(require "../base/contract.rkt" "../tree/element.rkt" (only-in "../tree/action.rkt" edits/c action?) (only-in "../tree/keys.rkt" key-spec/c))
(provide (contract-out
          [struct menu-service
            ([make (->* (list?) (#:on-close (or/c #f (-> any)) #:keys (hash/c key-spec/c (procedure-arity-includes/c 0) #:flat? #t)) element?)]
             [for-context (-> (or/c list? element?) edits/c element?)]
             [set-entries! (-> element? list? any)]
             [show-mnemonics! (-> element? boolean? any)]
             [close-submenu! (-> element? any)]
             [explanation (-> string? action? (-> any) (-> any) any/c element?)])]))
(struct menu-service (make for-context set-entries! show-mnemonics! close-submenu! explanation))
