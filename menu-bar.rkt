#lang racket/base
;; A menu bar as plain data (layer 2): menus of commands and separators, each command with a label,
;; an optional shortcut, whether it is enabled and checked, and its action. A host shows it natively
;; (the Cocoa host's application menu bar, racket/gui's menu-bar%) and, given a new value, updates
;; what it shows in place: the same menu items change their labels and states, so nothing the
;; platform allocates grows as an application updates its menus (rackmac's Windows menu leak).
;;
;;   (menu-bar menu ...)                       the bar
;;   (bar-menu label item ...)                 one menu; items are commands and separators
;;   (menu-command label action #:shortcut s #:enabled? e #:checked? c)
;;       action: a thunk, run on the host's UI thread. s: #f or a list of modifiers and a key, as
;;       an element's #:keys name them: '(meta #\o), '(meta shift #\z); 'meta is Command on macOS.
;;   menu-separator
(require racket/contract/base)
(define shortcut/c (or/c #f (and/c pair? (lambda (l) (let ([k (car (reverse l))]) (or (char? k) (symbol? k)))))))
(provide
 menu-separator
 (struct-out menu-bar*) (struct-out bar-menu*) (struct-out menu-command*)
 (contract-out
  [menu-bar (-> bar-menu*? ... menu-bar*?)]
  [bar-menu (-> string? (or/c menu-command*? (lambda (v) (eq? v menu-separator))) ... bar-menu*?)]
  [menu-command (->* (string? (-> any)) (#:shortcut shortcut/c #:enabled? any/c #:checked? any/c) menu-command*?)]
  [menu-separator? (-> any/c boolean?)]
  [shortcut-key (-> pair? (or/c char? symbol?))]
  [shortcut-mods (-> pair? (listof symbol?))]))

(struct menu-bar* (menus) #:transparent)
(struct bar-menu* (label items) #:transparent)
(struct menu-command* (label action shortcut enabled? checked?) #:transparent)
(define menu-separator 'separator)
(define (menu-separator? v) (eq? v menu-separator))

(define (menu-bar . menus) (menu-bar* menus))
(define (bar-menu label . items) (bar-menu* label items))
(define (menu-command label action #:shortcut [shortcut #f] #:enabled? [enabled? #t] #:checked? [checked? #f])
  (menu-command* label action shortcut (and enabled? #t) (and checked? #t)))

(define (shortcut-key s) (car (reverse s)))
(define (shortcut-mods s) (reverse (cdr (reverse s))))

(module+ test
  (require rackunit)
  (define mb (menu-bar (bar-menu "File" (menu-command "Open…" void #:shortcut '(meta #\o)) menu-separator
                                 (menu-command "Quit" void #:shortcut '(meta #\q)))))
  (check-equal? (length (bar-menu*-items (car (menu-bar*-menus mb)))) 3)
  (check-true (menu-separator? (cadr (bar-menu*-items (car (menu-bar*-menus mb))))))
  (check-equal? (shortcut-key '(meta shift #\z)) #\z)
  (check-equal? (shortcut-mods '(meta shift #\z)) '(meta shift)))
