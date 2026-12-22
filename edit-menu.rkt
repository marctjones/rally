#lang racket/base
;; The standard editing commands (layer 2; rally #254, #286), in Rally's words (words.rkt), as a list that a menu of a
;; menu bar, a toolbar and a #:context-menu take: what a text field and a text view show at a right press unless they are
;; given a menu of their own, and an application's Edit menu.
;;
;;   (edit-menu)                                   Undo, Redo | Cut, Copy, Paste | Select All
;;   (edit-menu #:commands '(paste select-all))    those of them, in the same order
;;   (append suggestions (list menu-separator) (edit-menu))       a menu that has more
;;   (bar-menu "&Edit" (edit-menu) menu-separator find)           the Edit menu
;;
;; Each entry is an action with an #:edit, so the element with the focus does it, or the one a context menu opens at, and
;; it shows whether that element has something for it to do now.
(require racket/contract/base racket/list "action.rkt" "keys.rkt" "words.rkt" (only-in "menu-bar.rkt" menu-separator))
(provide (contract-out
          [edit-commands (listof edit/c)]
          [edit-menu (->* () (#:commands (listof edit/c) #:keymap (and/c hash? immutable?)) (listof (or/c action? 'separator)))]))

(define groups '((undo redo) (cut copy paste) (select-all)))
(define edit-commands (append* groups))

;; The key a menu shows for a command: the usual one where the keymap has it, else any that does it. Redo has two usual
;; keys outside macOS, and Windows shows the second.
(define usual-keys
  (hasheq 'undo '((meta #\z)) 'redo '((meta shift #\z) (meta #\y)) 'cut '((meta #\x)) 'copy '((meta #\c)) 'paste '((meta #\v)) 'select-all '((meta #\a))))
(define (key-for command keymap)
  (define usual (hash-ref usual-keys command))
  (define all (append (if (eq? (current-key-os) 'windows) (reverse usual) usual)
                      (sort (for/list ([(k c) (in-hash keymap)] #:when (eq? c command)) k) string<? #:key (lambda (k) (format "~s" k)))))
  (findf (lambda (k) (eq? (hash-ref keymap k #f) command)) all))

(define (edit-menu #:commands [commands edit-commands] #:keymap [keymap (default-text-keymap)])
  (define shown
    (for*/list ([g (in-list groups)] [these (in-value (filter (lambda (c) (memq c commands)) g))] #:unless (null? these))
      (for/list ([c (in-list these)])
        (define key (key-for c keymap))
        (action c (word c) #:edit c #:keys (if key (list key) '())))))
  (append* (add-between shown (list menu-separator))))

(module+ test
  (require rackunit)
  (define (titles m) (map (lambda (a) (if (action? a) (action-title a) a)) m))
  (check-equal? (titles (edit-menu)) '("Undo" "Redo" separator "Cut" "Copy" "Paste" separator "Select All"))
  (check-equal? (titles (edit-menu #:commands '(select-all paste))) '("Paste" separator "Select All"))
  (define (redo-key os) (parameterize ([current-key-os os]) (action-keys (second (edit-menu)))))
  (check-equal? (map redo-key '(macosx windows unix)) '(((meta shift #\z)) ((meta #\y)) ((meta shift #\z))))
  (check-equal? (action-keys (car (edit-menu #:commands '(cut) #:keymap (hash 'f2 'cut)))) '((f2)))
  (check-equal? (action-keys (car (edit-menu #:commands '(cut) #:keymap (hash)))) '())
  (parameterize ([current-words (hasheq 'cut "Couper")]) (check-equal? (titles (edit-menu #:commands '(cut))) '("Couper"))))
