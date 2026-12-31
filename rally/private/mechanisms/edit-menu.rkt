#lang racket/base
;; The standard editing commands (layer 2; rally #254, #286), in Rally's words (words.rkt), as a menu of a menu bar, or as
;; the entries that such a menu, a toolbar and a #:context-menu take: what a text field and a text view show at a right press unless they are
;; given a menu of their own, and an application's Edit menu.
;;
;;   (menu-bar file-menu (edit-menu))                 the Edit menu; #:title gives it another title
;;   (edit-entries)                                   Undo, Redo | Cut, Copy, Paste | Select All
;;   (edit-entries #:commands '(paste select-all))    those of them, in the same order
;;   (list suggestions menu-separator (edit-entries))             a context menu that has more
;;   (bar-menu "&Edit" (edit-entries) menu-separator find)        an Edit menu that has more
;;   (edit-menu #:run (lambda (command) (text-view-run! main command)))    for an application with one text
;;
;; Each entry is an action with an #:edit, so the element with the focus does it, or the one a context menu opens at, and
;; it shows whether that element has something for it to do now. #:run is given a command that no element with the focus
;; takes, as when it is on a button that was clicked; without it the command is then not enabled.
(require "../base/contract.rkt" racket/list "../tree/action.rkt" (only-in "../tree/keys.rkt" current-key-os system-text-keymap) "../base/words.rkt" (only-in "menu-bar.rkt" bar-menu bar-menu*? menu-separator))
(provide (contract-out
          [edit-commands (listof edit/c)]
          [edit-menu (->* () (#:title string? #:commands (listof edit/c) #:keymap (and/c hash? immutable?) #:run (or/c #f (-> edit/c any))) bar-menu*?)]
          [edit-entries (->* () (#:commands (listof edit/c) #:keymap (and/c hash? immutable?) #:run (or/c #f (-> edit/c any))) (listof (or/c action? 'separator)))]))

(define groups '((undo redo) (cut copy paste) (select-all)))
(define edit-commands (append* groups))

;; The system's own key for a command, which an action has; what a menu shows is the key profile's to say (action-keys-now): the usual one where the keymap has it, else any that does it. Redo has two usual
;; keys outside macOS, and Windows shows the second.
(define usual-keys
  (hasheq 'undo '((meta #\z)) 'redo '((meta shift #\z) (meta #\y)) 'cut '((meta #\x)) 'copy '((meta #\c)) 'paste '((meta #\v)) 'select-all '((meta #\a))))
(define (key-for command keymap)
  (define usual (hash-ref usual-keys command))
  (define all (append (if (eq? (current-key-os) 'windows) (reverse usual) usual)
                      (sort (for/list ([(k c) (in-hash keymap)] #:when (eq? c command)) k) string<? #:key (lambda (k) (format "~s" k)))))
  (findf (lambda (k) (eq? (hash-ref keymap k #f) command)) all))

(define (edit-entries #:commands [commands edit-commands] #:keymap [keymap (system-text-keymap)] #:run [run #f])
  (define shown
    (for*/list ([g (in-list groups)] [these (in-value (filter (lambda (c) (memq c commands)) g))] #:unless (null? these))
      (for/list ([c (in-list these)])
        (define key (key-for c keymap))
        (define keys (if key (list key) '()))
        (if run
            (action c (word c) #:edit c #:keys keys #:run (lambda () (run c)))
            (action c (word c) #:edit c #:keys keys)))))
  (append* (add-between shown (list menu-separator))))
(define (edit-menu #:title [title (word 'edit-menu)] #:commands [commands edit-commands] #:keymap [keymap (system-text-keymap)] #:run [run #f])
  (bar-menu title (edit-entries #:commands commands #:keymap keymap #:run run)))

(module+ test
  (require rackunit)
  (define (titles m) (map (lambda (a) (if (action? a) (action-title a) a)) m))
  (check-equal? (titles (edit-entries)) '("Undo" "Redo" separator "Cut" "Copy" "Paste" separator "Select All"))
  (check-equal? (titles (edit-entries #:commands '(select-all paste))) '("Paste" separator "Select All"))
  (define (redo-key os) (parameterize ([current-key-os os]) (action-keys (second (edit-entries)))))
  (check-equal? (map redo-key '(macosx windows unix)) '(((meta shift #\z)) ((meta #\y)) ((meta shift #\z))))
  (check-equal? (action-keys (car (edit-entries #:commands '(cut) #:keymap (hash 'f2 'cut)))) '((f2)))
  (check-equal? (action-keys (car (edit-entries #:commands '(cut) #:keymap (hash)))) '())
  (define ran '())
  (define with-run (car (edit-entries #:run (lambda (c) (set! ran (cons c ran))))))
  (check-equal? (map (lambda (a) (action-ready? a (hasheq))) (list with-run (car (edit-entries)))) '(#t #f))
  (perform with-run)
  (check-equal? ran '(undo))
  (parameterize ([current-words (hasheq 'cut "Couper")]) (check-equal? (titles (edit-entries #:commands '(cut))) '("Couper"))))
