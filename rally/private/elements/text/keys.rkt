#lang racket/base
;; What the keyboard, an input method and the menus do in a text view.
(require "../../base/text-lib.rkt" "../../base/words.rkt" "../../tree/element.rkt" (only-in "../../tree/keys.rkt" system-text-keymap) (only-in "../../tree/action.rkt" action) (only-in "../../tree/key-profile.rkt" default-text-keymap)
         "../../mechanisms/input.rkt" (only-in "../../mechanisms/edit-menu.rkt" edit-entries edit-commands) (only-in "../../mechanisms/menu-bar.rkt" menu-separator)
         "../../mechanisms/text-view-state.rkt" (only-in "../../mechanisms/text-editing.rkt" view-compose) (only-in "../../tree/text-decoration.rkt" recognized-name) "state.rkt" "document.rkt" "completions.rkt" "change.rkt")
(provide own-menu on-key on-edit on-text edits-of)

;; Its own menu: the editing commands of its keymap, and of a text that is only read those that leave it as it is.
(define (own-menu el)
  (define keymap (keymap-of el))
  (define has (hash-values keymap))
  (define (bound commands) (filter (lambda (c) (memq c has)) commands))
  (append (link-entry el)
          (edit-entries #:keymap (or (property el 'keymap) (system-text-keymap)) #:commands (bound (if (property el 'read-only?) '(copy select-all) edit-commands)))
          (if (and (property el 'styled?) (not (property el 'read-only?)))
              (style-menu el keymap (if (property el 'keymap) (bound style-commands) style-commands))
              '())))
;; For a name that a recognizer found where the menu opened: a right press puts the caret there (rally #698)
(define (link-entry el)
  (define (entry d id) (and d (list (action id (word id (recognized-name d)) #:run (lambda () (text-view-run! el id))) menu-separator)))
  (or (entry (caret-link el) 'dont-link) (entry (caret-link el recognition-refused) 'link-again) '()))
;; What a text that the person may style has besides, after a line. Rally's own keymap has no key for some of them, and they are
;; offered all the same; a keymap of the program's says which it wants (#497, #551).
(define style-commands
  '(paste-plain bold italic underline strike code))
(define (style-menu el keymap commands)
  (define on (text-view-styles el))
  (define items
    (for/list ([c (in-list commands)])
      (action c (word c) #:keys (or (for/first ([(k v) (in-hash keymap)] #:when (eq? v c)) (list k)) '())
              #:checked? (if (eq? c 'paste-plain) 'none (and (memq c on) #t))
              #:run (lambda () (text-view-run! el c)))))
  (if (null? items) '() (cons menu-separator items)))
(define (keymap-of el) (or (property el 'keymap) (default-text-keymap)))
(define (on-key el e)
  (define key (key-event-key e)) (define mods (key-event-mods e))
  (define-values (command extend?) (key->command (keymap-of el) key mods))
  (define ch (and (char? key) key))
  (define typed? (eq? (key-event-type e) 'key-down))     ; and no later key of a sequence
  (cond
    [(and typed? (completion-key! el e)) #t]
    [(and command (run-command! el command (context el #:extend? extend? #:time (event-time e)))) #t]
    [(and typed? ch (not (char-iso-control? ch)) (not (memq 'control mods)) (not (memq 'meta mods)))
     (dispatch! el (view-replace (context el #:time (event-time e)) (string ch)))
     #t]
    [else #f]))
;; Those, each with whether there is anything for it to do now.
(define (edits-of el)
  (define d (text-view-document el)) (define s (view el))
  (define selected? (pair? (selected-spans s)))
  (define writable? (not (property el 'read-only?)))
  (define ready (hasheq 'copy selected? 'cut (and selected? writable?) 'paste writable? 'select-all (positive? (editor-state-length d))
                        'undo (can-move-history? el 'undo) 'redo (can-move-history? el 'redo)))
  (if (and (element-enabled? el) (not (focus-inside? el)))
      (for/hasheq ([c (in-hash-values (keymap-of el))] #:when (hash-has-key? ready c)) (values c (hash-ref ready c)))
      (hasheq)))
;; An editing command from a menu is the view's when its keymap has that command: an application that keeps, say,
;; an undo of its own takes 'undo out of the keymap, and its menu's Undo is then its own too.
(define (on-edit el command)
  (and (for/or ([c (in-hash-values (keymap-of el))]) (eq? c command))
       (text-view-run! el command)
       #t))
(define (on-text el e)
  (define t (text-event-text e))
  (define s (view el))
  (case (text-event-type e)
    [(compose)
     (unless (property el 'read-only?)
       (set-view! el (view-compose s t (text-event-start e) (text-event-length e))))]
    [else
     (keep-view! el (view-compose s "" 0 0))
     (if (string=? t "") (invalidate! el '(arrange paint)) (dispatch! el (view-replace (context el #:time (event-time e)) t)))])
  #t)
