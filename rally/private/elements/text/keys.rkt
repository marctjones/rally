#lang racket/base
;; What the keyboard, an input method and the menus do in a text view.
(require "../../base/text-lib.rkt" "../../base/words.rkt" "../../tree/element.rkt" (only-in "../../tree/action.rkt" action) (only-in "../../tree/keys.rkt" default-text-keymap)
         "../../mechanisms/input.rkt" (only-in "../../mechanisms/edit-menu.rkt" edit-menu edit-commands) (only-in "../../mechanisms/menu-bar.rkt" menu-separator)
         "../../mechanisms/text-view-state.rkt" (only-in "../../mechanisms/text-editing.rkt" view-compose) "state.rkt" "document.rkt" "completions.rkt" "change.rkt")
(provide own-menu on-key on-edit on-text edits-of)

;; Its own menu: the editing commands of its keymap, and of a text that is only read those that leave it as it is.
(define (own-menu el)
  (define keymap (keymap-of el))
  (define has (hash-values keymap))
  (define (bound commands) (filter (lambda (c) (memq c has)) commands))
  (append (edit-menu #:keymap keymap #:commands (bound (if (property el 'read-only?) '(copy select-all) edit-commands)))
          (if (and (property el 'styled?) (not (property el 'read-only?)))
              (style-menu el keymap (if (property el 'keymap) (bound style-commands) style-commands))
              '())))
;; What a text that the person may style has besides, after a line. Rally's own keymap has no key for some of them, and they are
;; offered all the same; a keymap of the program's says which it wants (#497, #551).
(define style-commands
  '(paste-plain bold italic underline strike code link heading-1 heading-2 heading-3 heading-4 heading-5 heading-6))
(define (style-menu el keymap commands)
  (define on (text-view-styles el))
  (define heading (selection-heading el))
  (define items
    (for/list ([c (in-list commands)])
      (action c (word c) #:keys (or (for/first ([(k v) (in-hash keymap)] #:when (eq? v c)) (list k)) '())
              #:checked? (cond [(eq? c 'paste-plain) 'none]
                               [(heading-level c) (eqv? heading (heading-level c))]
                               [(eq? c 'link) (and (memq 'link on) #t)]
                               [else (and (memq c on) #t)])
              #:run (lambda () (text-view-run! el c)))))
  (if (null? items) '() (cons menu-separator items)))
(define (heading-level c)
  (case c
    [(heading-1) 1] [(heading-2) 2] [(heading-3) 3] [(heading-4) 4] [(heading-5) 5] [(heading-6) 6]
    [else #f]))
;; The heading of the first character of the selection, or of the caret's line, or #f.
(define (selection-heading el)
  (define d (text-view-document el))
  (define-values (from _to) (text-view-selection el))
  (hash-ref (property-set-at (editor-state-properties d) (min from (editor-state-length d))) 'heading #f))
(define (keymap-of el) (or (property el 'keymap) (default-text-keymap)))
(define (on-key el e)
  (define key (key-event-key e)) (define mods (key-event-mods e))
  (define-values (command extend?) (key->command (keymap-of el) key mods))
  (define ch (and (char? key) key))
  (cond
    [(completion-key! el e) #t]
    [(and command (run-command! el command (context el #:extend? extend? #:time (event-time e)))) #t]
    [(and ch (not (char-iso-control? ch)) (not (memq 'control mods)) (not (memq 'meta mods)))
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
