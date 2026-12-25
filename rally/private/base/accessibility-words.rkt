#lang racket/base
;; What an accessibility tree may say (layer 0; docs/DESIGN.md §7, rally #462): the roles, the states and the actions there are,
;; one list of each. Semantics are held to them (tree/semantics.rkt), the hosts say of each what they make of it
;; (host/cocoa/ax-words.rkt, host/native/accesskit-words.rkt), and the door sends them. So a word that is added here fails
;; rally-tests/rally-accessibility-words-test.rkt until every host maps it or says that it passes it over.
;;
;;   roles  states  action-names        lists of symbols
;;   role/c  state/c  action-name/c     flat contracts
;;
;; An application may offer actions of its own, a list of `action`s (tree/action.rkt), each under its id. Those are not in the
;; list: a host has no word for them, and a door offers them by that id.
(require racket/contract/base racket/contract/combinator)
(provide roles states action-names role/c state/c action-name/c)

(define roles
  '(window group generic-container form dialog tooltip scroll-area toolbar separator splitter
    label link image progress slider
    button toggle-button checkbox switch radio-group radio-button combo-box editable-combo-box text-input spin-button
    list list-item list-box list-box-option tree tree-item tab-list tab tab-panel
    menu-bar menu menu-item menu-item-checkbox
    grid row cell column-header row-header))

(define states
  '(focused pressed disabled busy invalid
    checked
    checkbox-role          ; a row that has a check mark's place and no mark in it: with 'checked, or neither, it is told apart
    selected multiselectable expanded collapsed
    has-popup              ; it opens a menu, and with 'expanded that is open now
    read-only multiline
    protected              ; a password's: what it holds is told to nobody
    horizontal vertical sorted-ascending sorted-descending))

;; What each is given: a value, or #f.
(define action-names
  '(press toggle focus select
    toggle-selected                      ; of a row where several can be chosen: it joins the chosen, or leaves them
    expand collapse show-menu close submit
    increment decrement set-value          ; set-value: a string or a number
    set-selection                          ; (cons anchor caret), places in the text
    replace-selection))                    ; a string

(define (one-of name words)
  (define table (for/hasheq ([w (in-list words)]) (values w #t)))
  (flat-contract-with-explanation #:name name
    (lambda (v)
      (or (hash-ref table v #f)
          (lambda (blame) (raise-blame-error blame v '(expected: "one of ~a" given: "~e") words v))))))
(define role/c (one-of 'role/c roles))
(define state/c (one-of 'state/c states))
(define action-name/c (one-of 'action-name/c action-names))
