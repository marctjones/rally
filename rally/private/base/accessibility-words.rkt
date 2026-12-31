#lang racket/base
;; What an accessibility tree may say (layer 0; docs/DESIGN.md §7, rally #462): the roles, the states and the actions there are,
;; one list of each. Semantics are held to them (tree/semantics.rkt), the hosts say of each what they make of it
;; through base/accessibility-policy.rkt and the two bridges (host/cocoa/ax-words.rkt, host/native/accesskit-words.rkt), and the door sends them. So a word that is added here fails
;; rally-tests/rally-accessibility-words-test.rkt until every host maps it or says that it passes it over.
;;
;;   roles  states  action-names        lists of symbols
;;   role/c  state/c  action-name/c     flat contracts; wanted-role/c takes #f too, for any role
;;
;; An application may offer actions of its own, a list of `action`s (tree/action.rkt), each under its id. Those are not in the
;; list: a host has no word for them, and a door offers them by that id.
(require racket/contract/base racket/contract/combinator "nearest-name.rkt")
(provide roles states action-names role/c wanted-role/c state/c action-name/c)

(define roles
  '(window group generic-container form dialog tooltip scroll-area toolbar separator splitter
    label link image progress slider
    button toggle-button checkbox switch radio-group radio-button combo-box editable-combo-box text-input spin-button
    list list-item list-box list-box-option tree tree-item tab-list tab tab-panel
    menu-bar menu menu-item menu-item-checkbox
    grid row cell column-header row-header
    ;; what a page is made of. A heading has a level, from 1 to 6
    heading paragraph document article figure caption list-marker
    table                  ; one that is only read; a grid's cells are gone through and edited
    main navigation search region        ; landmarks, which a reader jumps between
    alert status log       ; what tells of something: now, when there is time, and one line after the other
    meter                  ; a measurement, where progress is work under way
    scroll-bar status-bar date-field time-field color-well
    application canvas))

(define states
  '(focused pressed disabled busy invalid
    checked
    mixed                  ; a check box that is neither on nor off, since what it stands for is partly so
    checkbox-role          ; a row that has a check mark's place and no mark in it: with 'checked, or neither, it is told apart
    selected multiselectable expanded collapsed
    required               ; a field that has to be filled in
    visited                ; a link that was followed
    modal                  ; a dialog that holds the window: nothing outside it can be reached
    current                ; of several, the one the person is at: the page shown, the step, today
    hidden                 ; there for what names it or describes it, and not to be read
    has-popup              ; it opens a menu, and with 'expanded that is open now
    read-only multiline
    protected              ; a password's: what it holds is told to nobody
    horizontal vertical sorted-ascending sorted-descending))

;; What each is given: a value, or #f.
(define action-names
  '(press toggle focus select expand collapse show-menu close submit
    increment decrement set-value          ; set-value: a string or a number
    set-selection                          ; (cons anchor caret), places in the text
    replace-selection                      ; a string
    scroll-into-view                       ; scrolls all that it is in by as little as shows it
    scroll-up scroll-down scroll-left scroll-right      ; a page each
    set-scroll-offset                      ; (cons x y), in points from the start
    realize-row))                          ; a row's index: gives it a node, and shows it

(define (one-of name words #:or-none? [or-none? #f])
  (define table (for/hasheq ([w (in-list (if or-none? (cons #f words) words))]) (values w #t)))
  (flat-contract-with-explanation #:name name
    (lambda (v)
      (or (hash-ref table v #f)
          (lambda (blame)
            (raise-blame-error blame v '(expected: "one of ~a" given: "~e~a") words v (if (symbol? v) (did-you-mean v words) "")))))))
(define role/c (one-of 'role/c roles))
(define wanted-role/c (one-of '(or/c #f role/c) roles #:or-none? #t))
(define state/c (one-of 'state/c states))
(define action-name/c (one-of 'action-name/c action-names))
