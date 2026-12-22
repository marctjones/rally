#lang racket/base
;; Rally's own words (layer 0; rally #254): every word that Rally itself shows, or tells a screen reader, is in this one
;; table, so that an application can say them in the language it speaks. All others are the application's own.
;;
;;   (word 'cut)               "Cut"
;;   (word 'quit "Notes")      "Quit Notes": where the text has ~a, what is given goes in, in order
;;   (current-words)           a parameter: a table from a word's name to its text, for the words that are to be others.
;;                             A name it has not is said in English
;;   english-words             all of them, in English
;;
;; Set the parameter before the first window opens: a window's own thread takes it over from there.
(require racket/contract/base racket/string)
(provide (contract-out
          [english-words words/c]
          [words/c flat-contract?]
          [current-words (parameter/c words/c)]
          [word (->i ([name (lambda (v) (hash-has-key? english-words v))])
                     #:rest [what (listof string?)]
                     #:pre/name (name what) "a string for each ~a in the text"
                     (= (length what) (places (hash-ref english-words name)))
                     [_ string?])]))

(define english-words
  (hasheq
   ;; the editing commands
   'undo "Undo" 'redo "Redo" 'cut "Cut" 'copy "Copy" 'paste "Paste" 'select-all "Select All"
   ;; the application menu on macOS, of an application's name
   'hide "Hide ~a" 'quit "Quit ~a"
   ;; what only a screen reader says
   'menu-bar "Menu bar" 'cell-contents "Cell contents" 'show-choices "Show the choices" 'percent "~a%"
   ;; a dialog's
   'cancel "Cancel"
   ;; the button for what a toolbar has no room for
   'more "More"
   ;; what is wrong in a number field
   'not-a-number "Enter a number" 'not-whole "Enter a whole number"
   'one-decimal "At most 1 decimal" 'too-many-decimals "At most ~a decimals"
   'from-to "From ~a to ~a" 'at-least "At least ~a" 'at-most "At most ~a"
   ;; the inspector (inspector.rkt)
   'inspector "Inspector" 'inspector-of "Inspector: ~a" 'pick "Pick" 'pick-tip "Choose an element by a click in the window"
   'elements "Elements" 'properties "Properties" 'layout "Layout" 'accessibility "Accessibility" 'source "Source"
   'events "Events" 'frames "Frames" 'clear "Clear" 'pointer-moves "Pointer moves"
   'nothing-chosen "Choose an element in the tree, or with Pick" 'element-gone "The element is no longer in the window"
   'no-source "Run the program with rally/live to see where its elements are made"
   'copied "Copied ~a" 'opened "Opened ~a" 'not-opened "RALLY_EDITOR could not open ~a"
   'from-argument "argument" 'from-signal "signal" 'from-style "style" 'from-context "context" 'from-default "default"
   'in-parent "In its parent" 'in-window "In the window" 'allowed "Allowed" 'contains-change "Contains a change of size"
   'yes "Yes" 'no "No" 'none "None" 'role "Role" 'name "Name" 'value "Value" 'states "States" 'actions "Actions" 'live "Live"
   'took "taken by ~a" 'not-taken "not taken" 'shortcut "taken as a shortcut"
   'frame-line "~a ms, ~a laid out, ~a painted" 'drawn "~a% drawn"
   ;; keys, as a menu shows them
   'control "Ctrl" 'alt "Alt" 'shift "Shift"
   'enter "Enter" 'escape "Esc" 'tab "Tab" 'backspace "Backspace" 'delete "Del" 'insert "Ins" 'space "Space"
   'home "Home" 'end "End" 'page-up "PgUp" 'page-down "PgDn" 'left "Left" 'right "Right" 'up "Up" 'down "Down"))

(define (places text) (length (regexp-match* #rx"~a" text)))
(define words/c
  (flat-named-contract
   'words/c
   (lambda (v)
     (and (hash? v) (immutable? v)
          (for/and ([(name text) (in-hash v)])
            (define english (hash-ref english-words name #f))
            (and english (string? text) (= (places text) (places english))))))))

(define current-words (make-parameter english-words))
(define (word name . what)
  (define text (hash-ref (current-words) name (lambda () (hash-ref english-words name))))
  ;; between the pieces, so a ~a in what is given stays
  (string-append* (let next ([pieces (string-split text "~a" #:trim? #f)] [what what])
                    (if (null? what) pieces (list* (car pieces) (car what) (next (cdr pieces) (cdr what)))))))

(module+ test
  (require rackunit)
  (check-equal? (word 'cut) "Cut")
  (check-equal? (word 'quit "a~ab") "Quit a~ab")
  (check-equal? (word 'from-to "~a" "9") "From ~a to 9")
  (parameterize ([current-words (hasheq 'cut "Ausschneiden" 'quit "~a beenden")])
    (check-equal? (list (word 'cut) (word 'copy) (word 'quit "Notes")) '("Ausschneiden" "Copy" "Notes beenden")))
  (check-false (words/c (hasheq 'cutt "Cut")) "no such word")
  (check-false (words/c (hasheq 'quit "Beenden")) "it has to say what is quit"))
