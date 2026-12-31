#lang racket/base
;; Rally's own words (layer 0; rally #254): every word that Rally itself shows, or tells a screen reader, is in this one
;; table, so that an application can say them in the language it speaks. All others are the application's own.
;;
;;   (word 'cut)               "Cut"
;;   (word 'quit "Notes")      "Quit Notes": where the text has ~a, what is given goes in, in order
;;   (current-words)           a parameter: a table from a word's name to its text, for the words that are to be others.
;;                             A name it has not is said in English. A text may be a procedure of what is given, for the
;;                             plurals a language has: (lambda (n) (plural n "..." "...")), of platform-lib.rkt
;;   english-words             all of them, in English
;;
;; Set the parameter before the first window opens: a window's own thread takes it over from there.
(require "contract.rkt" racket/string)
(provide (contract-out
          [english-words words/c]
          [words/c flat-contract?]
          [current-words (parameter/c words/c)]
          [word (->i ([name (lambda (v) (hash-has-key? english-words v))])
                     #:rest [what (listof (or/c string? exact-integer?))]
                     #:pre/name (name what) "a string or a number for each ~a in the text"
                     (= (length what) (places (hash-ref english-words name)))
                     [_ string?])]))

(define english-words
  (hasheq
   ;; the editing commands
   'undo "Undo" 'redo "Redo" 'cut "Cut" 'copy "Copy" 'paste "Paste" 'select-all "Select All"
   'paste-plain "Paste as Plain Text" 'bold "Bold" 'italic "Italic"
   'underline "Underline" 'strike "Strikethrough" 'code "Code"
   'dont-link "Don\u2019t Link \u201C~a\u201D" 'link-again "Link \u201C~a\u201D"
   ;; why a command does not run, where the program gives no reason
   'no-longer-there "This is no longer there" 'off-now "This can\u2019t be done now"
   ;; why a step of a program's work can't be taken back (tree/work.rkt)
   'nothing-to-undo "Nothing to undo" 'nothing-to-redo "Nothing to redo" 'step-gone "This was taken back already" 'change-of "Change ~a" 'not-its-file "This is not a file of ~a."
   'built-on "Something later was built on it: ~a" 'built-on-by "Something later was built on it: ~a, by ~a" 'cannot-tell-apart "Something later can\u2019t be told apart from it"
   ;; why a script of commands can't be run, or stopped (tree/script.rkt)
   'script-step-off "Step ~a, ~a: ~a" 'script-by-hand "This was done by hand, and no command does it." 'script-no-key "It was done to something that only the screen shows, which can\u2019t be written down."
   'script-in-itself "This script runs itself, and would never end." 'script-kept-out "This can\u2019t be done again by a script." 'script-no-command "There is no such command here." 'script-gave-nothing "Step ~a gave nothing to go on with."
   'script-taken-back "What the steps before it changed was taken back." 'script-stays-done "What the steps before it did stays done."
   'script-work-taken-back "What the steps before it changed here was taken back." 'script-taken-back-but "What the steps before it changed here was taken back. This stays done: ~a."
   'script-no-part "there is nothing called ~a" 'script-part-missing "~a is missing"
   'open-recent "Open Recent" 'help "Help"
   ;; the application menu on macOS, of an application's name
   'hide "Hide ~a" 'quit "Quit ~a"
   ;; what only a screen reader says
   'menu-bar "Menu bar" 'cell-contents "Cell contents" 'show-choices "Show the choices" 'selections "~a selections" 'table "Table" 'table-of "Table, ~a \u00D7 ~a" 'cell-place "Row ~a, column ~a" 'linked-name "~a, linked" 'leads-to "To ~a" 'comes-from "From ~a" 'and-more "~a more" 'merged-cell "Merged cell, ~a \u00D7 ~a" 'percent "~a%" 'is-on "~a, on" 'is-off "~a, off"
   ;; a dialog's
   'choose-from "~a to choose from" 'nothing-to-choose "Nothing here to choose"
   'cancel "Cancel" 'ok "OK" 'page-setup "Page Setup" 'paper "Paper" 'margins "Margins"
   ;; a document's (windows/documents.rkt): its actions, and what is asked and told of it
   'untitled "Untitled" 'new "New" 'open "Open\u2026" 'save "Save" 'save-as "Save As\u2026" 'close "Close" 'close-tab "Close Tab"
   'save-changes "Save the changes to \u201C~a\u201D?" 'changes-lost "They are lost if you don\u2019t save them." 'dont-save "Don\u2019t Save"
   'cannot-open "\u201C~a\u201D cannot be opened." 'not-saved "\u201C~a\u201D was not saved."
   'copy-is-itself "This is the document\u2019s own file. Choose another name for the copy."
   ;; an app's (windows/app.rkt): its menus, and what is told of its one file
   'file-menu "&File" 'edit-menu "&Edit" 'commands-menu "&Commands" 'save-without-steps "Save a Copy Without History\u2026"
   'own-file-unreadable "\u201C~a\u201D can\u2019t be read." 'own-file-aside "It is kept as \u201C~a\u201D.\n\n~a" 'use-earlier-copy "Use an Earlier Copy" 'start-anew "Start Anew"
   'changed-outside "\u201C~a\u201D was changed by another program." 'save-anyway "Save Anyway"
   'replace-file "Replace \u201C~a\u201D?" 'replacing-loses "A file of this name is there already. What is in it now will be lost." 'replace "Replace"
   'saving-replaces "Saving replaces what the other program wrote."
   'reload "Reload" 'keep-mine "Keep Mine" 'reload-or-keep "Reload shows the file as it is now, without your unsaved changes. If you keep yours, saving replaces the other program\u2019s."
   'recover-one "\u201C~a\u201D had changes that were not saved." 'recover-many "~a documents had changes that were not saved."
   'recover-detail "The program ended before they were saved. A copy was kept." 'recover "Recover" 'discard "Discard" 'not-now "Not Now"
   ;; the button for what a toolbar has no room for
   'more "More"
   ;; what a screen reader says of a dock's tab with something to save
   'unsaved "Unsaved changes"
   ;; the button for the tabs that a dock's strip has no room for
   'all-tabs "All tabs"
   ;; and what a screen reader calls such a strip
   'open-tabs "Open tabs"
   ;; what it says of a line of a text that the caret comes to
   'heading-of "Heading ~a" 'bullet "Bullet" 'item-level "~a, level ~a"
   ;; and of a link that was followed, and the one of several that the person is at
   'visited-link "visited link" 'current "~a, current"
   ;; the line of a grid that a new row is typed in
   'new-row "New row"
   ;; what the browser shows once a person has signed in there (windows/sign-in.rkt)
   'go-back-to "You can close this page and go back to ~a." 'go-back "You can close this page."
   ;; what is wrong in a number field
   'not-a-number "Enter a number" 'not-whole "Enter a whole number"
   'one-decimal "At most 1 decimal" 'too-many-decimals "At most ~a decimals"
   ;; and in a record (record.rkt)
   'choose-one "Choose one" 'fill-in "Fill this in" 'yes-or-no "Yes or no" 'not-a-text "Enter a text" 'not-right "This is not a right value" 'no-such-field "There is no such field"
   'from-to "From ~a to ~a" 'at-least "At least ~a" 'at-most "At most ~a"
   ;; an extension that ended, and its commands (windows/extension.rkt)
   'extension-ended "It ended by itself." 'extension-memory "It used more memory than it may." 'extension-start "It did not start."
   'extension-nonsense "What it sent makes no sense." 'extension-deaf "It did not take what it was sent." 'extension-command "~a (~a)"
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
   'changes "Changes" 'why "Why" 'step-back "Back" 'step-forward "Forward" 'last-step "Latest" 'record "Record"
   'call-of "~a of ~a" 'not-in-a-call "outside of a call" 'went-to "went to ~a" 'went-to-start "went to before the first" 'shown-now "shown now" 'changed-to "~a: ~a \u2192 ~a"
   'may-differ "can be changed in place, so it may not be what it was" 'followed "~a changed" 'by-step "step ~a, ~a"
   'choose-step "Choose a step above" 'no-changes "Nothing has changed yet" 'not-recorded "Changes are recorded while Record is on"
   'no-reason "No recorded change of a signal reached it"
   'undo-code "Undo code change" 'redo-code "Redo code change" 'code-as-saved "The code that runs is what is in the files" 'code-differs "What runs is not what is in ~a"
   'frame-line "~a ms, ~a laid out, ~a painted" 'drawn "~a% drawn"
   ;; keys pressed in sequence: those so far, and when nothing goes by them
   'keys-so-far "~a \u2026" 'keys-do-nothing "~a does nothing"
   ;; keys, as a menu shows them
   'control "Ctrl" 'alt "Alt" 'shift "Shift"
   'enter "Enter" 'escape "Esc" 'tab "Tab" 'backspace "Backspace" 'delete "Del" 'insert "Ins" 'space "Space"
   'click "Click" 'double-click "Double-click" 'right-click "Right-click"
   ;; what a click or a key does on the thing it is on, and what stands between two of them (mechanisms/command-hints.rkt)
   'does "~a: ~a" 'does-between "   " 'menu "Menu"
   'home "Home" 'end "End" 'page-up "PgUp" 'page-down "PgDn" 'left "Left" 'right "Right" 'up "Up" 'down "Down"))

(define (places text) (length (regexp-match* #rx"~a" text)))
(define words/c
  (flat-named-contract
   'words/c
   (lambda (v)
     (and (hash? v) (immutable? v)
          (for/and ([(name text) (in-hash v)])
            (define english (hash-ref english-words name #f))
            (and english
                 (if (procedure? text)
                     (procedure-arity-includes? text (places english))
                     (and (string? text) (= (places text) (places english))))))))))

(define current-words (make-parameter english-words))
(define (word name . what)
  (define text (hash-ref (current-words) name (lambda () (hash-ref english-words name))))
  (if (procedure? text) (apply text what) (put-in text (for/list ([w (in-list what)]) (if (string? w) w (number->string w))))))
(define (put-in text what)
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
  (parameterize ([current-words (hasheq 'too-many-decimals (lambda (n) (if (< n 5) "few" "many")))])
    (check-equal? (list (word 'too-many-decimals 2) (word 'too-many-decimals 5)) '("few" "many")))
  (check-equal? (word 'too-many-decimals 2) "At most 2 decimals")
  (check-false (words/c (hasheq 'cutt "Cut")) "no such word")
  (check-false (words/c (hasheq 'quit "Beenden")) "it has to say what is quit"))
