#lang racket/base
;; The kit's own words, as Rally's are in words.rkt: every word that a control of the kit shows, or tells a screen reader,
;; that the application did not give it.
;;
;;   (kit-word 'dismiss)     "Dismiss"
;;   (kit-word 'of "3" "5")  "3 of 5": where the text has ~a, what is given goes in, in order
;;   (current-kit-words)     a parameter: a table from a word's name to its text, for the words that are to be others
(require racket/contract/base racket/string)
(provide (contract-out
          [english-kit-words kit-words/c]
          [kit-words/c flat-contract?]
          [current-kit-words (parameter/c kit-words/c)]
          [kit-word (->i ([name (lambda (v) (hash-has-key? english-kit-words v))])
                         #:rest [what (listof string?)]
                         #:pre/name (name what) "a string for each ~a in the text"
                         (= (length what) (places (hash-ref english-kit-words name)))
                         [_ string?])]))

(define english-kit-words
  (hasheq
   ;; the command palette
   'commands "Commands" 'find-command "Find a command" 'no-commands "No command has that name"
   ;; a picker: a list with nothing that goes with what is typed, one that is still coming, and the way back
   'nothing-found "Nothing found" 'looking "Looking\u2026" 'step-back "Back"
   ;; what to do in place of something that is off
   'instead "What to do instead" 'nothing-instead "There is nothing to do about it here"
   ;; an info bar: its kinds, which only a screen reader says, and its button
   'info "Information" 'success "Done" 'caution "Warning" 'error "Error" 'dismiss "Dismiss"
   ;; a breadcrumb: itself, the place shown, and the button for the places left out
   'path "Path" 'current "~a, current" 'more-places "More places"
   ;; a pager's page
   'of "~a of ~a"
   ;; a navigation sidebar and a pager
   'sections "Sections" 'pages "Pages" 'previous-page "Previous page" 'next-page "Next page"
   ;; a wizard
   'step "Step ~a of ~a: ~a" 'progress "Progress" 'back "Back" 'next "Next" 'finish "Finish" 'cancel "Cancel"
   ;; a colour picker: its swatches, its sliders and its field
   'colors "Colors" 'black "Black" 'gray "Gray" 'white "White" 'red "Red" 'orange "Orange" 'yellow "Yellow"
   'green "Green" 'teal "Teal" 'blue "Blue" 'purple "Purple" 'pink "Pink" 'brown "Brown"
   'red-part "Red" 'green-part "Green" 'blue-part "Blue" 'hex "Hexadecimal color"
   'not-a-color "Six digits from 0 to 9 and A to F"
   ;; a theme picker
   'themes "Themes"
   ;; a key profile picker, and the profile of the computer's own keys
   'key-profiles "Shortcuts" 'system-keys "System"
   ;; a progress ring and a shortcut recorder
   'percent "~a%" 'busy "Busy" 'press-keys "Press the keys" 'no-shortcut "No shortcut"
   ;; a loading outline, and a notice's button
   'loading "Loading" 'undo "Undo"
   ;; a history list: its columns, a change with no name of its own, the person, and what its button does
   'changes "Changes" 'change "Change" 'who "Who" 'when "When" 'edit "Edit" 'you "You" 'no-changes "No changes yet"
   'undo-count "Undo ~a Changes" 'one-goes-too "1 later change builds on this one and goes with it"
   'some-go-too "~a later changes build on this one and go with it" 'in-the-way "Another change is in the way"
   ;; a look at what is under the pointer
   'preview "Preview"
   ;; a console, and a picture in it
   'console "Console" 'picture "Picture"
   ;; what is said when the program's code failed, in a part of it or not, and what a person can do
   'failed "Something went wrong: ~a" 'part-failed "“~a” has a problem: ~a" 'try-again "Try Again" 'skip "Skip" 'look-inside "Look Inside"
   ;; a value as a tree: itself, the parts that have no name of their own, and what sort of thing a row is
   'value "Value" 'value-fails "Cannot be read" 'value-key "key" 'value-value "value" 'value-holds "holds" 'value-datum "datum" 'value-place "written at"
   'value-nowhere "no known place" 'value-gone "gone" 'value-message "message" 'value-calls "calls" 'value-hidden "hidden fields" 'value-field "field ~a"
   'value-unprintable "cannot be printed" 'value-range "~a to ~a" 'value-signal "a signal that holds ~a"
   'value-list "list of ~a" 'value-vector "vector of ~a" 'value-mutable-vector "mutable vector of ~a" 'value-hash "hash of ~a" 'value-mutable-hash "mutable hash of ~a"
   'value-set "set of ~a" 'value-string "~a characters" 'value-procedure "takes ~a" 'value-contract "contract ~a"
   ;; the developer's prompt, and what failed, each in a window
   'prompt-of "Prompt: ~a" 'prompt-says "Expressions are evaluated in ~a. ,help says what else there is." 'evaluating "At work" 'clear "Clear"
   'inside "Inside: ~a" 'raised "raised" 'in-element "in" 'called-for "called for" 'part-of "part" 'made-at "made at" 'at-fault "at fault" 'the-program "the program"
   ;; a door for other programs: its switch and the question before it, the question about one that comes, and the sign
   'let-programs "Let other programs use ~a" 'let-programs-ask "Let other programs use ~a?" 'turn-on "Turn On"
   'let-programs-detail
   (string-append "A program that you let in can read all the text in the windows of ~a, except passwords, and can do there what you can do. "
                  "If it is an AI assistant, what it reads may be sent to the company that runs it, and a text that it reads, such as a letter, "
                  "could mislead it into doing what you did not ask for. You are asked about each program that comes. This turns off when you quit.")
   'let-in "Let “~a” use ~a?"
   'let-in-detail
   (string-append "A program says that this is its name; that is not checked. Allow lets it read all the text in the windows of ~a, except passwords, "
                  "and do there what you can do. Read Only lets it read. If you did not just start such a program, refuse it.")
   ;; for a door that has requests of the program's own, or cannot press anything: ~a is the program, then what a client may do besides reading, then the second button
   'let-programs-detail-with
   (string-append "A program that you let in can read all the text in the windows of ~a, except passwords~a. "
                  "If it is an AI assistant, what it reads may be sent to the company that runs it, and a text that it reads, such as a letter, "
                  "could mislead it into asking for what you did not want. You are asked about each program that comes. This turns off when you quit.")
   'let-in-detail-with
   (string-append "A program says that this is its name; that is not checked. Allow lets it read all the text in the windows of ~a, except passwords~a. "
                  "~a If you did not just start such a program, refuse it.")
   'let-in-detail-read
   (string-append "A program says that this is its name; that is not checked. Read Only lets it read all the text in the windows of ~a, except passwords~a. "
                  "If you did not just start such a program, refuse it.")
   'and-give ", and what else this program gives out, also of what no window shows" 'and-press ", and do in the windows what you can do" 'and-do ", and do what this program offers it without asking you" 'and-ask ", and put questions to you, one at a time"
   'ask-lets "Read and Ask lets it read, and put questions to you, one at a time." 'read-lets "Read Only lets it read." 'read-and-ask "Read and Ask"
   'allow "Allow" 'read-only "Read Only" 'refuse "Refuse"
   'programs-may "Other programs may ask to use ~a" 'programs-in "Connected to ~a: ~a" 'stop "Stop"
   ;; an extension: the question before it is turned on (~a is the program; then its requests), and where it shows
   'extension-ask "Turn on the extension “~a”?"
   'extension-detail
   (string-append "An extension is a program that somebody else wrote. This one runs apart from ~a: it can't open your files, use the network or see your windows. "
                  "It knows what you type and do in the part that it shows.")
   'extension-reads "It can get: ~a." 'extension-asks "It can ask you: ~a." 'extension-acts "It can do without asking you: ~a."
   'extension-less "Read and Ask leaves out what it could do without asking you."
   'extension-from "From the extension “~a”" 'extension-slow "It is not answering."
   ;; a scripting prompt: its switch and the question before it, a script that was pasted, and what it says of a script
   'scripting "Scripting in ~a" 'scripting-ask "Turn on scripting in ~a?"
   'scripting-detail
   (string-append "Scripting lets you type commands that change what is in ~a, many at a time. If somebody asks you to turn this on and to paste something, "
                  "they may be trying to misuse it. Use only commands that you understand.")
   'script-help "Type (help) for the commands." 'script-runs "The script is at work" 'script-busy "A script is still at work. Stop it first."
   'command-off "~a is off now." 'allowed-by "(~a) would allow it."
   'script-stopped "Stopped." 'script-memory "The script took too much memory and was ended. What scripts have defined is gone." 'script-prints "The script prints too much and was ended."
   'run-pasted "Run what you pasted?"
   'run-pasted-detail "The commands can change what is in ~a. Run them only if you know what they do, or trust the person who wrote them."
   'run "Run" 'not-run "It was not run."
   ;; a calendar; the names of months and days are here until rally/platform/locale has them (#348)
   'calendar "Calendar" 'days "Days" 'previous-month "Previous month" 'next-month "Next month" 'choose-date "Choose a date"
   ;; a font picker and a time picker
   'fonts "Fonts" 'find-font "Find a font" 'sample "Sample" 'font-size "Size" 'font-weight "Weight" 'italic "Italic"
   'light "Light" 'regular "Regular" 'medium "Medium" 'semibold "Semibold" 'bold "Bold" 'heavy "Heavy"
   'time "Time" 'hour "Hour" 'minute "Minute" 'choose-time "Choose a time"
   'month-year "~a ~a"
   'january "January" 'february "February" 'march "March" 'april "April" 'may "May" 'june "June" 'july "July"
   'august "August" 'september "September" 'october "October" 'november "November" 'december "December"
   'sunday "Su" 'monday "Mo" 'tuesday "Tu" 'wednesday "We" 'thursday "Th" 'friday "Fr" 'saturday "Sa"))

(define (places text) (length (regexp-match* #rx"~a" text)))

(define kit-words/c
  (flat-named-contract
   'kit-words/c
   (lambda (v)
     (and (hash? v) (immutable? v)
          (for/and ([(name text) (in-hash v)]) 
            (define english (hash-ref english-kit-words name #f))
            (and english (string? text) (= (places text) (places english))))))))

(define current-kit-words (make-parameter english-kit-words))
(define (kit-word name . what)
  (define text (hash-ref (current-kit-words) name (lambda () (hash-ref english-kit-words name))))
  ;; between the pieces, so a ~a in what is given stays
  (string-append* (let next ([pieces (string-split text "~a" #:trim? #f)] [what what])
                    (if (null? what) pieces (list* (car pieces) (car what) (next (cdr pieces) (cdr what)))))))
