#lang scribble/manual
@; The way in: one program grown in steps (rally-demo/tutorial/, which rally-tests/rally-tutorial-test.rkt runs), then recipes, whose
@; examples run when the manual is made, and a table for those who know another toolkit.
@(require scribble/example "program.rkt"
          (for-label racket/base racket/contract/base racket/list racket/string racket/file racket/port rackunit
                     rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test rally/description))

@; Its own evaluator and environment: the programs open windows, on the host that has no screen.
@(define tut (make-base-eval))
@(tut '(begin (current-environment-variables (environment-variables-copy (current-environment-variables)))
              (void (putenv "RALLY_HOST" "headless"))))
@(tut '(require (only-in rally/private/drawing/drawing-backend drawing-backend-read-frame frame-backend) racket/class racket/list racket/string rally/private/windows/window rally/private/runtime/root rally/test rally/private/theme/default))
@(tut '(define (frame-picture f) ((drawing-backend-read-frame (frame-backend f)) f)))
@; A picture of a program of rally-demo/tutorial/ in a window, after (use window).
@(tut '(define (picture module width height use #:theme [theme light-theme])
         (define window ((dynamic-require module 'open-tasks)))
         (define handle (last ((headless-control) 'windows)))
         (define (turns) (for ([_ 5]) (run-host-step!)))
         ((headless-control) 'resize! handle width height 2)
         (root-set-theme! (window-root window) theme)
         (turns)
         (use window)
         (turns)
         (begin0 (frame-picture (first (first ((headless-control) 'presents handle))))
                 (window-close! window))))
@(tut '(define (add-tasks! window)
         (for ([title '("Buy milk" "Call Ada" "Book the room")])
           (type! (find window #:name "New task") title)
           (press! (find window #:name "New task") 'enter))))
@(tut '(define (add-and-tick! window)
         (add-tasks! window)
         (click! (find window #:role 'checkbox #:name "Buy milk"))))

@title[#:tag "tutorial" #:style 'toc]{Getting started}

The first section makes a new program with one command. The second makes a small application, a list of things to do, in seven steps. The next has recipes for common
tasks. The last says what things are called here for those who know @tt{racket/gui} or @tt{gui-easy}. The rest of the manual is
the reference.

@local-table-of-contents[]

@section[#:tag "new-program"]{A new program}

@verbatim|{raco rally-new my-notes}|

This makes the folder @filepath{my-notes} with a small program that works, a test of it, and two descriptions: @filepath{info.rkt}, by which
others install it as a package, and @filepath{my-notes.rktd}, from which @tt{raco rally-bundle} makes an application (@secref["bundle"]). The
command says how to run each. The files are yours to change: nothing reads them again.

@section[#:tag "tasks"]{An application, step by step}

Each step is a whole program, which is also in @filepath{rally-demo/tutorial} of Rally's repository. To start one from there:

@verbatim|{racket rally-demo/tutorial/step-1.rkt}|

@subsection{A window}

@program["step-1.rkt"]

An interface is a tree of elements. @racket[text] makes an element that shows a text, and @racket[column] one that puts
others below each other. @racket[open-window] shows a tree in a window. @racket[wait-for-windows] returns when
the last one is closed: without it the program would end at once.

@(tut '(picture 'rally-demo/tutorial/step-1 360 120 void))

On the screen the window has the desktop's own frame, and light or dark colours as the desktop has them.

The program opens its window from a function, and calls it only in the @racketidfont{main} submodule, which runs when the file is
started and not when another module requires it. A test can then open the window too.

@subsection{A field and a button}

What a program knows and shows is in @tech{signals}. A @racket[signal] holds a value, and tells whatever depends on it
when it changes.

@program["step-2.rkt"]

@(tut '(picture 'rally-demo/tutorial/step-2 360 120 add-tasks!))

There are two signals here that change: the tasks, and what is typed. Everything else is made from them:

@itemlist[
@item{@racket[signal-map] makes a signal from others. @racketidfont{has-text?} is true while there is more than blanks in the field.}
@item{A property of an element can be a signal, in place of a value. @racket[text] is given one of the summary, and
@racket[button]'s @racket[#:enabled?] is @racketidfont{has-text?}. When the signal changes the element does, and nothing else is
made or drawn again. The program never sets a label.}
@item{@racket[signal-set!] and @racket[signal-update!] change a signal, and @racket[signal-peek] reads it. Do this in what the
elements call: @racket[#:action], @racket[#:on-change], @racket[#:on-enter].}]

Data goes one way. The field shows @racketidfont{typed} and does not change it: it reports what is typed, and the program
stores it. So setting @racketidfont{typed} to @racket[""] is all it takes to clear the field.

@racket[row] puts elements beside each other, @racket[#:gap] apart, and an element with a @racket[#:grow] takes the room that is
left. The field has a @racket[#:name] since there is no label before it: a screen reader says it, and tests find the field by it.

@subsection{A list}

A list that can be long is @racket[mutable-items]. It tells what changed, so a view of ten thousand rows changes one of them.

@program["step-3.rkt"]

@(tut '(picture 'rally-demo/tutorial/step-3 360 260 add-and-tick!))

@racket[list-view] shows the items of a @racket[list-source], which says what makes an item the same one after it changed, its
@racket[#:key], and what it is called, its @racket[#:label]. @racket[#:row] makes the elements of a row. It is called for
the rows in view, and again when a row's item changes.

A task is an immutable struct. Ticking one puts a changed copy in its place, with @racket[items-set!], and the list asks for
that row again. The summary needs all of them. @racket[items-revision] is a signal that changes with every change of the
items, so @racketidfont{all-tasks}, made from it, always holds the list as it is now.

@subsection{Menus, a toolbar and keys}

A command is an @racket[action]: its name, its keys, whether it can run now, and what it does. The same one goes in a menu, in a
toolbar and on a button.

@excerpt["step-4.rkt" remove-done hide-done]

@racket['(meta shift #\k)] is Command-Shift-K on macOS and Control-Shift-K elsewhere. The @litchar{&} is before the letter that
chooses the command in an open menu. @racket[#:checked?] makes a command that is on or off: the menu shows a check mark,
and the toolbar a button that stays down.

The menu bar is the application's. macOS shows it at the top of the screen, and elsewhere Rally draws it in the window.

@excerpt["step-4.rkt" set-menu-bar!]

@racket[edit-menu] is the usual list of editing commands, which work on the field that has the keyboard.

The list now shows @racketidfont{shown}, the tasks without those that are done while they are hidden. @racket[items-filter]
gives items that follow others:

@excerpt["step-4.rkt" shown]

The toolbar goes above the rest, and is as wide as the window:

@excerpt["step-4.rkt" open-window]

@(tut '(picture 'rally-demo/tutorial/step-4 360 300 add-and-tick!))

@subsection{Files, and closing with changes}

The tasks are kept in a file, a line for each. The program remembers what is in the file, and there are changes to save while
the tasks are not equal to that. A task that is ticked and unticked again is no change.

@excerpt["step-5.rkt" task->line line->task path saved unsaved?]

@racket[choose-file] and @racket[ask-choice] show the system's own dialogs. They return at once, and call the procedure they
were given when the person has answered. What is to happen next is therefore passed on, as @racketidfont{next}:

@excerpt["step-5.rkt" save! once-kept]

Opening another file goes through the same question:

@excerpt["step-5.rkt" choose-and-open! open save]

When reading or writing fails, the person is told, and the tasks stay as they are. The file is written with
@racket[call-with-atomic-output-file], so that a full disk does not leave half of one.

@excerpt["step-5.rkt" tell! open-file! write-file!]

Before the person closes the window, @racket[open-window] asks @racket[#:can-close?]. When there are changes the answer is
@racket[#f], and the window is closed later, once the person has said what to do with them:

@excerpt["step-5.rkt" close! can-close? window]

A program with one file to a window need not write any of this: @racketmodname[rally/documents] has a document that opens and saves its
file, asks before changes are lost, and finds unsaved work again after a crash (@secref["documents"]).

@(tut '(picture 'rally-demo/tutorial/step-5 360 300 add-and-tick! #:theme dark-theme))

@subsection{A test}

With the environment variable @envvar{RALLY_HOST} set to @tt{headless}, windows open without a screen. @racketmodname[rally/test]
finds what is in one by its role and its name, as a screen reader does, and clicks and types as a person does.

@program["tasks-test.rkt"]

@racket[current-choice-answer] and @racket[current-file-choice] answer the dialogs. When @racket[find] finds nothing,
its error shows what there is. To see what a window looks like in a test, save a picture of it: @racket[(call-with-output-file "window.png" (lambda (o) (write-bytes (write-picture (headless-picture window)) o)))].

@subsection{A program to give away}

@tt{raco exe} makes a program of the file, and @tt{raco distribute} puts it in a folder with all it needs, Racket included:

@verbatim|{raco exe --gui -o Tasks step-5.rkt
raco distribute Tasks-app Tasks.app     # on macOS; Tasks elsewhere, Tasks.exe on Windows}|

The folder @filepath{Tasks-app} runs on a computer of the same kind that has no Racket. On Linux and Windows a screen reader can use the
packaged program only if Rally's AccessKit library was installed or built before (@secref["accesskit"]).

@subsection{Seeing changes while you work}

@verbatim|{racket -l- rally/live step-5.rkt}|

This starts the program and loads it again each time the file is saved, in the window that is open. See
@racketmodname[rally].

@subsection{Larger examples}

@filepath{rally-demo/apps} has whole applications to use and to read. @filepath{notepad.rkt} is a text editor with find and
replace, @filepath{cardfile.rkt} a list of people with a form, search and undo, and @filepath{calculator.rkt} a grid of buttons over
one pure function. @filepath{files.rkt}, which the first two share, is this section's file handling made into a module.
@filepath{rally-demo/gallery.rkt} shows each of Rally's elements and controls at work.

@section[#:tag "recipes"]{Recipes}

@(define cook (make-base-eval))
@(cook '(begin (current-environment-variables (environment-variables-copy (current-environment-variables)))
               (void (putenv "RALLY_HOST" "headless"))))
@(cook '(require (only-in rally/private/drawing/drawing-backend drawing-backend-read-frame frame-backend) racket/class racket/file racket/list racket/string rally/private/tree/action rally/private/paint-kit/base rally/private/controls/record-form rally/private/controls/simple
                 rally/private/controls/task-view rally/private/controls/number-field
                 rally/element rally/private/elements/list-view rally/private/elements/signal-view rally/private/elements/text-field
                 rally/private/base/geom rally/private/drawing/gfx rally/private/host/headless rally/private/windows/window rally/private/mechanisms/item-source rally/private/mechanisms/items rally/private/mechanisms/layout
                 rally/private/runtime/root rally/private/tree/semantics rally/private/tree/signal rally/private/mechanisms/style rally/private/tree/subscribe rally/private/drawing/system-look rally/private/drawing/theme rally/private/theme/default
                 (except-in rally/test handle?)))
@; What an element looks like in a window of that size, after (use host).
@(cook '(define (frame-picture f) ((drawing-backend-read-frame (frame-backend f)) f)))
@(cook '(define (picture el width height [use void] #:theme [theme light-theme])
          (define host (make-headless el #:width width #:height height #:theme theme #:scale 2))
          (headless-frame! host)
          (use host)
          (headless-frame! host)
          (headless-picture host)))
@; The same for the window opened last.
@(cook '(define (picture-of window width height)
          (define handle (last ((headless-control) 'windows)))
          ((headless-control) 'resize! handle width height 2)
          (root-set-theme! (window-root window) light-theme)
          (for ([_ 5]) (run-host-step!))
          (frame-picture (first (first ((headless-control) 'presents handle))))))

Each of these is a function that makes an element. Put the element in a window with @racket[open-window], or in a @racket[row] or
a @racket[column] with others.

@subsection{A form that checks its fields}

Keep what the form is about in one immutable struct. @racket[record-form] shows a field for each part of it, and gives a new
struct when one changes. A field that is not text says how to read it and what is wrong with it.

@examples[#:eval cook #:label #f #:no-prompt
(struct server (name port secure?) #:transparent)

(define (server-form current)          (code:comment "a signal of a server")
  (define port
    (text-entry #:format number->string
                #:parse (parse-with string->number "Enter a number")
                #:validate (lambda (n)
                             (and (not (<= 1 n 65535)) "Between 1 and 65535"))))
  (record-form (list (record-field server name "Name")
                     (record-field server port "Port" port)
                     (record-field server secure? "Encrypt" (check-entry)))
               current
               #:on-change (lambda (new) (signal-set! current new))))]

@(cook '(picture (column #:padding 12 (server-form (signal (server "main" 80 #t)))) 300 150
                 (lambda (host) (type! (find host #:role (quote text-input) #:name "Port") "x") (press! host 'tab))))

A wrong text never gets into the struct, and is not called wrong while it is being typed. Before saving, call
@racket[record-form-check!]: it shows what is wrong, puts the caret there, and gives an empty list when all is right.
A question about unsaved changes should also count @racket[record-form-pending].

@subsection{A dialog}

A dialog is a window with an owner. It works on a copy, and hands it over when the person presses OK.

@examples[#:eval cook #:label #f #:no-prompt
(define (edit-server! owner given on-done)
  (define draft (signal given))
  (define form (server-form draft))
  (define (ok!)
    (when (null? (record-form-check! form))
      (window-close! dialog)
      (on-done (signal-peek draft))))
  (define (cancel!) (window-close! dialog))
  (define dialog
    (open-window (column #:padding 12 #:gap 12
                         #:keys (hash 'enter ok! 'escape cancel!)
                         form
                         (row #:gap 8 #:align-self 'end
                              (button "Cancel" #:action cancel!)
                              (button "OK" #:style-class 'accent #:action ok!)))
                 #:title "Server" #:width 300 #:height 216
                 #:owner owner #:modal? #t #:resizable? #f #:menu-bar? #f))
  dialog)]

@(cook '(let* ([owner (open-window (text "") #:title "Servers")] [given #f]
               [dialog (edit-server! owner (server "main" 80 #t) (lambda (new) (set! given new)))])
          (define shown (picture-of dialog 300 216))
          (click! (find dialog #:role 'button #:name "OK"))
          (unless (and (window-closed? dialog) (equal? given (server "main" 80 #t))) (error "the dialog's OK did not work"))
          (window-close! owner)
          shown))

@racket[#:modal?] keeps the owner from taking input meanwhile. The function returns at once, and the answer comes to
@racketidfont{on-done}. For a question that needs only a few buttons, use @racket[ask-choice].

@subsection{A list with a search field}

@examples[#:eval cook #:label #f #:no-prompt
(define (matches? item s)
  (string-contains? (string-downcase item) (string-downcase s)))

(define (searched-list items)
  (define sought (signal ""))
  (define found
    (items-filter (signal-map (lambda (s) (lambda (item) (matches? item s)))
                              sought)
                  items))
  (column #:gap 8
          (text-field sought #:name "Search" #:placeholder "Search"
                      #:on-change (lambda (s) (signal-set! sought s)))
          (list-view #:grow 1 #:name "Found" #:source (list-source found))))]

@(cook '(picture (column #:padding 12 (searched-list (mutable-items '("Apple" "Apricot" "Banana" "Cherry" "Grape")))) 260 170
                 (lambda (host) (type! (find host #:name "Search") "ap"))))

@racket[items-filter] takes a signal of a predicate, so the list follows the search as well as the items.
@racket[items-sort] does the same for an order, and the two can be put one on the other.

@subsection[#:tag "find-in-text"]{Finding in a text}

@racket[text-search] says what to look for, and @racket[search-source] marks every place of it in a text. The marks are a signal,
so they follow what is typed. Both functions of the text, @racket[text-search] and @racket[search-count], are in @racketmodname[rally/text],
and the marks in @racketmodname[rally/editor].

@(cook '(require (only-in rally/text text-search search-count string->rope) (only-in rally/editor search-source) (only-in rally text-area)))
@examples[#:eval cook #:label #f #:no-prompt
(define (searched-text note)          (code:comment "a signal of a string")
  (define sought (signal ""))
  (define search                      (code:comment "#f while nothing is sought")
    (signal-map (lambda (s) (and (not (string=? s "")) (text-search s)))
                sought))
  (define (how-many)
    (define s (signal-ref search))
    (if s
        (format "~a found" (search-count s (string->rope (signal-ref note))))
        ""))
  (column #:gap 8
          (text-field sought #:name "Find" #:placeholder "Find"
                      #:on-change (lambda (s) (signal-set! sought s)))
          (text (computed how-many))
          (text-area note #:name "Note" #:grow 1
                     #:on-change (lambda (s) (signal-set! note s))
                     #:decorations
                     (signal-map (lambda (s) (if s (search-source s) '()))
                                 search))))]

@(cook '(picture (column #:padding 12 (searched-text (signal "one fish, two fish\nred fish, blue fish"))) 260 170
                 (lambda (host) (type! (find host #:name "Find") "fish"))))

@subsection{The details of the chosen row}

Keep the key of the chosen row in a signal, and give the list that signal. @racket[signal-view] shows what a function makes of a
signal's value.

@examples[#:eval cook #:label #f #:no-prompt
(define (browser people)              (code:comment "a hash: name -> town")
  (define chosen (signal #f))
  (define names (sort (hash-keys people) string<?))
  (define (details name)
    (text (if name
              (format "~a lives in ~a." name (hash-ref people name))
              "Choose somebody.")))
  (row #:gap 12
       (list-view #:width 110 #:name "People" #:source (list-source names)
                  #:selected chosen
                  #:on-select (lambda (name) (signal-set! chosen name)))
       (signal-view chosen details #:grow 1)))]

@(cook '(picture (row #:padding 12 (browser (hash "Ada" "London" "Emmy" "Erlangen" "Sofia" "Stockholm"))) 340 120
                 (lambda (host) (click! (find host #:name "Emmy")))))

@subsection{Work that takes a while}

The interface has one thread, and nothing is drawn while a function runs on it. @racket[task-view] runs work on another thread,
and shows something until it is done:

@examples[#:eval cook #:label #f #:no-prompt
(define (word-count path)             (code:comment "a signal of a path")
  (task-view path
             (lambda (p) (length (string-split (file->string p))))
             #:pending (lambda () (text "Counting..."))
             #:done (lambda (n) (text (format "~a words" n)))
             #:failed (lambda (e) (text "This file cannot be read."))))]

@(cook '(let* ([file (make-temporary-file)] [host (make-headless (word-count (signal file)) #:theme light-theme)])
          (display-to-file "one two three" file #:exists 'truncate)
          (void (wait-until host (lambda () (pair? (find-all host #:role 'label #:name #rx"words|cannot")))))
          (delete-file file)))

When the path changes, or the view is taken away, the work is stopped.

Work that a person starts with a button and may cancel is a thread under a custodian of its own. Shutting that down ends the thread and closes
what it had open, such as a connection. The answer goes to the interface's thread with @racket[call-soon]:

@(cook '(require (only-in rally call-soon)))
@examples[#:eval cook #:label #f #:no-prompt
(define (send-button request)         (code:comment "a procedure that takes long")
  (define said (signal ""))
  (define running (signal #f))        (code:comment "the custodian of what runs")
  (define (answer! mine what)
    (when (eq? mine (signal-peek running))   (code:comment "not cancelled meanwhile")
      (signal-set! running #f)
      (signal-set! said what)))
  (define (send!)
    (define mine (make-custodian))
    (signal-set! running mine)
    (signal-set! said "Sending...")
    (parameterize ([current-custodian mine])
      (thread (lambda ()
                (define what
                  (with-handlers ([exn:fail? (lambda (e) "It could not be sent.")])
                    (request)))
                (call-soon (lambda () (answer! mine what)))))))
  (define (cancel!)
    (custodian-shutdown-all (signal-peek running))
    (signal-set! running #f)
    (signal-set! said "Cancelled"))
  (row #:gap 8 #:align 'center
       (button "Send" #:enabled? (signal-map not running) #:action send!)
       (button "Cancel" #:enabled? (signal-map custodian? running) #:action cancel!)
       (text said)))]

@(cook '(let ([window (open-window (send-button (lambda () "Sent")))])
          (click! (find window #:name "Send"))
          (void (wait-until window (lambda () (pair? (find-all window #:name "Sent")))))
          (window-close! window)))

For a thread of your own, there is one rule: it must not change elements or signals. It sends what it has to say with
@racket[signal-post!], which the interface's thread stores at its next turn:

@examples[#:eval cook #:label #f #:no-prompt
(define (copy-files! files copied)
  (code:comment "copied: a signal of a number from 0 to 1")
  (thread (lambda ()
            (for ([f files] [i (in-naturals 1)])
              (sleep 0.01)            (code:comment "copy f here")
              (signal-post! copied (/ i (length files)))))))]

@(cook '(let ([p (signal 0)])
          (define host (make-headless (text (signal-map number->string p)) #:theme light-theme))
          (copy-files! '(a b) p)
          (void (wait-until host (lambda () (eqv? (signal-peek p) 1))))))

To run something on the interface's thread, use @racket[call-soon] or @racket[call-after], or @racket[call-now], which waits for it.
The program's own main thread is such a thread too, once a window is open.

@subsection{Light, dark and colours of your own}

A window follows the desktop between light and dark by itself. To change the accent colour, give @racket[open-window] the
theme as a function of what the desktop says of looks:

@examples[#:eval cook #:label #f #:no-prompt
(define themes
  (for/hash ([mode '(light dark)])
    (values mode (fluent-theme #:scheme mode #:accent "#8E4585"))))

(define (open-plum-window el)
  (open-window el #:title "Plum"
               #:follow-appearance (lambda (look) (hash-ref themes (system-look-scheme look)))))]

@(cook '(void (window-close! (open-plum-window (text "")))))
@(cook '(define (plum mode)
          (picture (row #:padding 12 #:gap 8 #:align 'center
                        (button "Save" #:style-class 'accent) (button "Cancel") (checkbox "Keep a copy" #:checked? #t))
                   300 56 #:theme (hash-ref themes mode))))
@(cook '(plum 'light))

@(cook '(plum 'dark))

@racket[system-look-scheme] is in @racketmodname[rally/system]. For a switch of the program's own, let the function read a signal too. The
window follows it, as it follows the desktop:

@examples[#:eval cook #:label #f #:no-prompt
(define wanted (signal 'system))      (code:comment "or 'light, or 'dark")

(define (theme-for look)
  (case (signal-ref wanted)
    [(system) (system-theme look)]
    [else (fluent-theme #:scheme (signal-ref wanted)
                        #:accent (system-look-accent look))]))

(define (open-with-switch el)
  (open-window (column #:padding 12 #:gap 8
                       (checkbox "Dark" #:on-change
                                 (lambda (on?) (signal-set! wanted (if on? 'dark 'light))))
                       el)
               #:title "Notes" #:follow-appearance theme-for))]

@(cook '(let ([w (open-with-switch (text ""))])
          (click! (find w #:role 'checkbox))
          (for ([_ 3]) (run-host-step!))
          (unless (eq? (theme-axis (property (window-content w) 'theme) 'scheme) 'dark) (error "the switch does nothing"))
          (window-close! w)))

In a program, name colours by what they are for, such as @racket['text-2] or @racket['accent], and not by a value; then they are right in
both. @secref["themes"] lists the names. @racket[theme-refine] adds rules for how an element looks (@secref["styles"]).

@subsection[#:tag "own-control"]{A control of your own}

Most controls are other elements put together, and a function is all they need:

@examples[#:eval cook #:label #f #:no-prompt
(define (stars rating #:on-change on-change)
  (code:comment "rating: a signal of a number from 0 to 5")
  (row #:gap 2 #:role 'group #:name "Rating"
       (for/list ([n (in-range 1 6)])
         (define star
           (signal-map (lambda (r) (if (<= n r) "\u2605" "\u2606")) rating))
         (button star #:name (format "~a of 5" n)
                 #:style-class 'subtle
                 #:action (lambda () (on-change n))))))]

@(cook '(let ([rating (signal 3)])
          (picture (row #:padding 12 (stars rating #:on-change (lambda (n) (signal-set! rating n)))) 290 56)))

One that should take every keyword of the control it is made from is a @racket[define-control].

When no other element draws what you need, define one with @racket[define-element]. It says how large it wants to be, how it is
painted, and what it means to somebody who cannot see it:

@examples[#:eval cook #:label #f #:no-prompt
(define-element gauge
  #:properties (append look-properties
                       (properties [value 0 paint accessibility]
                                   [label "" accessibility]))
  #:intrinsic (lambda (el) (size 160 12))
  #:paint (lambda (el g w h)
            (define look (element-look el))
            (draw-box! g 0 0 w h look)
            (define full (* w (property el 'value)))
            (fill-rect! g (look-ref look 'foreground) 0 0 full h))
  #:semantics (lambda (el)
                (semantics #:role 'progress #:name (property el 'label)
                           #:value (property el 'value))))

(define-element-style gauge-style
  [background 'surface border 'stroke border-width 1 foreground 'accent])

(define gauge-theme (theme-refine light-theme 'gauge gauge-style))]

@(cook '(picture (row #:padding 12 (gauge #:value 0.6 #:label "Disk used")) 190 40 #:theme gauge-theme))

The words after a property say what a change of it asks for: here to paint again, and to tell a screen reader. The value may be a
signal, as for every element. @racketmodname[rally/element] has the rest: events, focus, children, drag and drop.

@subsection{Remembering where a window was}

@racket[window-placement] gives a window's place and size, and @racket[open-window]'s @racket[#:placement] takes it. The entry
of @racket[window-placement] has the whole program.

@section[#:tag "coming-from"]{Coming from racket/gui or gui-easy}

@tt{gui-easy} is the nearer of the two: there too a view is made by functions, and follows observables. Rally does not use the
widgets of the system, and nothing here loads @tt{racket/gui}; on macOS and Windows a process can use only one of them.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ()) #:style 'boxed
(list (list @bold{racket/gui} @bold{gui-easy} @bold{Rally})
      (list @tt{(new frame% ...)} @tt{(render (window ...))} @racket[open-window])
      (list @tt{(yield ...)} @elem{} @racket[wait-for-windows])
      (list @elem{a variable, and @tt{set-label}} @elem{@tt|{(@ v)}|, an observable} @elem{@racket[signal]})
      (list @elem{} @tt{obs-map, ~>} @racket[signal-map])
      (list @elem{} @tt{obs-update!, <~} @racket[signal-update!])
      (list @elem{} @tt{obs-peek} @racket[signal-peek])
      (list @elem{} @tt{obs-observe!} @elem{@racket[signal-observe!], in @racket[while-attached!]})
      (list @tt{queue-callback} @tt{queue-callback} @elem{@racket[call-soon], @racket[signal-post!]})
      (list @tt{timer%} @tt{timer%} @racket[call-after])
      (list @tt{vertical-panel%} @tt{vpanel} @racket[column])
      (list @tt{horizontal-panel%} @tt{hpanel} @racket[row])
      (list @elem{} @elem{} @racket[grid])
      (list @tt{message%} @tt{text} @racket[text])
      (list @tt{button%} @tt{button} @racket[button])
      (list @tt{check-box%} @tt{checkbox} @racket[checkbox])
      (list @tt{text-field%} @tt{input} @racket[text-field])
      (list @tt{choice%} @tt{choice} @racket[choice])
      (list @tt{slider%} @tt{slider} @racket[slider])
      (list @tt{gauge%} @tt{progress} @racket[progress])
      (list @tt{list-box%} @tt{table} @elem{@racket[list-view], @racket[data-grid]})
      (list @elem{} @tt{list-view} @elem{@racket[keyed-view], or @racket[list-view] with @racket[#:row]})
      (list @tt{change-children} @tt{if-view, cond-view} @elem{@racket[signal-view], or @racket[#:visible?]})
      (list @tt{canvas%} @tt{canvas} @elem{@racket[canvas], @racket[define-element]})
      (list @elem{@tt{text%} in an @tt{editor-canvas%}} @elem{} @racket[text-view])
      (list @tt{menu-bar%} @tt{menu-bar} @elem{@racket[menu-bar] of @racket[action]s, @racket[set-menu-bar!]})
      (list @tt{get-file, put-file} @tt{get-file, put-file} @racket[choose-file])
      (list @tt{message-box} @elem{} @racket[ask-choice])
      (list @elem{} @elem{} @racketmodname[rally/test]))]

What is most likely to surprise:

@itemlist[
@item{A control never changes the value it was given. If a checkbox given a signal does not tick, its
@racket[#:on-change] does not set the signal.}
@item{A dialog returns at once, and its answer comes later. @racket[wait-for-answer] is there for code that cannot be
written so.}
@item{There are no eventspaces. All windows, signals and elements belong to one thread, which Rally starts; others use @racket[signal-post!]
or @racket[call-soon].}
@item{An element is in one place. Make another with the same function to show the same thing twice; both follow the same
signals.}]
