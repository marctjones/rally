#lang scribble/manual
@(require (for-label racket/base racket/contract/base rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/sign-in rally/editor rally/draw rally/element rally/test))

@title[#:tag "application-files" #:style 'toc]{Applications, documents and settings}

What a program does as a whole, whatever its windows show. Documents are in @racketmodname[rally/documents], and the rest is in @racketmodname[rally].

@local-table-of-contents[]

@section[#:tag "application"]{The application}
@declare-exporting[rally]

@racketblock[
(define (open files)
  (if (null? files) (open-notes #f) (for-each open-notes files)))
(module+ main
  (run-application open #:id "org.example.notes" #:name "Notes"
                   #:files (vector->list (current-command-line-arguments))
                   #:settings (action 'settings "Settings\u2026" #:keys '((meta #\,)) #:run show-settings)
                   #:about (action 'about "About Notes" #:run show-about)))]

@defproc[(run-application [open (-> (listof path?) any)]
                          [#:id id string?]
                          [#:name name string?]
                          [#:files files (listof path-string?) '()]
                          [#:links links (listof string?) '()]
                          [#:on-link on-link (-> string? any) void]
                          [#:link-schemes schemes (listof string?) '()]
                          [#:one-copy? one-copy? boolean? #t]
                          [#:stay? stay? boolean? #f]
                          [#:settings settings (or/c #f action?) #f]
                          [#:about about (or/c #f action?) #f])
         boolean?]{Runs a program as an application of the desktop, and returns once its windows are closed.

@racket[open] is called with the files to open, on the @tech{interface thread}. The first call is the program's start, with
@racket[files] and what the person opened in the desktop to start it, perhaps none. Later calls are for files opened while the program
runs: with a double click, on its Dock icon, or by starting it again. It is also called with none when the person asks for the
program and no window is open. @racket[on-link] gets the links, such as @racket["notes:today"], that the desktop hands the
program and those in @racket[links].

@racket[schemes] names the links that are the program's own, as @racket["notes"] for @racket["notes:today"], in small letters and without the colon; its description says the
same when it is packaged (@secref["bundle"]). A string in @racket[files] that starts as such a link is then taken for one, so the command line can be given as it is, and @racket[on-link] gets no other
links, and none that is longer than 16,000 letters or has a letter that an address can't have. @bold{Such a link comes from a stranger}: any page on the web can send it with one click. Let it show something or
go somewhere. Before anything is changed, sent or deleted, ask the person. @racket[open] is called at the start before @racket[on-link], also when the program was started by a link.

With @racket[one-copy?], a second start hands its files and links to the copy that runs already, which comes to the front, and
@racket[run-application] returns @racket[#f] at once.

With @racket[stay?], the program goes on when its last window closes, until the person quits it or it calls
@racket[quit-application!]: for one that a @racket[set-global-key!] calls back.

@racket[settings] and @racket[about] go where the system has these commands: in the application's own menu on macOS. Elsewhere they stay
where the program's menu bar has them; when it has them nowhere, Settings is added to the first menu, and About in a Help menu.

@racket[id] is one for all versions of the program, usually a domain's name backwards. @racket[name] is what a person reads. Which kinds
of file and link the desktop opens with the program is said when it is packaged.}
@defproc[(quit-application!) void?]{Closes every window as its close box would, asking where it asks, and ends the application once
they are closed.}
@defproc[(current-application) (or/c #f application?)]{The application, while @racket[run-application] runs.}
@deftogether[(@defproc[(application? [v any/c]) boolean?]{}
              @defproc[(application-id [application application?]) string?]{}
              @defproc[(application-name [application application?]) string?]{})]{What @racket[run-application] was given.}

@subsection[#:style 'unnumbered]{Recent files}

@defthing[recent-files signal?]{The files opened or saved last, the newest first, ten at most, as paths. It is a
@racket[setting], so it is kept on disk once @racket[keep-settings!] has been called. A @racket[document] sees to it by itself.}
@defproc[(note-recent-file! [path path-string?]) void?]{Puts the file at the front of @racket[recent-files]. In an application
the system's own list has it too, as the Dock, the task bar and file dialogs show it.}
@defproc[(forget-recent-files!) void?]{Empties @racket[recent-files]. The system's list stays.}
@defproc[(recent-files-menu [open (-> path? any)]) signal?]{Open Recent, for a menu: a submenu of the recent files that are still there,
which calls @racket[open] with the chosen one. Nothing shows while there are none. @racket[document-menu] has it.}

@subsection[#:style 'unnumbered]{Applications, from @racketmodname[rally/test]}
@declare-exporting[rally/test]

@defproc[(headless-open-files! [files (listof path-string?)] [#:links links (listof string?) '()]) void?]{The desktop hands the running
application files and links.}

@section[#:tag "documents"]{Documents}
@declare-exporting[rally/documents]
@defmodule[rally/documents #:no-declare]

What a program that edits files does with them: New, Open, Save and Save As, asking before changes are lost, keeping a copy
of unsaved work that outlives a crash, and noticing that another program changed the file. The program says what its
content is and how it is read and written.

@racketblock[
(define notes (signal ""))
(define file
  (document notes #:read file->string
            #:write (lambda (s path) (write-file! path (lambda (out) (write-string s out))))
            #:recovery "Notes"))
(open-document-window file (text-area notes #:on-change (lambda (s) (signal-set! notes s))))
(set-menu-bar! (menu-bar (document-menu file)))
(offer-recovery! "Notes" (lambda (r) (document-recover! file r)))]

@defproc[(document [content signal?]
                   [#:read read (-> path? any/c)]
                   [#:write write (-> any/c path? any)]
                   [#:new new (-> any/c) (lambda () first-content)]
                   [#:show! show! (or/c #f (-> any/c any)) #f]
                   [#:same? same? (-> any/c any/c any/c) equal?]
                   [#:ready? ready? (-> any/c) (lambda () #t)]
                   [#:file-name file-name string? "Untitled"]
                   [#:filters filters (listof (list/c string? (listof string?))) '()]
                   [#:add-ending? add-ending? (or/c boolean? (-> string? any/c)) #t]
                   [#:window window (-> (or/c #f window?)) (lambda () #f)]
                   [#:recovery recovery (or/c #f string?) #f]
                   [#:autosave? autosave? boolean? #f]
                   [#:autosave-after after (>=/c 0) 5000]
                   [#:on-saved on-saved (-> path? any) void]
                   [#:recent? recent? any/c #t])
         document?]{
A document that is in no file yet. @racket[content] holds what the person edits, as an immutable value.
@racket[read] gives the content of a file, and @racket[write] puts content in one. Either raises when it cannot, and the person is
told. @racket[write] may run on a thread of its own, so it uses what it is given and reads no signals; @racket[write-file!]
writes a file whole or not at all.

@racket[show!] puts other content in place of what is there, as Open does. Without it @racket[content] is set, so it is
needed for a computed signal. It gets what @racket[read] or @racket[new] returned, which may be of another form than what
@racket[content] then holds. @racket[new] gives the content of a new document, at first the content there is now.

There is something to save while @racket[(same? saved now)] is false. @racket[ready?] is asked before the person saves: with
@racket[#f], which says that something typed is not right yet, nothing is saved. @racket[file-name] is what the dialog
for saving proposes, and @racket[filters] and @racket[add-ending?] are @racket[choose-file]'s. Questions are asked over @racket[window]'s window, which
@racket[open-document-window] sets.

With @racket[recovery], the name of the application, a copy of unsaved work is kept in its folder, @racket[after]
milliseconds after a change; see @racket[recoveries]. With @racket[autosave?] the document is saved by itself in its own
file then, once it has one, unless another program changed that file.

@racket[on-saved] gets the path each time the content was written to the document's file: by Save, by Save As, and when the document
saves itself. It is not called for a copy kept for @racket[recoveries]. With @racket[#f] for @racket[recent?], for a file
that the person did not choose and does not know of, it is not put among the @racket[recent-files].}
@defproc[(document? [v any/c]) boolean?]{}
@defproc[(open-document-window [document document?] [tree element?] [option any/c] ...) window?]{As
@racket[open-window], with the same options after their keywords. The window's title, its mark for unsaved changes and its file are the document's; closing it
asks about unsaved changes; coming to the front looks whether another program changed the file; and closing it ends the document.
A title, file or @racket[#:can-close?] that is given is used in place of the document's.}
@deftogether[(@defproc[(document-title [document document?]) signal?]{}
              @defproc[(document-path [document document?]) signal?]{}
              @defproc[(document-stamp [document document?]) signal?]{}
              @defproc[(document-unsaved [document document?]) signal?]{}
              @defproc[(document-kept [document document?]) signal?]{}
              @defproc[(document-not-kept [document document?]) signal?]{})]{Signals: the file's name, or ``Untitled''; its path, or
@racket[#f]; what tells the state its file had when it was opened or saved from another, a value that @racket[write] writes and
@racket[read] reads back, or @racket[#f] when there was no file; whether there is something to save; when a copy of unsaved work was last kept, in seconds as
@racket[current-seconds] counts them, or @racket[#f] when there is none; and why the last try to keep one
failed, a string, or @racket[#f]. A program shows that one, since a crash would lose the work. A program that keeps copies of its own with
@racketidfont{slot-write!} of @racketidfont{rally/platform/recovery} gives it the stamp, so that a document made from such a copy knows whether its file has changed since.}
@defproc[(document-menu [document document?] [#:title title string? "&File"]) bar-menu?]{The File menu of a @racket[menu-bar], with
@racket[document-entries] in it.}
@defproc[(document-entries [document document?]) (listof menu-entry?)]{New, Open, Open Recent, Save, Save As and Close, for a File menu that
has more: @racket[(bar-menu "&File" (document-entries file) menu-separator print)].}
@defproc[(document-action [document document?] [id (or/c 'new 'open 'save 'save-as 'close)]) action?]{One of them.}

A program with several documents in a window, or that does other things as well, calls what the actions do:

@deftogether[(@defproc[(document-new! [document document?]) void?]{}
              @defproc[(document-open! [document document?] [path path-string?]) boolean?]{})]{Shows a new document, or the
one in the file, without asking about what was there. @racket[document-open!] returns @racket[#f], and tells the person why, when the
file cannot be read; nothing has changed then.}
@deftogether[(@defproc[(document-save! [document document?] [next (-> any) void]) void?]{}
              @defproc[(document-save-as! [document document?] [next (-> any) void]) void?]{})]{Saves the document, first
asking for a file when it has none or another is wanted, and calls @racket[next] once it is saved. When another program has
changed the file, the person is asked first.}
@defproc[(document-save-copy! [document document?] [#:content content (-> any/c any/c) values]) void?]{Asks for a file and writes there what the document
holds now, or what @racket[content] makes of it, such as one without its history. The document stays with its own file, and what is unsaved in it stays so.
Its own file can't be chosen.}
@defproc[(document-leave! [document document?] [next (-> any)]) void?]{Calls @racket[next] once the person has saved the
changes or given them up, at once when there are none. It is not called when they cancel.}
@defproc[(leave-documents! [documents (listof document?)] [next (-> any)]) void?]{The same for several, one after another: for the
@racket[#:can-close?] of a window that shows them all.}
@defproc[(document-check! [document document?]) void?]{When another program has changed the file since it was read or
written, asks whether to read it again. For @racket[open-window]'s @racket[#:on-activate].}
@defproc[(document-moved! [document document?] [path path-string?]) void?]{Says that the document's file has another name now, or is in
another folder, after the program has moved it. The content and what is unsaved in it stay, the title follows, the file is among the recent files, and
the copy of unsaved work becomes one of that file without being gone for a moment. What the file at @racket[path] is now counts as what was opened, so
check before you move it whether another program has changed it. A document without a file is an error: it has none to follow.}
@defproc[(document-close! [document document?]) void?]{Ends the document: the copy of unsaved work is deleted and no other is
made. For when its tab or window has closed.}
@defproc[(write-file! [path path-string?] [proc (-> output-port? any)]) void?]{All that @racket[proc] writes to the port
becomes the file, or, when it raises, none of it. The content is on the disk before it takes the file's place, so a power cut
leaves the old file or the new one. A link stays a link, and a file that was there keeps its permissions.}

@subsection[#:style 'unnumbered]{Unsaved work after a crash}

@defproc[(offer-recovery! [application string?] [recover! (-> recovery? any)]) void?]{When there are copies of unsaved documents that
no running program holds, asks whether to recover them, to discard them, or neither for now. @racket[recover!] is called
with each. Call it when the program has started.}
@defproc[(document-recover! [document document?] [recovery recovery?]) boolean?]{Makes @racket[document] the one that
@racket[recovery] is a copy of, with its unsaved changes. @racket[#f] when that cannot be done.}
@defproc[(recoveries [application string?]) (listof recovery?)]{The copies there are, the newest first. They are in the folder
@filepath{Recovery} of the application's data. The program that made a copy holds it until it ends, however it ends.}
@deftogether[(@defproc[(recovery? [v any/c]) boolean?]{}
              @defproc[(recovery-path [recovery recovery?]) (or/c #f path?)]{}
              @defproc[(recovery-time [recovery recovery?]) exact-integer?]{}
              @defproc[(recovery-discard! [recovery recovery?]) void?]{})]{A copy: the file it is of, or @racket[#f]; when it was
made, in seconds; and deleting it.}

@include-section["document-set.scrbl"]
@include-section["work.scrbl"]
@include-section["app.scrbl"]
@include-section["scripts.scrbl"]

@section[#:tag "sign-in"]{Signing in at a service}
@defmodule[rally/sign-in]

Many services on the web give a program access only after the person has signed in on a page of theirs. This opens that page in the person's own browser, where they can see whose it is and have
their passwords, and brings the answer back. It is OAuth 2.0 for programs on a computer (RFC 8252) with a proof that the answer goes to the program that asked (PKCE, RFC 7636).

@racketblock[
(require rally/sign-in rally/platform/credentials net/url json)
(define (token-for answer)
  (parameterize ([current-https-protocol 'secure])   (code:comment "or the service's certificate is not checked")
    (define in (post-pure-port (string->url "https://id.example.org/token")
                               (string->bytes/utf-8 (sign-in-form answer))
                               '("Content-Type: application/x-www-form-urlencoded")))
    (hash-ref (read-json in) 'access_token)))
(define waiting
  (start-sign-in "https://id.example.org/authorize" #:client "the-id-of-your-program" #:scope "notes.read"
                 #:then (lambda (outcome)
                          (if (sign-in-answer? outcome)
                              (thread (lambda () (credential-set! "Notes" "token" (token-for outcome))))
                              (signal-set! message (or (sign-in-failure-message outcome) "You are not signed in."))))))]

The addresses, the id and what can be asked for are the service's; it gives the id when you register the program there, as a @italic{native} or @italic{desktop} program. Such a program has no secret,
since everybody who has the program could read it. Rally keeps nothing: the token belongs in the system's store (@racketidfont{rally/platform/credentials}), and never in a file or a log.

@defproc[(start-sign-in [page string?]
                        [#:client client string?]
                        [#:then then (-> (or/c sign-in-answer? sign-in-failure?) any)]
                        [#:scope scope (or/c #f string?) #f]
                        [#:more more (listof (cons/c symbol? string?)) '()]
                        [#:issuer issuer (or/c #f string?) #f]
                        [#:by by (or/c 'port string?) 'port]
                        [#:path path string? "/"]
                        [#:seconds seconds (>/c 0) 300])
         sign-in?]{Opens @racket[page] in the person's browser and returns at once. @racket[then] is called once, on the @tech{interface thread}, when the person has come back, gave up or took longer than
@racket[seconds]. @racket[page] starts with @tt{https:}, or is on this computer. @racket[more] is what else the service wants to be asked. An error is raised when no browser can be opened.

With @racket['port] the browser comes back to an address on this computer, @tt{http://127.0.0.1} with a free port and @racket[path], which is open only for this sign-in; the person is told there that the page can
be closed. With a link of the program's own, such as @racket["org.example.notes:/signed-in"], the desktop hands it to the program: @racket[run-application] needs its scheme, and the program's own
@racket[on-link] does not hear of it. Take the link where the service allows no port, and in a Flatpak without @tt{--share=network}. Register the one that you use with the service.

What comes back without the mark that this sign-in sent along is turned away, and the waiting goes on, since any page could send something there. Give @racket[issuer] when the service names itself in its answers
(RFC 9207): an answer from any other is then a failure.}
@defproc[(sign-in-cancel! [s sign-in?]) void?]{The person gave up. For a button beside the words that say to go on in the browser.}
@defproc[(sign-in-address [s sign-in?]) string?]{What the browser was sent to, for a person who wants to open it in another one.}
@defproc[(sign-in? [v any/c]) boolean?]{Whether @racket[v] came from @racket[start-sign-in].}
@defproc[(sign-in-form [answer sign-in-answer?]) string?]{What to send to the service's address for tokens, as a form.}
@deftogether[(@defproc[(sign-in-answer? [v any/c]) boolean?]
              @defproc[(sign-in-answer-code [answer sign-in-answer?]) string?]
              @defproc[(sign-in-answer-verifier [answer sign-in-answer?]) string?]
              @defproc[(sign-in-answer-redirect [answer sign-in-answer?]) string?])]{What the service gave, and the two things that prove whose it is: for a service that wants them in another way than @racket[sign-in-form].
The code can be used once and for a short time. Printing an answer does not show it.}
@deftogether[(@defproc[(sign-in-failure? [v any/c]) boolean?]
              @defproc[(sign-in-failure-why [failure sign-in-failure?]) (or/c 'cancelled 'late 'refused)]
              @defproc[(sign-in-failure-message [failure sign-in-failure?]) (or/c #f string?)])]{Why there is no answer. The message is what the service said, in one line and at most 300 letters, or @racket[#f].}

@section[#:tag "web-page"]{A web page in a window of its own}
@defmodule[rally/web-page]

For a help page, a service's own page or anything else that is made for a browser. The system's web view shows it: WebKit on macOS, Edge's WebView2 on Windows, WebKitGTK on Linux. The window belongs to a
small program of Rally's, so nothing of the page is in yours, and a program that shows no page loads nothing for it.

That small program is not installed with Rally. The package @tt{rally-web-page}, which is in Rally's repository, brings it:

@commandline{raco pkg install --auto "https://github.com/marctjones/rally.git?path=rally-web-page"}

A program that is a package itself names that address among the @racketidfont{deps} of its @filepath{info.rkt}, beside Rally's. Update both together. Without it this module still loads, a page opens in the
person's browser, and @racket[web-page-problem] says what to install. @secref["sign-in"] does not need it.

@racketblock[
(require rally/web-page)
(define help (open-web-page "https://docs.example.org/start" #:title "Help"
                            #:on-refused (lambda (address) (signal-set! message (string-append "Not opened: " address)))))
(text (signal-map (lambda (s) (if (eq? s 'browser) "The help is in your browser." "")) (web-page-state help)))]

@defproc[(open-web-page [address string?]
                        [#:title title string? @#,elem{the address's host}]
                        [#:width width (integer-in 100 10000) 900]
                        [#:height height (integer-in 100 10000) 700]
                        [#:sites sites (listof string?) '()]
                        [#:on-refused on-refused (-> string? any) void]
                        [#:browser? browser? boolean? #t])
         web-page?]{Opens the page, which starts with @tt{https:} or @tt{http:}, and returns at once.

The window may go to the site of @racket[address] and to @racket[sites], each written as @racket["https://other.example.org"]; a port that is not the usual one belongs to it. A link or a script that leads elsewhere,
a new window and a download are refused, and @racket[on-refused] gets the address on the @tech{interface thread}. If your program then opens the person's browser, ask first or do it for few addresses: a page can try as often as it likes.
The title stays yours whatever the page calls itself.

Where the system can't show a page, or can't hold it (below), the person's browser opens @racket[address]. With @racket[#:browser? #f] nothing opens, and the state is @racket['failed].}
@defproc[(open-web-text [text string?]
                        [#:title title string? ""]
                        [#:width width (integer-in 100 10000) 900]
                        [#:height height (integer-in 100 10000) 700]
                        [#:sites sites (listof string?) '()]
                        [#:on-refused on-refused (-> string? any) void])
         web-page?]{The same of a page that the program has, as HTML of at most a million characters. Links within it work, and those to @racket[sites]. Pictures and styles have to be in the text, or on the web. Scripts in it run, and may load from the web, so what a stranger wrote doesn't belong there as it is. It has no address, so where it
can't be shown no browser gets it: the state is @racket['failed], and the program shows its help in another way.}
@defproc[(web-page? [v any/c]) boolean?]{Whether @racket[v] came from one of these.}
@defproc[(web-page-state [p web-page?]) signal?]{A signal: @racket['opening]; @racket['open]; @racket['closed], by the person or by the program; @racket['browser], when the person's browser has the page instead; or @racket['failed].}
@defproc[(web-page-problem [p web-page?]) (or/c #f string?)]{Why the state is @racket['browser] or @racket['failed], in English, for a log.}
@defproc[(web-page-go! [p web-page?] [address string?]) void?]{Goes to another address, of a site that the window may go to.}
@deftogether[(@defproc[(web-page-front! [p web-page?]) void?]
              @defproc[(web-page-close! [p web-page?]) void?])]{Brings the window to the front, and closes it. It closes with the program too. All three do nothing once the page is closed or in the browser.}

@subsection{What a page can reach}

A page gets no way into your program, no file but one that the person picks for it, and neither their place, camera, microphone nor clipboard. On Linux and macOS it can't print. It can't fill the screen, and a site that wants the browser's own question for a name and a password gets no answer: use the site's own page for that, or the person's browser. It keeps nothing: the next window knows no cookies of the last, so a person signs in each time. For signing in at a
service use @secref["sign-in"], where people see their own browser.

@bold{What you can't prevent} is what a page loads. @racket[sites] says where the window goes, not which pictures, scripts, frames and data a page there fetches from other servers, those on the person's own computer and network included, and what it tells them. That is as in any browser. Nor can you prevent that a page is slow or takes much memory; closing the window ends it. So
show pages of people you trust, or a text of your own that names no other server. On Windows, a redirect to a site that is refused has been asked for by the time it is refused. Frames follow @racket[sites] too: name the site of a frame that has to show.

A page that breaks out of the web view through a fault in it is held by the web view's own sandbox. Rally never shows a page without that. If it broke out of that too, it could do what the person can do, but it would not be in your
program, which takes only an address or a word from the window's program.

@subsection{What the system needs}

@itemlist[
 @item{macOS needs nothing.}
 @item{Windows needs WebView2, which Windows 11 and most Windows 10 machines have.}
 @item{Linux needs WebKitGTK for GTK 3, the package @tt{libwebkit2gtk-4.1-0} on Debian and Ubuntu, and must let it hold a page. Ubuntu 24.04 and later do that only for programs with a rule for it. A @tt{.deb} that @exec{raco rally-bundle}
       makes brings the package and the rule. Run from its source there, a program finds its pages in the browser. A Flatpak needs @tt{--share=network} for pages of the web.}]

An open page takes about 280 MB of memory on Linux and up to 320 MB on Windows and macOS, all of it in the window's own processes.

@section[#:tag "settings"]{Settings}
@declare-exporting[rally]

@defproc[(setting [key symbol?] [default any/c] [#:contract contract flat-contract? any/c]) writable-signal?]{A signal that is
kept on disk once @racket[keep-settings!] has been called, for what a person chooses once and finds again:
@racketblock[
(define font-size (setting 'font-size 14 #:contract (integer-in 6 72)))
(keep-settings! "Notes")]
Its value is data that @racket[write] writes and @racket[read] reads back: numbers, strings, symbols, lists, hashes. One
key is one signal: asked for again, it is the same one.}
@defproc[(keep-settings! [application string?]) void?]{From now on every setting is kept in the file
@filepath{settings.rktd} of the application's configuration folder. Each takes the value that is there, unless it does not
meet the contract, and each change is written soon after, or when the program ends. Until this is called no file is read
or written, so a test can require a module that has settings.}

@section[#:tag "locale-formats"]{Numbers, dates and plurals}
@declare-exporting[rally]

Numbers and dates the way the person writes them, which their system knows. A @racket[number-field] does this by itself. Values
stay plain numbers and dates: only their text differs. These come from @racketidfont{rally/platform/locale}, which says more and
has the backends.

@defparam[current-format-locale tag (or/c #f locale-tag?)]{The locale the others here work in. With @racket[#f], as at first, it is
the person's own, with the changes they made to it.}
@defproc[(locale-tag? [v any/c]) boolean?]{Whether @racket[v] is a language tag, such as @racket["de"] or @racket["pt-BR"].}
@defproc[(format-number [n rational?] [#:decimals decimals (or/c #f (integer-in 0 100)) #f] [#:grouping? grouping? any/c #t])
         string?]{@racket[n] with the locale's separators and digits: with so many decimals, or with at most three and none that
are not needed.}
@defproc[(parse-number [text string?]) (or/c #f (and/c rational? exact?))]{The number that @racket[text] writes in the locale, or
@racket[#f]. A group separator may be left out, but not be in the wrong place, so @racket["2.5"] is no number in Germany.}
@defproc[(format-date [d date?] [style date-style? 'medium]) string?]{The day of @racket[d], without its time.}
@defproc[(format-time [d date?] [style date-style? 'short]) string?]{The hour, the minute and the second of @racket[d], as the person's locale writes a time, without the day.}
@defproc[(date-style? [v any/c]) boolean?]{One of @racket['short], @racket['medium], @racket['long] and @racket['full].}
@defproc[(first-day-of-week) (integer-in 0 6)]{The day a calendar's week begins on; 0 is Sunday, as in @racket[date-week-day].}
@defproc[(plural [n rational?] [one string?] [other string?] [#:zero zero (or/c #f string?) #f] [#:two two (or/c #f string?) #f]
                 [#:few few (or/c #f string?) #f] [#:many many (or/c #f string?) #f]) string?]{The form that goes with
@racket[n] by the rules of the person's language. One that the language asks for and that is not given is @racket[other]. It is
the word alone, without the number.}
