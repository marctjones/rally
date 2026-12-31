#lang scribble/manual
@(require (for-label racket/base racket/contract/base rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test))

@title[#:tag "document-sets"]{Several documents in one window}
@declare-exporting[rally/documents]

A program that shows each document in a tab of its own has a @deftech{document set}: it knows which documents are open, and gives
the File menu and what the window says and asks of them. Where the tabs are is the program's own.

@racketblock[
(define layout (signal (dock-layout (dock-tabs '()))))
(define front (signal #f))
(define files
  (document-set (lambda (id) (make-notes id))
                #:front front
                #:show! (lambda (id)
                          (unless (memv id (dock-panes (signal-peek layout)))
                            (signal-update! layout (lambda (l) (dock-insert l id (or (dock-first-group l 'center) '(center))))))
                          (signal-set! front id))
                #:remove! (lambda (id) (signal-update! layout (lambda (l) (dock-apply l (dock-close-edit id)))))))
(open-document-set-window files #:title "Notes"
  (dock #:layout layout
        #:pane (lambda (id) (notes-view id))
        #:tab (lambda (id) (dock-tab (document-set-tab-title files id)))
        #:on-focus-pane (lambda (id) (signal-set! front id))
        #:on-edit (lambda (edit)
                    (if (dock-close-edit? edit)
                        (document-set-close! files (dock-close-edit-pane edit))
                        (signal-update! layout (lambda (l) (dock-apply l edit)))))))
(set-menu-bar! (menu-bar (document-set-menu files)))
(offer-recovery! "Notes" (lambda (r) (document-set-recover! files r)))]

@defproc[(document-set [make (-> exact-positive-integer? document?)]
                       [#:front front signal?]
                       [#:show! show! (-> exact-positive-integer? any)]
                       [#:remove! remove! (-> exact-positive-integer? any)]
                       [#:filters filters (listof (list/c string? (listof string?))) '()])
         document-set?]{
A set with no documents. @racket[make] makes the @racket[document] for an id. An id is a positive integer that is not used
again in one run, so it can name a pane of a @racket[dock].

@racket[front] is a signal of the id that is in front, or @racket[#f]. @racket[show!] is called when a document has been opened,
and when one that is open is asked for: it puts the id in front, in a tab of its own when it has none. @racket[remove!] is called
when a document is over, to take its tab away. @racket[filters] is for the panel that Open shows, as for @racket[document].

The set begins and ends its documents, so a program does not call @racket[document-close!] for them. Their questions are over
the window that @racket[open-document-set-window] opened.}
@defproc[(document-set? [v any/c]) boolean?]{Whether @racket[v] is a document set.}

@deftogether[(@defproc[(document-set-ids [set document-set?]) signal?]{}
              @defproc[(document-set-front [set document-set?]) signal?]{})]{Signals: the ids of the open documents, in the order
they were opened, and the document in front, or @racket[#f].}
@defproc[(document-set-ref [set document-set?] [id exact-positive-integer?]) (or/c #f document?)]{The document with this id, or
@racket[#f] once it is closed.}
@defproc[(document-set-tab-title [set document-set?] [id exact-positive-integer?]) signal?]{A signal of the document's title, with a
mark after it while it has unsaved changes.}

@defproc[(document-set-menu [set document-set?] [#:title title string? "&File"]) bar-menu?]{The File menu of a @racket[menu-bar], with
@racket[document-set-entries] in it.}
@defproc[(document-set-entries [set document-set?]) (listof menu-entry?)]{New, Open, Open Recent, Save, Save As and Close Tab, for a File menu. The last
three are about the document in front, and cannot be used while there is none.}
@defproc[(document-set-action [set document-set?] [id (or/c 'new 'open 'save 'save-as 'close)]) action?]{One of them.}
@defproc[(open-document-set-window [set document-set?] [tree element?] [option any/c] ...) window?]{As @racket[open-window], with the
same options after their keywords. The window's title, its mark for unsaved changes and its file are those of the document in
front; a @racket[#:title] that is given shows while there is none. Closing the window asks about each document with unsaved
changes, with that one in front, and then ends them all, after a @racket[#:on-close] that is given. When the window comes to the
front, it looks whether another program has changed their files.}

What the actions do, for a program to call:

@deftogether[(@defproc[(document-set-new! [set document-set?]) exact-positive-integer?]{}
              @defproc[(document-set-open! [set document-set?] [path path-string?]) (or/c #f exact-positive-integer?)]{}
              @defproc[(document-set-recover! [set document-set?] [recovery recovery?]) (or/c #f exact-positive-integer?)]{})]{Opens a
new document, the one in a file, or one from a copy of unsaved work, and shows it. The result is its id, or @racket[#f] when it could
not be read, which the person has been told. A file that is open already is shown, and not opened again.}
@defproc[(document-set-close! [set document-set?] [id exact-positive-integer?] [next (-> any) void]
                              [#:ask? ask? any/c #t]) void?]{Closes the document once the
person has saved the changes or given them up, and then calls @racket[next]. With Cancel nothing happens. Without
@racket[ask?] it closes at once and what is unsaved is lost, for a program that has asked already, such as one that deleted the file.}
@defproc[(document-set-leave! [set document-set?] [next (-> any)]) void?]{Calls @racket[next] once the changes in every document are
saved or given up. The documents stay open.}
