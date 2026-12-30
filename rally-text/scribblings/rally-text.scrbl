#lang scribble/manual
@(require scribble/example "../../rally/scribblings/version.rkt"
          (for-label racket/base racket/contract/base
                     rally-text/main rally-text/edits rally-text/rich-text))

@(define ev (make-base-eval))
@(ev '(require rally-text/main rally-text/edits))

@title[#:version rally-version]{rally-text: a text model for editors}
@author{Marc Jones}

@racketmodname[rally-text/main] is a text model for editors, written in plain Racket. It has no
GUI and uses only the libraries of @racketmodname[racket/base]'s distribution. Everything in it is an
immutable value: an edit gives a new value and leaves the old one as it was, so a snapshot of the
text, of the selection or of a whole editor is just the value you already hold.

The package is built in layers. Each layer uses only the ones before it.
@itemlist[
 @item{Text storage: a balanced tree of chunks of UTF-8 (@secref["text"]).}
 @item{Change sets, which say what an edit does to a whole document, with markers, selections and an
       undo tree that are carried through them (@secref["changes"], @secref["markers"],
       @secref["history"]).}
 @item{Text properties, which belong to the text, and decorations, which belong to a view of it, both
       stored in an interval tree (@secref["properties"], @secref["styled-text"], @secref["rich-text"], @secref["decorations"],
       @secref["rangesets"]).}
 @item{Editor states and transactions, which tie the rest together and let extensions take part
       (@secref["states"]), and several selections edited as one step (@secref["multi"]).}]

Positions are offsets in characters (code points) from the start of the text, so @racket[0] is before
the first character. Lines are numbered from 1. A range @racket[from] to @racket[to] holds the
characters from @racket[from] up to, but not including, @racket[to].

The modules come with the @tt{rally} package. A program requires @racketmodname[rally-text/main],
@racketmodname[rally-text/rich-text] and @racketmodname[rally-text/edits].

@section{A short tour}
@defmodule[rally-text/main]

An application that uses Rally gets the names of this manual from @racketidfont{rally/editor}, with the text view, and a program with no
window from @racketidfont{rally/text}, which gives those of @secref["edits"] too. Only @racket[text->table], @racket[fit-styled-text] and
@racket[styled-text-table?], which are the view's own, are in neither.

An @tech{editor state} holds a text, a selection and whatever the extensions it was made with keep.
Nothing changes a state: you describe a change as a @tech{transaction} and dispatch it, which gives
the next state. The undo history is one such extension.

@examples[#:eval ev
(define s0 (make-editor-state "Hello world" #:extensions (list (history-extension))))
(editor-state-string s0)
(define tr (make-transaction s0 #:changes '((5 5 ",")) #:selection (selection-cursor 6)))
(define s1 (state-dispatch s0 tr))
(editor-state-string s1)
(define s2 (state-dispatch s1 (undo-transaction s1)))
(editor-state-string s2)
(editor-state-string s1)
(define s3 (state-dispatch s2 (redo-transaction s2)))
(editor-state-string s3)]

The rest of this manual goes layer by layer. The module @racketmodname[rally-text/edits] is
separate and is covered last (@secref["edits"]).

@section[#:tag "text"]{Text}
@declare-exporting[rally-text/main]

A @deftech{text} is a balanced tree of immutable chunks of UTF-8. Every node remembers its length in
characters, its number of line breaks and its length in bytes, so finding an offset or a line takes
time proportional to the logarithm of the size of the text. An edit builds a new tree that shares every
untouched node with the old one, so any thread may read a text while another makes an edit.

A line break is a newline character. A @racket["\r\n"] counts as one break, and the end of the line it
closes is before the @racket["\r"]. A lone @racket["\r"] is not a break.

@defproc[(rope? [v any/c]) boolean?]{Whether @racket[v] is a text.}
@defthing[empty-rope rope?]{The text with no characters.}
@defproc[(string->rope [s string?]) rope?]{A text holding @racket[s].}
@defproc[(bytes->rope [bs bytes?] [#:invalid invalid (or/c 'replace 'error) 'replace]) rope?]{
A text from the bytes of a file, built in one pass without making a string of the whole file. Bytes
that are not UTF-8 are replaced with U+FFFD when @racket[invalid] is @racket['replace]. With
@racket['error] they raise @racket[exn:fail], naming roughly where the bad bytes are.}

@defproc[(rope-length [t rope?]) exact-nonnegative-integer?]{The number of characters of @racket[t].}
@defproc[(rope-byte-length [t rope?]) exact-nonnegative-integer?]{The length of @racket[t] in UTF-8
bytes.}
@defproc[(rope-line-count [t rope?]) exact-positive-integer?]{The number of lines of @racket[t]. A text
with no line break has one line, and so does the empty text.}
@defproc[(rope->string [t rope?]) string?]{All of @racket[t] as a string.}
@defproc[(rope->bytes [t rope?]) bytes?]{All of @racket[t] as UTF-8 bytes.}
@defproc[(rope-ref-string [t rope?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])
         string?]{The characters of @racket[t] from @racket[from] to @racket[to]. Raises
@racket[exn:fail:contract] unless @racket[from] is at most @racket[to] and @racket[to] is at most
@racket[(rope-length t)].}
@defproc[(rope-char-ref [t rope?] [pos exact-nonnegative-integer?]) char?]{The character at
@racket[pos], which must be before the end of @racket[t].}
@defproc[(rope-chunks [t rope?]) (listof bytes?)]{The chunks of @racket[t] in order, as fresh byte
strings, for a writer or a renderer that wants them.}

@defproc[(rope-replace [t rope?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?]
                       [str string?]) rope?]{
A new text with the characters from @racket[from] to @racket[to] replaced by @racket[str]. The text
@racket[t] is unchanged. The chunks at the edges of the edit are re-chunked, so a run of edits does
not leave small chunks behind.}
@defproc[(rope-insert [t rope?] [pos exact-nonnegative-integer?] [str string?]) rope?]{
@racket[(rope-replace t pos pos str)].}
@defproc[(rope-delete [t rope?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])
         rope?]{@racket[(rope-replace t from to "")].}
@defproc[(rope-append [a rope?] [b rope?]) rope?]{The text @racket[a] followed by the text
@racket[b].}

@defproc[(rope-offset->line [t rope?] [off exact-nonnegative-integer?]) exact-positive-integer?]{
The line, counted from 1, that the offset @racket[off] is on.}
@defproc[(rope-line->offset [t rope?] [line exact-positive-integer?]) exact-nonnegative-integer?]{
The offset where @racket[line] starts. Raises @racket[exn:fail:contract] when there is no such line.}
@defproc[(rope-line-end [t rope?] [line exact-positive-integer?]) exact-nonnegative-integer?]{
The offset where @racket[line] ends: before its line break, or at the end of the text on the last
line.}
@defproc[(rope-line-string [t rope?] [line exact-positive-integer?]) string?]{The characters of
@racket[line], without its line break.}
@defproc[(rope-lines-in [t rope?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])
         (listof (vector/c exact-positive-integer? exact-nonnegative-integer? exact-nonnegative-integer?))]{
The lines that meet the range, in order, each as its number, where it starts and where it ends. It reads the range once,
so it costs less than asking about each line by itself.}
@defproc[(rope-shared-ends [a rope?] [b rope?]) (values exact-nonnegative-integer? exact-nonnegative-integer?)]{How many
characters at the start and at the end two texts hold in the same chunks, without reading them. Texts made from one
another by edits share all but the chunks that changed.}
@defproc[(rope-offset->byte [t rope?] [off exact-nonnegative-integer?]) exact-nonnegative-integer?]{
The index in the UTF-8 bytes of @racket[t] of the character at @racket[off].}

@defthing[rope-chunk-max (parameter/c (and/c exact-integer? (>=/c 16)))]{
The largest chunk, in bytes, 1024 by default. It applies to texts built or edited while it is in
force. A test can set it small to reach every split and merge of the tree with short strings.}
@defproc[(rope-chunk-min) exact-positive-integer?]{The smallest chunk a text of more than one chunk
holds, in bytes, which follows from @racket[(rope-chunk-max)].}

The next three look at the tree itself, for tests and benchmarks.
@defproc[(rope-depth [t rope?]) exact-nonnegative-integer?]{The height of the tree of @racket[t].}
@defproc[(rope-leaf-count [t rope?]) exact-nonnegative-integer?]{The number of chunks of
@racket[t].}
@defproc[(rope-invariant-errors [t rope?]) (listof string?)]{Every broken invariant of the tree, in
words, or the empty list when it is sound.}

@examples[#:eval ev
(define t (string->rope "one\ntwo\nthree"))
(code:line (rope-length t) (code:comment "13 characters"))
(rope-line-count t)
(rope-line-string t 2)
(rope-offset->line t 5)
(rope-line->offset t 3)
(rope-lines-in t 2 6)
(define t2 (rope-insert t 3 "!"))
(rope->string t2)
(code:line (rope->string t) (code:comment "the old text is unchanged"))
(rope-line-end (string->rope "a\r\nb") 1)
(define accented (string->rope "h\u00e9llo"))
(rope-byte-length accented)
(rope-offset->byte accented 3)
(rope->string (bytes->rope #"ab\377"))
(eval:error (bytes->rope #"ab\377" #:invalid 'error))
(rope-chunks (parameterize ([rope-chunk-max 16]) (string->rope (make-string 20 #\a))))
(rope-invariant-errors t)]

@subsection[#:tag "graphemes"]{Characters as a reader sees them}
@declare-exporting[rally-text/main]

One character to a reader can be several in a string: an accented letter written as a letter and a mark, or a
family emoji written as seven code points. Unicode calls the whole a grapheme cluster. A caret stops only between
two clusters, and Backspace takes a whole one. These functions find the boundaries in a string, such as one line of
a text. They read only as far back as they need, so they are quick in a long line.

@defproc[(grapheme-floor [s string?] [pos exact-nonnegative-integer?]) exact-nonnegative-integer?]{The start of the
cluster that @racket[pos] is in, or @racket[pos] itself when it is on a boundary. @racket[pos] is at most the length
of @racket[s].}
@defproc[(grapheme-next [s string?] [pos exact-nonnegative-integer?]) exact-nonnegative-integer?]{The end of the
cluster that @racket[pos] starts or is in. At the end of @racket[s] it is @racket[pos].}
@defproc[(grapheme-previous [s string?] [pos exact-nonnegative-integer?]) exact-nonnegative-integer?]{The last
boundary before @racket[pos], or @racket[0] at the start.}

@examples[#:eval ev
(define accented "e\u0301x")
(string-length accented)
(grapheme-next accented 0)
(grapheme-floor accented 1)
(grapheme-previous accented 2)]

@section[#:tag "changes"]{Change sets}
@declare-exporting[rally-text/main]

A @deftech{change set} says, for a whole document, which ranges are kept and which are replaced with
what text. It can be applied to a text, inverted against the text it was applied to, composed with the
next change set, and used to map a position through the edit.

A change set is stored as a list of sections over the old document: a kept run, which is a positive
length, or a @racket[rep], which deletes some characters and inserts a string. The form is canonical.
There is no empty section, and two kept runs or two replacements side by side merge, so two change sets
that keep the same characters and insert the same text are @racket[equal?].

Mapping a position through a change set takes a side. A position before a replacement stays, and one
after it moves by the difference in length. A position at either edge of a replacement or inside it
goes to the start of the new text with the side @racket['before], and to its end with @racket['after]:
it is a deletion followed by an insertion at the same place. A pure insertion keeps a
@racket['before] position before it and moves an @racket['after] one past it.

Composing is exact for the text, so for undo. For positions it is exact only outside the replaced
ranges, because touching replacements merge. Anything that lives through edits, such as markers,
selections, properties and decorations, is mapped through each change in turn.

@defproc[(changes? [v any/c]) boolean?]{Whether @racket[v] is a change set.}
@defproc[(changes [len exact-nonnegative-integer?]
                  [specs (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))])
         changes?]{
A change set for a document of @racket[len] characters. Each spec is @racket[(list from to string)], in
the coordinates of the old document, and replaces the characters from @racket[from] to @racket[to]
with @racket[string]. The specs may be in any order but must not overlap, and must lie inside the
document. Two may touch. Several insertions at one place keep their order, and come before a
replacement that starts there. Raises @racket[exn:fail:contract] for specs that overlap or lie outside the
document.}
@defproc[(changes-single [len exact-nonnegative-integer?] [from exact-nonnegative-integer?]
                         [to exact-nonnegative-integer?] [ins string?]) changes?]{
A change set with one replacement: @racket[(changes len (list (list from to ins)))].}
@defproc[(changes-empty [len exact-nonnegative-integer?]) changes?]{The change set that keeps all of a
document of @racket[len] characters.}
@defproc[(changes-length [c changes?]) exact-nonnegative-integer?]{The length of the document
@racket[c] is for.}
@defproc[(changes-new-length [c changes?]) exact-nonnegative-integer?]{The length of the document
@racket[c] gives.}
@defproc[(changes-empty? [c changes?]) boolean?]{Whether @racket[c] changes nothing.}
@defproc[(changes-apply [c changes?] [t rope?]) rope?]{The text @racket[c] gives from @racket[t].
@racket[(rope-length t)] must be @racket[(changes-length c)].}
@defproc[(changes-between [old rope?] [new rope?]) changes?]{One replacement that turns @racket[old] into
@racket[new], for when only the two texts are known. It compares only the chunks the texts do not share, so after a
small edit of a large text it costs little. Edits in several places are covered by one replacement.}
@defproc[(changes-invert [c changes?] [t rope?]) changes?]{The change set that undoes @racket[c], given
the text @racket[t] that @racket[c] was applied to.}
@defproc[(changes-compose [a changes?] [b changes?]) changes?]{The change set that does @racket[a] and
then @racket[b]. @racket[(changes-new-length a)] must be @racket[(changes-length b)].}
@defproc[(changes-compose* [len exact-nonnegative-integer?] [cs (listof changes?)]) changes?]{
The composition of @racket[cs] in order, starting from a document of @racket[len] characters. With no
change sets it is @racket[(changes-empty len)].}
@defproc[(changes-rebase [a changes?] [b changes?]) (values changes? changes?)]{
Two changes made to one document apart from each other, as when a program edits a text a person is editing: @racket[a]
as a change of the document @racket[b] gives, and @racket[b] as a change of the document @racket[a] gives. Doing
@racket[b] and then the first is doing @racket[a] and then the second. What both delete is deleted once, and
what either inserts is kept, also inside what the other deletes. Of two insertions at one place @racket[a]'s comes first.}
@defproc[(changes-map-pos [c changes?] [pos exact-nonnegative-integer?]
                          [#:side side (or/c 'before 'after) 'before]) exact-nonnegative-integer?]{
Where the position @racket[pos] of the old document is in the new one. @racket[pos] must be at most
@racket[(changes-length c)].}
@defproc[(changes-touches? [c changes?] [pos exact-nonnegative-integer?]) boolean?]{Whether
@defproc[(changes-depend? [c changes?] [back changes?]) boolean?]{Whether @racket[c] deletes some of what @racket[back]
deletes, inserts inside it, or deletes the text on both sides of a place where @racket[back] only inserts. Both are for one text.
With a @racket[back] that takes an earlier change back, that is whether @racket[c] @tech{builds on} that change.}
@racket[pos] is inside, or at an edge of, a range @racket[c] replaces.}
@defproc[(changes-replacements [c changes?])
         (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))]{
The replacements of @racket[c] as @racket[(list from to string)], in the coordinates of the old
document.}
@defproc[(changes-sections [c changes?]) (listof (or/c exact-positive-integer? rep?))]{The sections of
@racket[c] in order.}
@defstruct*[rep ([del exact-nonnegative-integer?] [ins string?] [ilen exact-nonnegative-integer?])
            #:transparent]{
A replacement section: it deletes @racket[del] characters of the old document and inserts the string
@racket[ins], whose length is @racket[ilen].}

@examples[#:eval ev
(define doc (string->rope "Hello world"))
(define c (changes 11 '((0 5 "Howdy") (6 11 "there"))))
(list (changes-length c) (changes-new-length c))
(rope->string (changes-apply c doc))
(changes-replacements c)
(changes-sections c)
(define undo (changes-invert c doc))
(rope->string (changes-apply undo (changes-apply c doc)))
(define ins (changes-single 5 2 2 "XY"))
(code:line (changes-map-pos ins 2) (code:comment "stays before the insertion"))
(code:line (changes-map-pos ins 2 #:side 'after) (code:comment "moves past it"))
(define a (changes-single 3 1 1 "ab"))
(define b (changes-single 5 0 0 ">"))
(rope->string (changes-apply (changes-compose a b) (string->rope "xyz")))
(equal? (changes-compose* 3 (list a b)) (changes-compose a b))
(define mine (changes-single 3 1 2 "MINE"))
(define theirs (changes-single 3 3 3 " theirs"))
(define-values (mine* theirs*) (changes-rebase mine theirs))
(rope->string (changes-apply mine* (changes-apply theirs (string->rope "xyz"))))
(rope->string (changes-apply theirs* (changes-apply mine (string->rope "xyz"))))
(list (changes-touches? c 5) (changes-touches? c 12) (changes-empty? (changes-empty 4)))]

@section[#:tag "markers"]{Markers and selections}
@declare-exporting[rally-text/main]

A @deftech{marker} is a position that moves with the text. It has a side. A marker with the side
@racket['before] stays before text inserted exactly at it, and one with @racket['after] moves past it.
A deletion around a marker moves it to where the deletion was. A @deftech{marker set} is an immutable
table from any key to a marker, and mapping it costs one step per marker per change.

A @deftech{selection} is one or more ranges and which of them is the main one. A range has an anchor and
a head, and is a caret when they are equal. Ranges are kept sorted and merged: two that overlap merge,
and so do a caret and a range it touches.

Mapping a selection through a change set works as it does in CodeMirror. A caret moves past text
inserted at it, because that is where the typing goes. A range does not grow when text is inserted at
either edge. A range whose text is all deleted becomes a caret.

@defstruct*[marker ([pos exact-nonnegative-integer?] [side (or/c 'before 'after)]) #:transparent]{
A position and its side.}
@defproc[(marker-map [m marker?] [c changes?]) marker?]{The marker @racket[m] after the edit
@racket[c].}

@defproc[(marker-set? [v any/c]) boolean?]{Whether @racket[v] is a marker set.}
@defthing[empty-marker-set marker-set?]{A marker set with no markers.}
@defproc[(marker-set-add [ms marker-set?] [key any/c] [pos exact-nonnegative-integer?]
                         [#:side side (or/c 'before 'after) 'before]) marker-set?]{
@racket[ms] with the marker for @racket[key] set to @racket[pos] and @racket[side], replacing any it
had.}
@defproc[(marker-set-remove [ms marker-set?] [key any/c]) marker-set?]{@racket[ms] without
@racket[key].}
@defproc[(marker-set-ref [ms marker-set?] [key any/c]) (or/c marker? #f)]{The marker for
@racket[key], or @racket[#f].}
@defproc[(marker-set-position [ms marker-set?] [key any/c]) (or/c exact-nonnegative-integer? #f)]{The
position of the marker for @racket[key], or @racket[#f].}
@defproc[(marker-set-count [ms marker-set?]) exact-nonnegative-integer?]{The number of markers.}
@defproc[(marker-set->list [ms marker-set?]) (listof (cons/c any/c marker?))]{The keys and markers, in
no particular order.}
@defproc[(marker-set-map [ms marker-set?] [c changes?]) marker-set?]{Every marker of @racket[ms]
mapped through @racket[c]. A change set that changes nothing gives @racket[ms] itself.}

@defstruct*[sel-range ([anchor exact-nonnegative-integer?] [head exact-nonnegative-integer?])
            #:transparent]{
One range of a selection. The head is the end that moves when the range is extended, so
@racket[head] may be before @racket[anchor].}
@defproc[(sel-range-from [r sel-range?]) exact-nonnegative-integer?]{The lesser of the anchor and the
head.}
@defproc[(sel-range-to [r sel-range?]) exact-nonnegative-integer?]{The greater of the anchor and the
head.}
@defproc[(sel-range-empty? [r sel-range?]) boolean?]{Whether @racket[r] is a caret.}
@defproc[(caret [pos exact-nonnegative-integer?]) sel-range?]{The empty range at @racket[pos].}

@defproc[(selection? [v any/c]) boolean?]{Whether @racket[v] is a selection.}
@defproc[(make-selection [ranges (non-empty-listof sel-range?)] [main exact-nonnegative-integer? 0])
         selection?]{
A selection of @racket[ranges], sorted and merged. The main range is the one that the range at index
@racket[main] of @racket[ranges] ends up in. A range that merges with another takes the direction of
the later one. An empty list, or an index that is not one of @racket[ranges], raises an exception.}
@defproc[(selection-ranges [s selection?]) (non-empty-listof sel-range?)]{The ranges of @racket[s],
sorted by their start.}
@defproc[(selection-main-index [s selection?]) exact-nonnegative-integer?]{The index in
@racket[(selection-ranges s)] of the main range.}
@defproc[(selection-main [s selection?]) sel-range?]{The main range.}
@defproc[(selection-cursor [pos exact-nonnegative-integer?]) selection?]{A selection of one caret at
@racket[pos].}
@defproc[(selection-single [anchor exact-nonnegative-integer?]
                           [head exact-nonnegative-integer? anchor]) selection?]{
A selection of one range.}
@defproc[(selection-add [s selection?] [r sel-range?]) selection?]{@racket[s] with another range, which
becomes the main one.}
@defproc[(selection-map [s selection?] [c changes?]) selection?]{@racket[s] after the edit @racket[c],
as described above, merged again. What is inserted at an end
of a range stays outside it. Where the edit replaces text that starts or ends with the range, that end goes to the same end of the new
text, so a selection that is replaced is still selected.}
@defproc[(selection-length-ok? [s selection?] [len exact-nonnegative-integer?]) boolean?]{Whether every
range of @racket[s] is inside a document of @racket[len] characters.}

@examples[#:eval ev
(define ms (marker-set-add (marker-set-add empty-marker-set 'a 3) 'b 3 #:side 'after))
(define typed (changes-single 6 3 3 "XX"))
(define ms2 (marker-set-map ms typed))
(list (marker-set-position ms2 'a) (marker-set-position ms2 'b))
(marker-set-map ms (changes-single 6 2 5 ""))
(define s (make-selection (list (sel-range 4 6) (sel-range 0 2)) 1))
(selection-ranges s)
(selection-main-index s)
(selection-ranges (make-selection (list (sel-range 0 3) (sel-range 2 5))))
(selection-ranges (selection-map (selection-cursor 3) typed))
(selection-ranges (selection-map (selection-single 1 3) (changes-single 6 3 3 "XX")))
(selection-ranges (selection-map (selection-single 1 3) (changes-single 6 0 6 "")))
(selection-length-ok? s 6)]

@section[#:tag "states"]{Transactions and states}
@declare-exporting[rally-text/main]

An @deftech{editor state} is an immutable value: a text, its properties, a selection, and the values
of the fields that extensions keep. A @deftech{transaction} is a description of one change: a change
set, an optional new selection, effects and annotations. Applying a transaction to the state it was
made for gives the next state.

Extensions take part in four typed ways, and a state is made with the list of them it is to have. The
list may be nested, and is flattened.
@itemlist[
 @item{A @deftech{state field} holds a value in the state. It has an initial value and a pure update
       that gets the old value, the transaction and the new state.}
 @item{A @deftech{decoration provider} gives a decoration set for a state, usually by reading a
       field.}
 @item{A @deftech{transaction filter} may change a transaction before it is applied, or refuse it by
       answering @racket[#f].}
 @item{A @deftech{transaction listener} is called after a transaction has been applied. It is the
       only place for side effects.}]
Fields update in the order they were given, each seeing the new state with the fields before it
already updated. A state carries its configuration, so a state is complete on its own and two
documents can have different extensions. @racket[state-reconfigure] gives a state another set.

An @deftech{effect} is a typed message that travels with a transaction, such as a request to fold a
range. An @deftech{annotation} is a typed note about the transaction as a whole, such as what the
person did. Annotation types and effect types are compared with @racket[eq?].

@subsection{States}

@defproc[(editor-state? [v any/c]) boolean?]{Whether @racket[v] is an editor state.}
@defproc[(make-editor-state [doc (or/c rope? string? bytes?) ""]
                            [#:selection selection (or/c selection? #f) #f]
                            [#:properties properties property-set? empty-property-set]
                            [#:extensions extensions list? '()]) editor-state?]{
A state holding @racket[doc]. Bytes are read as UTF-8 as @racket[bytes->rope] does. With no
@racket[selection] there is a caret at the start. A selection that is not inside the document, or an
item of @racket[extensions] that is not a state field, decoration provider, transaction filter or
transaction listener, raises @racket[exn:fail:contract]. A field whose initial value is a procedure
gets that procedure applied to the new state.}
@deftogether[(@defproc[(editor-state-text [s editor-state?]) rope?]
              @defproc[(editor-state-selection [s editor-state?]) selection?]
              @defproc[(editor-state-properties [s editor-state?]) property-set?]
              @defproc[(editor-state-length [s editor-state?]) exact-nonnegative-integer?]
              @defproc[(editor-state-string [s editor-state?]) string?])]{
The parts of a state: its text, its selection and its text properties, and the length and string of
its text.}
@defproc[(editor-state-extensions [s editor-state?]) list?]{The extensions that @racket[s] has, as @racket[state-reconfigure] takes
them.}
@defproc[(state-reconfigure [s editor-state?] [extensions list?]) editor-state?]{
@racket[s] with another set of extensions. A field that stays keeps its value, a new one starts from
its initial value, and a removed one is gone. This is how unloading an extension removes it.}

@subsection{Extensions}

@defproc[(state-field [name any/c] [#:init init any/c] [#:update update (-> any/c transaction? editor-state? any/c)])
         state-field?]{
A state field. Its value starts as @racket[init], or, when @racket[init] is a procedure, as the result
of applying it to the new state. After each transaction it is @racket[(update old-value transaction
new-state)]. A field is looked up by the value itself, so keep it in a variable.}
@defproc[(state-field? [v any/c]) boolean?]{Whether @racket[v] is a state field.}
@defproc[(state-field-name [f state-field?]) any/c]{The name @racket[f] was made with.}
@defproc[(state-field-ref [s editor-state?] [f state-field?]) any/c]{The value of the field @racket[f] in
@racket[s]. Raises @racket[exn:fail:contract] when @racket[s] has no such field.}

@defproc[(decoration-provider [name any/c] [proc (-> editor-state? decoration-set?)])
         decoration-provider?]{A decoration provider.}
@defproc[(decoration-provider? [v any/c]) boolean?]{Whether @racket[v] is a decoration provider.}
@defproc[(state-decorations [s editor-state?]) (listof (cons/c any/c decoration-set?))]{The decoration
set of each provider of @racket[s] with the name of the provider, in the order the providers were
given.}
@defproc[(state-decorations-in [s editor-state?] [from exact-nonnegative-integer?]
                               [to exact-nonnegative-integer?]) (listof decoration?)]{The decorations of
every provider that meet @racket[from] to @racket[to], as @racket[decorations-in] finds them.}

@defproc[(transaction-filter [name any/c]
                             [proc (-> editor-state? transaction? (or/c transaction? #f))])
         transaction-filter?]{
A transaction filter. @racket[proc] is given the state and the transaction and answers the same
transaction, another one for the same state, or @racket[#f] to refuse it. Any other answer raises an
exception.}
@defproc[(transaction-filter? [v any/c]) boolean?]{Whether @racket[v] is a transaction filter.}
@defproc[(transaction-listener [name any/c] [proc (-> editor-state? editor-state? transaction? any)])
         transaction-listener?]{
A transaction listener. @racket[proc] is given the old state, the new state and the transaction that
was applied. A listener that raises does not undo the change: the error is logged and the other
listeners still run.}
@defproc[(transaction-listener? [v any/c]) boolean?]{Whether @racket[v] is a transaction listener.}

@subsection{Effects and annotations}

@defproc[(effect-type [name any/c]
                      [#:map map (or/c #f (-> any/c changes? any/c)) #f]) effect-type?]{
A type of effect. @racket[map], when given, says how to carry an effect's value through a change set:
it gets the value and the change set and answers the new value, or @racket[#f] to drop the effect. It
is for a filter that moves an effect into a transaction for another document.}
@defproc[(effect-type? [v any/c]) boolean?]{Whether @racket[v] is an effect type.}
@defproc[(effect [type effect-type?] [value any/c]) effect?]{An effect of @racket[type] carrying
@racket[value].}
@defproc[(effect? [v any/c]) boolean?]{Whether @racket[v] is an effect.}
@defproc[(effect-value [e effect?]) any/c]{The value @racket[e] carries.}
@defproc[(effect-of? [e effect?] [type effect-type?]) boolean?]{Whether @racket[e] is of @racket[type].}
@defproc[(effect-map [e effect?] [c changes?]) (or/c effect? #f)]{@racket[e] with its value mapped through
@racket[c] by the map of its type, or @racket[#f] if that map drops it. With no map, @racket[e]
itself.}
@defthing[set-property-effect effect-type?]{Sets a text property when the transaction is applied. The
value is @racket[(list from to key value)] in the coordinates of the new document.}
@defthing[remove-property-effect effect-type?]{Removes a text property. The value is
@racket[(list from to key)] in the coordinates of the new document.}

@defproc[(annotation-type [name any/c]) annotation-type?]{A new type of annotation. Each call makes a
type of its own, and types are compared with @racket[eq?].}
@defproc[(annotation-type? [v any/c]) boolean?]{Whether @racket[v] is an annotation type.}
@defthing[user-event-annotation annotation-type?]{What the person did: @racket['typing],
@racket['delete], @racket['paste], @racket['undo], @racket['redo], or the name of a command.}
@defthing[add-to-history-annotation annotation-type?]{Whether the undo history is to record the
transaction. With the value @racket[#f] it is no step, for a change the person did not make: a program's, or
someone else's. Undo then takes back the person's own steps and leaves the change in the text. A change that is to have
an undo of its own takes a @racket[source-annotation] instead. To load another
document, make a new editor state, which starts with nothing to undo.}
@defthing[source-annotation annotation-type?]{Who or what makes the change: any value, @racket['person] when there is
none. It decides which @tech{undo queue}s can take it back; what no queue of the history wants is no step.}
@defthing[author-annotation annotation-type?]{Any value that says more of who made the change than its source, such as an assistant that typed for the person. It is told by @racket[history-node-author], and no queue chooses by it, so the person's Undo takes the change back.
Two authors' typing is never one step.}
@defthing[label-annotation annotation-type?]{What to call the step, for a menu or a list to show.}
@defthing[group-annotation annotation-type?]{A value that ties steps of one source together: those with
@racket[equal?] groups are undone as one, also when others edited between them.}
@defthing[relies-on-annotation annotation-type?]{A list of nodes of the history whose steps the change was made from,
as @racket[history-record] takes them.}
@defthing[time-annotation annotation-type?]{A time in milliseconds. The history extension uses it to
join typing into one undo step. Without it no step joins the one before.}

@subsection{Transactions}

@defproc[(make-transaction [s editor-state?]
                           [#:changes changes (or/c changes? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))) '()]
                           [#:selection selection (or/c selection? #f) #f]
                           [#:effects effects (listof effect?) '()]
                           [#:annotations annotations (listof (cons/c annotation-type? any/c)) '()])
         transaction?]{
A transaction for the state @racket[s]. @racket[changes] is a change set for the document of
@racket[s], or a list of @racket[(list from to string)] ranges in it, which @racket[changes] turns
into one. @racket[selection] is the selection after, or @racket[#f] to map the old one through the
change. It must be inside the new document. Of two @racket[annotations] of one type the later wins. Raises @racket[exn:fail:contract] when the change set is
for a document of another length.}
@defproc[(transaction? [v any/c]) boolean?]{Whether @racket[v] is a transaction.}
@deftogether[(@defproc[(transaction-start [tr transaction?]) editor-state?]
              @defproc[(transaction-changes [tr transaction?]) changes?]
              @defproc[(transaction-selection [tr transaction?]) (or/c selection? #f)]
              @defproc[(transaction-effects [tr transaction?]) (listof effect?)])]{
The state the transaction was made for, its change set, the selection it sets (or @racket[#f]), and its
effects.}
@defproc[(transaction-annotation [tr transaction?] [type annotation-type?] [default any/c #f]) any/c]{
The value of the annotation of @racket[type], or @racket[default] when there is none.}
@defproc[(transaction-doc-changed? [tr transaction?]) boolean?]{Whether the change set changes the text.}
@defproc[(transaction-new-selection [tr transaction?]) selection?]{The selection after the transaction:
the one it sets, or else the old selection mapped through its change set.}
@defproc[(transaction-with-selection [tr transaction?] [sel selection?]) transaction?]{@racket[tr] with
another selection after it and all else kept, for a filter that moves the caret.}

@defproc[(apply-transaction [s editor-state?] [tr transaction?]) editor-state?]{
The state that @racket[tr] gives from @racket[s]. No filter or listener runs. The text, the properties,
the selection and then each field are updated. Raises @racket[exn:fail:contract] when the change set
is for a document of another length.}
@defproc[(state-filter [s editor-state?] [tr transaction?]) (or/c transaction? #f)]{Runs the filters of
@racket[s] in order and answers the transaction they leave, or @racket[#f] if one refused it.}
@defproc[(state-dispatch [s editor-state?] [tr transaction?]) (or/c editor-state? #f)]{
Runs the filters, applies the transaction they leave and then calls the listeners. The new state, or
@racket[#f] when a filter refused the transaction.}
@defproc[(state-dispatch/filtered [s editor-state?] [tr transaction?])
         (values (or/c editor-state? #f) (or/c transaction? #f))]{
As @racket[state-dispatch], and also the transaction that was applied, as the filters left it. A
filter may have rewritten it, and views and watchers are to be told this one, not the one asked for.
Both values are @racket[#f] when a filter refused the transaction.}

@examples[#:eval ev
(define edit-count
  (state-field 'edit-count #:init 0
               #:update (lambda (old tr new-state) (if (transaction-doc-changed? tr) (add1 old) old))))
(define read-only
  (transaction-filter 'read-only (lambda (s tr) (and (not (transaction-doc-changed? tr)) tr))))
(define announce
  (transaction-listener 'announce (lambda (old new tr) (printf "changed to ~s\n" (editor-state-string new)))))
(define s (make-editor-state "abc" #:extensions (list edit-count announce)))
(define s* (state-dispatch s (make-transaction s #:changes '((3 3 "d")))))
(state-field-ref s* edit-count)
(define locked (state-reconfigure s* (list read-only)))
(code:line (state-dispatch locked (make-transaction locked #:changes '((0 0 "x")))) (code:comment "refused"))
(editor-state-string (state-dispatch locked (make-transaction locked)))
(define fold (effect-type 'fold #:map (lambda (v c) (cons (changes-map-pos c (car v) #:side 'after)
                                                          (changes-map-pos c (cdr v) #:side 'before)))))
(effect-value (effect-map (effect fold (cons 2 4)) (changes-single 6 0 0 "ab")))
(define tr (make-transaction s #:changes '((0 0 "x"))
                             #:annotations (list (cons user-event-annotation 'typing))))
(transaction-annotation tr user-event-annotation)
(selection-ranges (transaction-new-selection (make-transaction s* #:changes '((0 0 "x")))))
(define plain (make-editor-state "abc"))
(define marked
  (state-dispatch plain (make-transaction plain #:effects (list (effect set-property-effect (list 0 2 'bold #t))))))
(property-set->list (editor-state-properties marked))]

@section[#:tag "history"]{History}
@declare-exporting[rally-text/main]

Undo is kept as one record of changes with any number of queues over it. Each recorded change, a @deftech{step},
carries its @deftech{source}: who or what made it, any value, compared with @racket[equal?]. An
@deftech{undo queue} is a name and a test on the source. It holds nothing, so a program may have as many as it
likes: one for the person, one for an assistant, one for both.

Undo of a queue takes back its latest step and leaves the steps of other sources as they are, also those made
after it. Undoing the last step of all goes back up. Any other undo is recorded as a step of its own, which says
which steps it undid, and Redo undoes that. A new edit takes Redo away only from the queues that want it. A step
that has nothing left to undo, because another deleted what it typed, is passed over, and is undone with the
next. When every step is undone, in whatever order and through whatever queues, the value is what it was at the
start.

A change that none of the queues wants is no step. It is in the @deftech{background}: it becomes part of every
step's value, and undo and redo leave it there.

The record is a tree. A @deftech{history} is an immutable value: a table of nodes by number, and the current node.
Node 0 is the start. Every other node holds a step: its change, the reverse, the selections before and after, a
time, a source, a label and a group. An edit made after an undo starts a new branch instead of discarding the
undone one. Each node remembers the child it was last left by, so redo after an undo goes back down the same
branch, and a caller may name another child to take a different branch.

Undo brings back the selection a step began with only when the step's transaction set a selection. A program's edit
that sets none leaves the person's caret with its characters, when it is made and when it is undone.

@examples[#:eval ev
(code:comment "two sources and two queues")
(define assistant (undo-queue 'assistant (lambda (source) (eq? source 'assistant))))
(define (edit-as source s from to str)
  (state-dispatch s (make-transaction s #:changes (list (list from to str))
                                      #:annotations (list (cons source-annotation source)))))
(define two (make-editor-state "" #:extensions (list (history-extension #:queues (list person-queue assistant)))))
(define s1 (edit-as 'person two 0 0 "Fees are due in 30 days."))
(define s2 (edit-as 'assistant s1 24 24 " Late fees are 1% a month."))
(define s3 (edit-as 'person s2 0 4 "All fees"))
(editor-state-string s3)
(code:comment "the assistant's step is undone, and the person's later one stays")
(define s4 (state-dispatch s3 (undo-transaction s3 #:queue assistant)))
(editor-state-string s4)
(code:comment "the person's queue is the first, so it is the one meant when none is named")
(define s5 (state-dispatch s4 (undo-transaction s4)))
(editor-state-string s5)
(editor-state-string (state-dispatch s5 (redo-transaction s5 #:queue assistant)))]

@subsection{Queues}

@defproc[(undo-queue [name symbol?] [wants? (-> any/c any/c)]) undo-queue?]{A queue of the steps whose source
@racket[wants?] accepts. It should give the same answer for equal sources.}
@defproc[(undo-queue? [v any/c]) boolean?]{Whether @racket[v] is an undo queue.}
@defproc[(undo-queue-name [q undo-queue?]) symbol?]{Its name. The queues of one history have different names.}
@defthing[person-queue undo-queue?]{The queue of the source @racket['person], which is what a step has when no other
is given, and what Rally's text view and text fields sign.}

@subsection{The record}

@defproc[(history? [v any/c]) boolean?]{Whether @racket[v] is a history.}
@defproc[(make-history [#:queues queues (non-empty-listof undo-queue?) (list person-queue)]
                       [#:limit limit (or/c exact-positive-integer? #f) 10000]) history?]{
A history with only the root. The first of the @racket[queues] is the one undo and redo act on when none is named. Over
@racket[limit] nodes, the oldest step becomes part of the start; with @racket[#f] there is no limit.}
@defthing[empty-history history?]{What @racket[make-history] gives with its defaults.}
@defproc[(history-queues [h history?]) (non-empty-listof undo-queue?)]{The queues @racket[h] keeps.}
@defproc[(history-limit [h history?]) (or/c exact-positive-integer? #f)]{The most steps @racket[h] keeps.}
@defproc[(history-record [h history?] [c change?] [v any/c]
                         [#:source source any/c 'person]
                         [#:author author any/c #f]
                         [#:label label any/c #f]
                         [#:group group any/c #f]
                         [#:selection-before selection-before any/c #f]
                         [#:selection-after selection-after any/c #f]
                         [#:time time real? 0]
                         [#:group? group? any/c #f]
                         [#:relies-on relies-on (listof exact-nonnegative-integer?) '()]) history?]{
@racket[h] with the @tech{change} @racket[c] made to @racket[v], the current value, as a new current node. When none of the
queues wants @racket[source], this is @racket[history-map]. A change that does nothing to @racket[v] is not recorded.

@racket[author] says more of who did it, for @racket[history-node-author] to tell. Two authors' steps are never one node.

Steps with one source and @racket[equal?] groups are undone together. While nothing comes between them they are one
node. With a true @racket[group?], @racket[c] joins the current step of its source whatever its group.

@racket[relies-on] names the nodes of earlier steps the change was made from, where the change itself does not show it, such
as a sentence written from a figure elsewhere. The step then builds on them, as @racket[history-undo-plan] has it.}
@defproc[(history-map [h history?] [c change?] [v any/c]) history?]{
@racket[h] after @racket[v], the current value, was changed by @racket[c], in the @tech{background}. Each step is adjusted
when undo or redo comes to it, so this costs little however many steps there are.}
@defproc[(history-undo [h history?] [v any/c] [#:queue queue (or/c undo-queue? #f) #f])
         (values (or/c history? #f) (or/c change? #f) any/c)]{
The history with the latest step of @racket[queue] undone, the change to apply to @racket[v], the current value, and the
selection to restore. All three are @racket[#f] when there is nothing to undo. @racket[queue] is one of
the history's; @racket[#f] is the first.}
@defproc[(history-redo [h history?] [v any/c] [child (or/c exact-nonnegative-integer? #f) #f]
                       [#:queue queue (or/c undo-queue? #f) #f])
         (values (or/c history? #f) (or/c change? #f) any/c)]{
The history with the step that @racket[queue] undid last done again, the change to apply to @racket[v] and the selection to
restore, or three @racket[#f] when there is nothing to redo. With @racket[child], the step to that node instead. Raises
@racket[exn:fail:contract] when @racket[child] is not a child of the current node.}
@defproc[(history-can-undo? [h history?] [#:queue queue (or/c undo-queue? #f) #f]) boolean?]{Whether @racket[queue] has
something to undo. It may be asked after every frame: the history remembers the answer, and a step of another source brings
it up to date. The value is not looked at, so for text properties it may be true when another source has since set the same.}
@defproc[(history-can-redo? [h history?] [#:queue queue (or/c undo-queue? #f) #f]) boolean?]{Whether @racket[queue] has
something to redo.}
@defproc[(history-undo-step [h history?] [#:queue queue (or/c undo-queue? #f) #f]) (or/c exact-nonnegative-integer? #f)]{
The node of the step an undo of @racket[queue] would take back, the newest when a group is, or @racket[#f].}
@defproc[(history-redo-step [h history?] [#:queue queue (or/c undo-queue? #f) #f]) (or/c exact-nonnegative-integer? #f)]{
The node of the step a redo would do again, or @racket[#f].}
@defproc[(history-obstacle [h history?] [#:queue queue (or/c undo-queue? #f) #f])
         (or/c exact-nonnegative-integer? 'background #f)]{
What keeps @racket[queue] from undoing its latest step: the node of a later step that the kind of change cannot tell it
apart from, or @racket['background]. @racket[#f] when nothing does, which it always is for text.}

@subsection[#:tag "older-steps"]{Any step}

A step may be undone when others came after it, whoever made them. A later step @deftech{builds on} an earlier one when it
deletes or edits what that put in, removes the place where that took something out, was recorded as relying on it, or
builds on a step that does. These are found when they are asked for, in one pass over the later steps.

@defproc[(history-steps [h history?] [#:queue queue (or/c undo-queue? #f) #f] [#:undone? undone? any/c #f])
         (listof exact-nonnegative-integer?)]{
The nodes of the steps that led to the current value, newest first, for a list to show: those @racket[queue] wants, or all.
Those that are undone are left out, unless @racket[undone?] is true. Recorded undos are never among them.}
@defproc[(history-undo-plan [h history?] [v any/c] [id exact-nonnegative-integer?]
                            [#:dependents dependents (or/c 'with 'only 'refuse) 'refuse])
         (or/c undo-plan? #f)]{
What undoing the step to node @racket[id] would do to @racket[v], the current value, before anything is done. @racket[#f] when
the step is undone already or did not lead to the current value. @racket[dependents] says what happens to the steps that
build on it: @racket['with] undoes them too, @racket['only] leaves them, and @racket['refuse] undoes nothing when there are any.}
@defproc[(history-undo-at [h history?] [v any/c] [id exact-nonnegative-integer?]
                          [#:dependents dependents (or/c 'with 'only 'refuse) 'refuse]
                          [#:source source any/c (history-node-source h id)])
         (values (or/c history? #f) (or/c change? #f) any/c)]{
Does what @racket[history-undo-plan] says, with the results of @racket[history-undo]; three @racket[#f] when it says
nothing or has no change. @racket[source] is who undoes it: the Redo of a queue that wants it gives the steps back.}
@defstruct*[undo-plan ([steps (listof exact-nonnegative-integer?)] [dependents (listof exact-nonnegative-integer?)]
                       [change (or/c change? #f)] [obstacle (or/c exact-nonnegative-integer? 'background #f)])
            #:omit-constructor]{What undoing a step comes to.
@racket[steps] are the nodes of the steps that go, newest first; the rest of a step's group goes with it.
@racket[dependents] are those that build on the step, whether they go or stay. @racket[change] is what to apply to the
value, @racket[#f] when nothing is to be done, and @racket[obstacle] is as in @racket[history-obstacle].}

@examples[#:eval ev
(code:comment "the tool changes a letter of what the person typed")
(define-values (a1 a2) (values (changes-single 0 0 0 "abc") (changes-single 3 1 2 "X")))
(define built (history-record (history-record (make-history) a1 empty-rope) a2 (string->rope "abc")))
(history-steps built)
(define what (history-undo-plan built (string->rope "aXc") 1 #:dependents 'with))
(list (undo-plan-steps what) (undo-plan-dependents what))
(undo-plan-change (history-undo-plan built (string->rope "aXc") 1))]

@subsection{Looking back}

@defproc[(history-path [h history?]) (listof exact-nonnegative-integer?)]{The nodes that led to the current value, newest
first, with recorded undos and redos, and the start last.}
@defproc[(history-past [h history?] [v any/c]) stream?]{
The @racket[history-moment]s of @racket[history-path], with @racket[v], the current value, first. A value is worked out when it is
looked at, from the one after it, and then kept, so going back and forth costs little. What changed in the @tech{background}
is in all of them. The stream ends early at a step that the kind of change cannot tell from what the background did since,
which never happens for text.}
@defstruct*[history-moment ([step exact-nonnegative-integer?] [value any/c] [back (or/c change? #f)])
            #:omit-constructor]{
A value on the way to the current one, the node of the step that gave it, and the change that takes that step back from it,
@racket[#f] at the start.}
@defproc[(change-places [c change?]) (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]{
Where in a text the @tech{change} @racket[c], a change set or an editor state's, does something: the ranges it takes out or
sets a property on, first to last, and an empty one where it only puts something in. Of an @racket[undo-plan-change], that is
where the step's text is now; of a @racket[history-moment-back], what the step did.}

@subsection{The tree}

@defproc[(history-current [h history?]) exact-nonnegative-integer?]{The number of the current node.}
@defproc[(history-children [h history?] [id exact-nonnegative-integer? (history-current h)])
         (listof exact-nonnegative-integer?)]{The children of node @racket[id], oldest first.}
@defproc[(history-node-time [h history?] [id exact-nonnegative-integer? (history-current h)]) real?]{The
time recorded for node @racket[id].}
@defproc[(history-node-source [h history?] [id exact-nonnegative-integer? (history-current h)]) any/c]{The source of its
step; that of an undo or redo is the source of what it undid.}
@defproc[(history-node-author [h history?] [id exact-nonnegative-integer? (history-current h)]) any/c]{Who did it, where the program told more than the source, else @racket[#f].}
@defproc[(history-node-label [h history?] [id exact-nonnegative-integer? (history-current h)]) any/c]{What the step was
recorded as, for a menu or a list to show, or @racket[#f].}
@defproc[(history-node-undoes [h history?] [id exact-nonnegative-integer? (history-current h)])
         (listof exact-nonnegative-integer?)]{The nodes whose steps node @racket[id] undid, newest first, when it is a
recorded undo.}
@defproc[(history-node-relies-on [h history?] [id exact-nonnegative-integer? (history-current h)])
         (listof exact-nonnegative-integer?)]{The nodes the step was recorded as relying on.}
@defproc[(history-node-count [h history?]) exact-positive-integer?]{The number of nodes, the root
included.}

@examples[#:eval ev
(define c1 (changes-single 0 0 0 "a"))
(define c2 (changes-single 1 1 1 "b"))
(define h1 (history-record empty-history c1 empty-rope))
(define h2 (history-record h1 c2 (string->rope "a") #:label "Add b"))
(list (history-current h2) (history-node-label h2) (history-can-undo? h2) (history-can-redo? h2))
(define-values (h-up undo-change sel) (history-undo h2 (string->rope "ab")))
(list (history-current h-up) (history-can-redo? h-up))
(define-values (h-down redo-change sel2) (history-redo h-up (string->rope "a")))
(history-current h-down)
(define c3 (changes-single 1 1 1 "c"))
(define h3 (history-record h-up c3 (string->rope "a")))
(history-children h-up)
(history-node-count h3)
(code:comment "steps of two sources: the older one's undo is a step, which says what it undid")
(define both (make-history #:queues (list person-queue (undo-queue 'tool (lambda (source) (eq? source 'tool))))))
(define h4 (history-record (history-record both c1 empty-rope) c2 (string->rope "a") #:source 'tool))
(define-values (h5 undo-a sel3) (history-undo h4 (string->rope "ab")))
(rope->string (changes-apply undo-a (string->rope "ab")))
(list (history-node-count h5) (history-node-undoes h5))]

@subsection[#:tag "change"]{Kinds of change}

The history never looks inside a change or a value. A @deftech{change} is an immutable value with the generic
interface @racket[gen:change], so the same record works for any kind of data. A @tech{change set} is one kind, for a
@racket[rope?]. An editor state records a text together with its properties.

@defidform[gen:change]{The interface. Only @racket[change-apply] is required. A kind that cannot tell two changes apart,
such as one that replaces a whole value, leaves out @racket[change-rebase]: its steps are then undone from the last, and
@racket[history-obstacle] names the step in the way.}
@defproc[(change? [v any/c]) boolean?]{Whether @racket[v] implements @racket[gen:change].}
@defproc[(change-apply [c change?] [v any/c]) (values any/c change?)]{The value @racket[c] makes of @racket[v], and the
change that takes it back.}
@defproc[(change-rebase [a change?] [b change?] [back change?]) (values (or/c change? #f) (or/c change? #f))]{
For two changes of one value: @racket[a] for the value @racket[b] gives, and @racket[b] for the value @racket[a] gives. Doing
@racket[b] and then the first gives what doing @racket[a] and then the second does. Two @racket[#f] when they cannot
be told apart. @racket[back], when it is given, takes @racket[b] back.}
@defproc[(change-compose [a change?] [b change?] [undone change?]) (or/c change? #f)]{@racket[a] and then @racket[b] as one
change, or @racket[#f]. @racket[undone], when it is given, is the change @racket[a] takes back, so that what @racket[a] takes out
and @racket[b] puts in again can be left where it is.}
@defproc[(change-depends? [c change?] [back change?]) boolean?]{Whether @racket[c] @tech{builds on} an earlier change.
@racket[back] takes that one back, and is for the same value as @racket[c]. Whatever a kind says, a change also builds on what
@racket[change-rebase] cannot tell it apart from; a kind that leaves this out says no more than that.}
@defproc[(change-joins? [a change?] [b change?]) boolean?]{Whether @racket[a] and then @racket[b] can be composed without losing
anything that counts when another change is rebased past them. The history then holds two changes in the @tech{background} as
one. A kind that leaves it out always says so. Text says so when both only insert or both only delete.}
@defproc[(change-empty? [c change?]) boolean?]{Whether @racket[c] does nothing. A kind that leaves it out never says so.}
@defproc[(change-map-selection [c change?] [selection any/c]) any/c]{@racket[selection] carried through @racket[c]. A
kind that leaves it out gives it back as it is.}

A counter, whose changes add to it, in the record of two queues made above:

@examples[#:eval ev
(eval:no-prompt
 (struct add (n)
   #:transparent
   #:methods gen:change
   [(define (change-apply c v) (values (+ v (add-n c)) (add (- (add-n c)))))
    (define (change-rebase a b [back #f]) (values a b))
    (define (change-compose a b [undone #f]) (add (+ (add-n a) (add-n b))))
    (define (change-empty? c) (zero? (add-n c)))]))
(define counted (history-record (history-record both (add 5) 0) (add 100) 5 #:source 'tool))
(define-values (h6 less sel4) (history-undo counted 105))
less]

@subsection[#:tag "data-changes"]{Undo for lists, tables and settings}

An application that holds its data as immutable values can keep a history of it without a kind of change of its own.

@defproc[(list-change [len exact-nonnegative-integer?]
                      [splices (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? list?))]) change?]{
A @tech{change} of a list of @racket[len] items, such as the rows of a table: each splice is where it starts, where it ends
and the items that take the place of those between. All are in the positions of the old list, and none overlap. Undo passes
one past another as it does for text, with an item for a character. A selection is the position of an item.}
@defproc[(list-splice [l list?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [items list?]) change?]{
The @racket[list-change] of @racket[l] with one splice.}
@defproc[(list-changes-between [old list?] [new list?]) change?]{One splice, as small as it can be, that makes @racket[new] of
@racket[old]. Items are compared with @racket[equal?].}
@defproc[(list-change? [v any/c]) boolean?]{Whether @racket[v] is a change of a list.}

@defproc[(keyed-set [path (non-empty-listof any/c)] [value any/c]) change?]{A change of an immutable hash that puts
@racket[value] at @racket[path]: a key, or several that lead through hashes in hashes, all of which must be there.}
@defproc[(keyed-remove [path (non-empty-listof any/c)]) change?]{A change of a hash that takes out what is at @racket[path].}
@defproc[(keyed-change [edit keyed-change?] ...) change?]{Several of these, one after another, as one change.

Two changes have nothing to do with one another unless the path of one begins with that of the other. Where they set the same
thing the later stands: undoing the earlier one alone leaves it, and undoing both gives what was there before.}
@defproc[(keyed-change? [v any/c]) boolean?]{Whether @racket[v] is a change of a hash.}

@defproc[(value-change [from any/c] [to any/c]) change?]{A change of any value at all, from @racket[from] to @racket[to].
Two of these cannot be told apart, so every later step @tech{builds on} the earlier ones, and they are undone in order.}
@defproc[(value-change? [v any/c]) boolean?]{Whether @racket[v] is one.}

@defproc[(parts-change [part (or/c change? #f)] ...) change?]{A change of a vector: one change for each of its places, or
@racket[#f] for one that stays. With it a table is a list of rows beside a hash of cells, in one history.}
@defproc[(parts-change? [v any/c]) boolean?]{Whether @racket[v] is one.}

@examples[#:eval ev
(code:comment "rows by number, and the cells of each")
(define table (vector-immutable '(1 2) (hash 1 (hash 'item "Paper") 2 (hash 'item "Ink"))))
(define price (parts-change #f (keyed-set '(1 price) 3)))
(define with-price (history-record (make-history) price table))
(define-values (table2 _back) (change-apply price table))
(define new-row (parts-change (list-splice '(1 2) 0 0 '(3)) (keyed-set '(3) (hash 'item "Pens"))))
(define with-row (history-record with-price new-row table2))
(define-values (table3 _back2) (change-apply new-row table2))
(code:comment "the price goes, and the row put in since stays")
(define-values (_h no-price _s) (history-undo-at with-row table3 1))
(define-values (table4 _back3) (change-apply no-price table3))
table4]

@subsection{Undo as an extension}

Undo is an ordinary extension of an editor state: a state field that holds the history, and two functions that
build transactions like any command's. A transaction's source, label and group are annotations
(@racket[source-annotation], @racket[label-annotation], @racket[group-annotation]). Setting and removing text
properties is recorded with the text, so an undone deletion comes back with its links.

The history field joins typing into one step when a transaction has the user event @racket['typing] or
@racket['delete] and a @racket[time-annotation], and the last recorded step of its source was the same kind of event
within the group time. With no time annotation no step joins the last one, which keeps the update pure.

@defproc[(history-extension [#:group-ms group-ms real? 500]
                            [#:queues queues (non-empty-listof undo-queue?) (list person-queue)]
                            [#:limit limit (or/c exact-positive-integer? #f) 10000]) state-field?]{
The undo extension, with a history as @racket[make-history] makes it. It joins typing or deleting that comes within
@racket[group-ms] milliseconds of the last into one step. With the defaults it is @racket[history-field].}
@defthing[history-field state-field?]{The undo extension with the defaults.}
@defproc[(state-history [s editor-state?]) history?]{The history of @racket[s]. Raises
@racket[exn:fail:contract] when @racket[s] has no history extension.}
@defproc[(undo-transaction [s editor-state?] [#:queue queue (or/c undo-queue? #f) #f]) (or/c transaction? #f)]{
A transaction that undoes the latest step of @racket[queue], the first of the history's when it is @racket[#f], with the
selection that step had before it, or @racket[#f] when there is nothing to undo. Its user event is @racket['undo].}
@defproc[(undo-at-transaction [s editor-state?] [id exact-nonnegative-integer?]
                              [#:dependents dependents (or/c 'with 'only 'refuse) 'refuse]
                              [#:source source any/c 'person])
         (or/c transaction? #f)]{
A transaction that undoes the step to the node @racket[id], as @racket[history-undo-at] does, or @racket[#f] when that has
nothing to do. Its user event is @racket['undo].}
@defproc[(state-undo-plan [s editor-state?] [id exact-nonnegative-integer?]
                          [#:dependents dependents (or/c 'with 'only 'refuse) 'refuse])
         (or/c undo-plan? #f)]{
What @racket[undo-at-transaction] would do, before it is done, as @racket[history-undo-plan] says it.}
@defproc[(state-past [s editor-state?]) stream?]{The states that led to @racket[s], newest first, as the
@racket[history-moment]s of @racket[history-past]. An earlier one is to look at: it has the text and the properties of then, and the
fields and providers of @racket[s] as they start with those, but an empty history, and no filters or listeners.}
@defproc[(redo-transaction [s editor-state?] [child (or/c exact-nonnegative-integer? #f) #f]
                           [#:queue queue (or/c undo-queue? #f) #f])
         (or/c transaction? #f)]{
A transaction that redoes the step @racket[queue] undid last, or the step to the node @racket[child] to take another
branch, or @racket[#f] when there is nothing to redo. Its user event is @racket['redo].}
@defproc[(history-boundary-transaction [s editor-state?]) transaction?]{
A transaction that changes nothing but ends the step that may still take typing, so that the next edit
is a step of its own however soon it comes.}

@examples[#:eval ev
(define (type s str pos time)
  (state-dispatch s (make-transaction s #:changes (list (list pos pos str))
                                      #:annotations (list (cons user-event-annotation 'typing)
                                                          (cons time-annotation time)))))
(define e0 (make-editor-state "" #:extensions (list (history-extension))))
(define e1 (type (type (type e0 "a" 0 100) "b" 1 200) "c" 2 300))
(code:line (editor-state-string e1) (code:comment "three transactions"))
(history-node-count (state-history e1))
(define e2 (state-dispatch e1 (undo-transaction e1)))
(code:line (editor-state-string e2) (code:comment "one undo takes back all of them"))
(undo-transaction e2)
(define e3 (type (state-dispatch e2 (history-boundary-transaction e2)) "x" 0 400))
(history-children (state-history e3) 0)
(code:comment "a change in the background stays when the person's typing is undone")
(define e4 (state-dispatch e1 (make-transaction e1 #:changes '((0 0 "# ") (2 2 "-"))
                                                #:annotations (list (cons add-to-history-annotation #f)))))
(editor-state-string e4)
(editor-state-string (state-dispatch e4 (undo-transaction e4)))]

@section[#:tag "properties"]{Text properties}
@declare-exporting[rally-text/main]

Text properties belong to the text. They are kept with it, copied and pasted with it, and saved where a
format can hold them: this range was pasted from another program, this is a link to that note. A
@deftech{property set} is an interval tree of key and value ranges, mapped through each change. It is
kept beside the text in the editor state, not inside the tree of chunks, so a document with no
properties pays nothing.

Setting a key over a range replaces the value of that key there, as @tt{put-text-property} does in
Emacs, and keeps the parts of older ranges of the same key outside it. Ranges of one key with @racket[equal?]
values that touch are one range. When the property set is mapped
through an edit, a range's start maps to the @racket['after] side and its end to the @racket['before]
side. Text typed at the edge of a link is not part of the link, and text typed inside it is. A range
whose text is all deleted is dropped.

@defproc[(property-set? [v any/c]) boolean?]{Whether @racket[v] is a property set.}
@defthing[empty-property-set property-set?]{A property set with no ranges.}
@defproc[(property-set-put [ps property-set?] [from exact-nonnegative-integer?]
                           [to exact-nonnegative-integer?] [key any/c] [value any/c]) property-set?]{
@racket[ps] with @racket[key] set to @racket[value] from @racket[from] to @racket[to]. An empty range
changes nothing. Raises @racket[exn:fail:contract] unless @racket[from] is at most @racket[to].}
@defproc[(property-set-remove [ps property-set?] [from exact-nonnegative-integer?]
                              [to exact-nonnegative-integer?] [key any/c]) property-set?]{
@racket[ps] with @racket[key] removed from @racket[from] to @racket[to], keeping the parts of its ranges
outside that range.}
@defproc[(property-set-at [ps property-set?] [pos exact-nonnegative-integer?]) (and/c hash? immutable?)]{
The properties of the character at @racket[pos], as an immutable hash from key to value.}
@defproc[(property-set-in [ps property-set?] [from exact-nonnegative-integer?]
                          [to exact-nonnegative-integer?])
         (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? any/c any/c))]{
The ranges of @racket[ps] that overlap @racket[from] to @racket[to], as
@racket[(list from to key value)]. A range that only touches it at an edge is not included.}
@defproc[(property-set->list [ps property-set?])
         (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? any/c any/c))]{
Every range of @racket[ps], in order of their starts.}
@defproc[(property-set-count [ps property-set?]) exact-nonnegative-integer?]{The number of ranges.}
@defproc[(property-set-map [ps property-set?] [c changes?]) property-set?]{@racket[ps] after the edit
@racket[c].}
@defproc[(property-set-slice [ps property-set?] [from exact-nonnegative-integer?]
                             [to exact-nonnegative-integer?])
         (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? any/c any/c))]{
For copying: the properties of @racket[from] to @racket[to], clipped to it and counted from its start.}
@defproc[(property-set-paste [ps property-set?] [at exact-nonnegative-integer?]
                             [slice (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? any/c any/c))])
         property-set?]{
For pasting: the properties of a slice put at offset @racket[at], after the text itself was inserted
there.}

@examples[#:eval ev
(define ps (property-set-put (property-set-put empty-property-set 0 5 'link "note-1") 2 4 'bold #t))
(property-set->list ps)
(property-set-at ps 3)
(property-set-in ps 4 5)
(property-set->list (property-set-put ps 3 8 'link "note-2"))
(property-set->list (property-set-remove ps 1 3 'link))
(property-set->list (property-set-map ps (changes-single 10 5 5 "!")))
(property-set->list (property-set-map ps (changes-single 10 3 3 "!")))
(define slice (property-set-slice ps 1 4))
slice
(property-set->list (property-set-paste empty-property-set 10 slice))]

@section[#:tag "styled-text"]{Styled text}
@declare-exporting[rally-text/main]

These text properties have agreed names, which a text view shows and which are carried to and from other programs:

@tabular[#:sep @hspace[2]
 (list (list @bold{Key} @bold{Value})
       (list @elem{@racket['bold], @racket['italic], @racket['underline], @racket['strike], @racket['code]} @racket[#t])
       (list @racket['link] "a string: where it goes")
       (list @racket['heading] @elem{@racket[1] to @racket[6], on the words of a line that is a heading of that level}))]

They say what a word is and not what it looks like, so there is none for a colour, a font or a size: text from another
program takes the look of the text it is put into. A property that does not hold is absent and never @racket[#f]. A
program's own properties have other keys. They stay with the text and are left out of HTML and RTF, but for the attributes of
paragraphs and the tables of a rich text (@secref["rich-text"]), which both have.

@defthing[styled-text-keys (listof symbol?)]{The keys above.}
@defproc[(styled-text-property? [key any/c] [value any/c]) boolean?]{Whether @racket[key] is one of them and @racket[value] is a
value it can have.}

@defstruct*[styled-text ([string string?] [properties list?])]{A stretch of text with its properties, which are ranges as
@racket[property-set-slice] gives them: @racket[(list from to key value)], counted from the string's start.}
@defproc[(styled-text-plain? [st styled-text?]) boolean?]{Whether HTML and RTF have no more to say of
@racket[st] than its string: none of the properties is one of those above, or an attribute of a paragraph or a table's.}
@defproc[(styled-text-split [st styled-text?]) (listof styled-text?)]{Its lines, without the line breaks: at least one.}
@defproc[(styled-text-join [sts (listof styled-text?)] [between string? ""]) styled-text?]{All of @racket[sts] in one, with
@racket[between] between each two.}
@defproc[(state-styled-text [s editor-state?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])
         styled-text?]{A part of a state's text with all of its properties.}
@defproc[(styled-text-effects [st styled-text?] [at exact-nonnegative-integer?]) (listof effect?)]{The effects for a
transaction that inserts @racket[(styled-text-string st)], which is then at @racket[at]. They set @racket[st]'s properties
there, and take away those of the names above that the text around it has.}

@examples[#:eval ev
(define s (make-editor-state "Dear all," #:extensions (list history-field)))
(define note (styled-text " see here" '((5 9 link "https://example.org/"))))
(define s2
  (state-dispatch s (make-transaction s #:changes (list (list 9 9 (styled-text-string note)))
                                      #:effects (styled-text-effects note 9))))
(property-set->list (editor-state-properties s2))]

@subsection[#:tag "html-rtf"]{HTML and RTF}
@declare-exporting[rally-text/main]

@deftogether[(@defproc[(styled-text->html [st styled-text?]) string?]
              @defproc[(styled-text->rtf [st styled-text?]) string?])]{@racket[st] as a fragment of HTML, and as an RTF document. A
text of one line is a part of a paragraph in HTML, so that a word can be pasted into a sentence; one of several lines is a
paragraph for each, with its attributes. A table is a table, with the widths of its columns, its merged cells, and what fills a cell
where that is a color such as @racket["#ffee00"]. An item of a list is one there too, with its number. A color with an alpha, such as
@racket["#80ff0000"], is written as what it is on white, and a name of a theme's color not at all. In RTF a further paragraph of an item,
one with the marker @racket['none], is indented text.}
@deftogether[(@defproc[(html->styled-text [html string?] [#:rich? rich? boolean? #f]) (or/c #f styled-text?)]
              @defproc[(rtf->styled-text [rtf string?] [#:rich? rich? boolean? #f]) (or/c #f styled-text?)])]{The text and the styles of what another program
wrote. Paragraphs, list items and a table's rows are a line each, with a bullet or a number before an item and a tab
between cells. With @racket[rich?] a table is a table and a paragraph has its attributes, for a rich text (@secref["rich-text"]);
a table inside a cell is lines all the same, and so is everything when a table has more than 10,000 cells or 1,000 columns. An item of a list then has
@racket['list-level] and no bullet or number in its text, and has @racket['list-start] only where counting gives it another number than it had. Left is
taken for the start of a line, and right for its end. A black border is taken to have the color of the text, and a white or a dark background of a paragraph
is left out, since the color of its letters is not read. In HTML, styles come from the elements and from their own CSS; style sheets are not read.

Both take text that nobody has checked. Nothing is loaded: pictures, scripts, frames and embedded objects are left out,
and so is text that is marked as hidden. A link is kept when it is @tt{http}, @tt{https}, @tt{mailto} or @tt{tel}, and
otherwise only its words are. The result is @racket[#f] for more than 4,000,000 characters, elements or groups more than
256 deep, or more than 20,000 styled ranges in one cell or between two tables, or 50,000 in all, and for RTF that does not start as RTF or has bytes in a code page that
cannot be read. Use the plain text then, which programs give beside these.}

@examples[#:eval ev
(styled-text->html (styled-text "Read this" '((5 9 bold #t))))
(html->styled-text "<p>Read <a href='https://example.org/'><i>this</i></a></p><ul><li>and that</ul>")
(html->styled-text "<a href='javascript:alert(1)'>press me</a>")]

@section[#:tag "rich-text"]{Rich text: paragraphs and tables}
@defmodule[rally-text/rich-text]

A @deftech{rich text} is a text with its properties, and nothing beside them. A paragraph is a line, and what is said of it
is a property of the line break that ends it. A table is lines too: the break of each says whether it ends a cell, a row or
the table. So a place in a cell is a place in the text like any other, and an edit, a selection, a search and undo by source
work there as they do elsewhere.

Everything here is a function of a rich text, and a change is a value: it is applied with @racket[change-apply], and joined
and undone as every kind of change is (@secref["change"]). No editor state is needed; for one there are a filter and transactions
(@secref["rich-text-states"]). The module is new and its names may still change, so it is
not part of @racketmodname[rally-text/main]. A program has them from @racketidfont{rally/text} or @racketidfont{rally/editor}.

@defproc[(rich-text [text rope?] [properties property-set?]) rich-text?]{A rich text.}
@defproc[(rich-text? [v any/c]) boolean?]{Whether @racket[v] is one.}
@deftogether[(@defproc[(rich-text-rope [d rich-text?]) rope?]
              @defproc[(rich-text-properties [d rich-text?]) property-set?])]{Its text and its properties.}
@defproc[(rich-text-change [text changes?] [steps (listof property-step?) '()]) rich-text-change?]{
A change: a change set for the text, and the properties it sets and takes off then. Of two steps on one property of the same
characters the later counts. Raises @racket[exn:fail:contract] when a step is not inside the text that @racket[text] gives.}
@defproc[(rich-text-change? [v any/c]) boolean?]{Whether @racket[v] is such a change.}
@deftogether[(@defproc[(rich-text-change-text [c rich-text-change?]) changes?]
              @defproc[(rich-text-change-steps [c rich-text-change?]) (listof property-step?)])]{The parts of a change.}
@defproc[(property-step [from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [key any/c] [value any/c]
                        [put? boolean? #t]) property-step?]{
Sets the property @racket[key] to @racket[value] from @racket[from] to @racket[to], places in the text after the change, or
takes it off when @racket[put?] is @racket[#f].}
@defproc[(property-step? [v any/c]) boolean?]{Whether @racket[v] is a step.}
@deftogether[(@defproc[(property-step-from [p property-step?]) exact-nonnegative-integer?]
              @defproc[(property-step-to [p property-step?]) exact-nonnegative-integer?]
              @defproc[(property-step-key [p property-step?]) any/c]
              @defproc[(property-step-value [p property-step?]) any/c]
              @defproc[(property-step-put? [p property-step?]) boolean?])]{The parts of a step.}

@subsection{Paragraphs}

@tabular[#:sep @hspace[2]
 (list (list @bold{Key} @bold{Value})
       (list @racket['align] @elem{@racket['start], @racket['center], @racket['end] or @racket['justify]})
       (list @elem{@racket['indent-start], @racket['indent-end]} "a number from 0")
       (list @racket['indent-first] "a number, below 0 for a first line that hangs out")
       (list @elem{@racket['space-before], @racket['space-after]} "a number from 0")
       (list @racket['line-spacing] "a number from 1: how many times the height that its letters need")
       (list @racket['tab-stops] @elem{a list of @racket[(list _place _align _leader)]: a number above 0, counted from where text without an indent starts;
                                       @racket['start], @racket['center], @racket['end] or @racket['decimal], what of the text is there;
                                       @racket['dots], @racket['line] or @racket[#f], what the tab shows})
       (list @elem{@racket['border-top], @racket['border-end], @racket['border-bottom], @racket['border-start]}
             @elem{a width above 0, or @racket[(list _width _color)] with a string})
       (list @racket['background] "a color as a string, or the name of one of a theme's as a symbol")
       (list @racket['list-level] "an integer from 1, the outermost: it is an item of a list")
       (list @racket['list-marker] @elem{@racket['bullet], which is meant without it; @racket['decimal], @racket['lower-letter], @racket['upper-letter],
                                         @racket['lower-roman] or @racket['upper-roman]; or @racket['none], for one more paragraph of the item before it})
       (list @racket['list-format] @elem{a string, such as @racket["(%2)"] or @racket["%1.%2"], where @tt{%2} is the number of the second level; for a bullet, what is
                                         shown for it})
       (list @racket['list-start] @elem{the item's number, an integer from 0; or @racket['continue]})
       (list @racket['page-break-before] @elem{@racket[#t]: it starts a new page})
       (list @racket['section] @elem{a symbol, a string or an integer from 0: a section of the text starts with it, which goes on to the next paragraph that has one. The value
                                     names it, for a program that shows sections differently, as a @racketmodname[rally/editor] view on pages does})
       (list @racket['keep-with-next] @elem{@racket[#t]: it is on the page on which the next paragraph starts})
       (list @racket['keep-together] @elem{@racket[#t]: it is on one page}))]

The numbers are in the unit the program shows them in. A program's own keys are kept beside these, and so is a value that is
not listed. The last paragraph has no line break when the text does not end with one, and then has no attributes.

@bold{Lists.} An item's number is not in the text: it follows from the items before it, and changes as they come and go. Items count by level. A paragraph
that is no item ends all lists, and so does the end of a cell, so the next item is number 1 again. One with a @racket['list-start] of
@racket['continue] goes on from the last item of its level instead, whatever was between. An item ends the counting of the levels inside it, and a
bullet that of its own level too. A paragraph with the marker @racket['none] ends nothing and is not counted.

Paragraphs next to each other that say the same of their borders, background and indents are in one box. @racket['page-break-before], @racket['section] and
@racket['list-start] are of the paragraph's start: when it is divided its first part keeps them.

@defproc[(text-list-marker [d rich-text?] [pos exact-nonnegative-integer?]) (or/c string? #f)]{What the paragraph that @racket[pos] is in shows before its
text as an item of a list, such as @racket["2."] or @racket["(b)"]; @racket[#f] when it is none or shows nothing.}

@examples[#:eval ev
(require rally-text/rich-text)
(define terms (rich-text (string->rope "Rooms\nHours\nFees\n")
                         (for/fold ([p empty-property-set]) ([at (list 5 11 16)])
                           (property-set-put (property-set-put p at (add1 at) 'list-level 1) at (add1 at) 'list-marker 'decimal))))
(for/list ([at (list 0 6 12)]) (text-list-marker terms at))]

@defthing[paragraph-keys (listof symbol?)]{The keys above.}
@defproc[(paragraph-attribute? [key any/c] [value any/c]) boolean?]{Whether @racket[key] is one of them and @racket[value] is a
value it can have.}
@defproc[(text-paragraphs [d rich-text?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])
         (listof text-paragraph?)]{The paragraphs that @racket[from] to @racket[to] is in or has something of, at least one. The
lines of a table are among them, with the empty lines of its rows' and its own break.}
@defproc[(text-paragraph? [v any/c]) boolean?]{Whether @racket[v] is a paragraph as @racket[text-paragraphs] gives it.}
@deftogether[(@defproc[(text-paragraph-from [p text-paragraph?]) exact-nonnegative-integer?]
              @defproc[(text-paragraph-to [p text-paragraph?]) exact-nonnegative-integer?]
              @defproc[(text-paragraph-break [p text-paragraph?]) (or/c exact-nonnegative-integer? #f)])]{Where its text starts and
ends, and where the line break after it is, @racket[#f] when there is none.}
@defproc[(text-paragraph-ends [p text-paragraph?]) (or/c 'paragraph 'cell-paragraph 'cell 'row 'table)]{What its break ends.}
@deftogether[(@defproc[(text-paragraph-properties [p text-paragraph?]) (and/c hash? immutable?)]
              @defproc[(text-paragraph-attributes [p text-paragraph?]) (and/c hash? immutable?)])]{All the properties of its break,
and only the attributes above that have a value they can have.}
@defproc[(set-paragraph-attributes [d rich-text?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?]
                                   [attributes hash?]) (or/c rich-text-change? #f)]{
The change that sets @racket[attributes] on the paragraphs of @racket[from] to @racket[to], or @racket[#f] when it would do
nothing. A value of @racket[#f] takes an attribute off. A last paragraph without a line break gets one. Every place in the
text stays where it is, so a selection does too: give a transaction the one there is. Raises @racket[exn:fail:contract] for a
value that an attribute cannot have, and for a key of a table.}

@examples[#:eval ev
(require rally-text/rich-text)
(define (after d change) (let-values ([(d* back) (change-apply change d)]) d*))
(define d (rich-text (string->rope "Fees\nDue in 30 days\n") empty-property-set))
(define centred (after d (set-paragraph-attributes d 0 0 (hash 'align 'center))))
(map text-paragraph-attributes (text-paragraphs centred 0 10))]

@subsection{Tables}

The property @racket['ends] of a line break is @racket['cell-paragraph] for a paragraph with more of its cell after it,
@racket['cell], @racket['row] or @racket['table]; without it the break ends a plain paragraph. A row and the table have a break
of their own, an empty line, so a table of one row with the cells @tt{a} and @tt{b} is @racket["a\nb\n\n\n"]. A cell's break may
have a @racket['column-span] and a @racket['row-span], integers from 1, and a @racket['fill] with any value; the table's a list
of @racket['column-widths].

How a table looks is on the same breaks, in pixels:
@itemlist[
 @item{@racket['table-lines] on the table's is @racket[(list _outside _inside)], the lines around the table and those between its cells. Each is
       @racket['none], a width, @racket[(list _width _color)] with a string for the color, or @racket[(list _width _color _kind)] with a string or
       @racket[#f] for the color and @racket['solid], @racket['double], @racket['dashed] or @racket['dotted]. The width of a double line is that of both
       with what is between them.}
 @item{@racket['cell-margins] on the table's is @racket[(list _top _end _bottom _start)], the room between a cell's edge and its text. On a cell's it is
       that of the one cell.}
 @item{@racket['table-indent] on the table's is how much further in than the text it starts, before the text when it is below 0.
       @racket['table-align] is @racket['center] or @racket['end] for a table that is narrower than the text and stands in the middle or at the end; it
       then has no indent.}
 @item{@racket['cell-top], @racket['cell-end], @racket['cell-bottom] and @racket['cell-start] on a cell's are the lines at its sides, as above. They go
       before the table's, and of what two cells say of the line between them the wider holds; of two as wide a double one holds against a solid one, that
       against a dashed one, and that against a dotted one.}
 @item{@racket['vertical-align] on a cell's is @racket['top], @racket['center] or @racket['bottom]: where its words stand when the row is higher.}
 @item{@racket['row-height] on a row's is how high it is at least, from the line above it to the line below it, or @racket[(list 'exactly _height)]. What
       does not fit in such a row is not seen.}
 @item{@racket['heading-row] on a row's is @racket[#t] when the row belongs to the table's head. The rows from the first on that have it are the head.}]
A table that says nothing of its lines or margins has those of the view. A value of another kind is passed over.

A program's own properties may be on any break.

A merged cell covers cells that are still in the text, and empty. Every text is read as some table, whatever its breaks say: a
short row has empty cells, and a span covers only empty cells inside the table.

@defproc[(text-table-at [d rich-text?] [pos exact-nonnegative-integer?]) (or/c text-table? #f)]{The table that @racket[pos] is in,
or @racket[#f]. Only the table and a little around it is read.}
@defproc[(text-table? [v any/c]) boolean?]{Whether @racket[v] is a table.}
@deftogether[(@defproc[(text-table-from [t text-table?]) exact-nonnegative-integer?]
              @defproc[(text-table-to [t text-table?]) exact-nonnegative-integer?]
              @defproc[(text-table-break [t text-table?]) (or/c exact-nonnegative-integer? #f)]
              @defproc[(text-table-properties [t text-table?]) (and/c hash? immutable?)])]{The range of the table with all of its
breaks, where its own break is, @racket[#f] when that is gone, and what is on that break.}
@defproc[(text-table-column-count [t text-table?]) exact-positive-integer?]{How many columns it has: as many as its longest row.}
@defproc[(text-table-column-widths [t text-table?]) (listof (or/c #f (and/c rational? positive?)))]{The width of each column,
@racket[#f] where none is known.}
@defproc[(text-table-rows [t text-table?]) (listof text-table-row?)]{Its rows, at least one.}
@defproc[(text-table-cell-at [t text-table?] [pos exact-nonnegative-integer?]) (or/c text-table-cell? #f)]{The cell that
@racket[pos] is in: the merged one when it is in a cell that this covers, and @racket[#f] outside the table and on the empty line
of a row's or the table's break.}
@defproc[(text-table-cells-between [t text-table?] [a text-table-cell?] [b text-table-cell?]) (listof text-table-cell?)]{The cells of
the rectangle with @racket[a] and @racket[b] in two of its corners, in the text's order, as a selection from the one to the other has
them. It grows until no merged cell is in it in part.}
@defproc[(text-table-cell-ref [t text-table?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?])
         text-table-cell?]{The cell that is seen in a row and a column, counted from 0.}
@defproc[(text-table-row? [v any/c]) boolean?]{Whether @racket[v] is a row.}
@deftogether[(@defproc[(text-table-row-index [r text-table-row?]) exact-nonnegative-integer?]
              @defproc[(text-table-row-from [r text-table-row?]) exact-nonnegative-integer?]
              @defproc[(text-table-row-to [r text-table-row?]) exact-nonnegative-integer?]
              @defproc[(text-table-row-break [r text-table-row?]) (or/c exact-nonnegative-integer? #f)]
              @defproc[(text-table-row-properties [r text-table-row?]) (and/c hash? immutable?)]
              @defproc[(text-table-row-cells [r text-table-row?]) (listof text-table-cell?)])]{Which row it is, its range, where its
own break is and what is on it, and the cells that are seen and start in it. A row that a merged cell covers has none.}
@defproc[(text-table-cell? [v any/c]) boolean?]{Whether @racket[v] is a cell.}
@deftogether[(@defproc[(text-table-cell-row [c text-table-cell?]) exact-nonnegative-integer?]
              @defproc[(text-table-cell-column [c text-table-cell?]) exact-nonnegative-integer?]
              @defproc[(text-table-cell-row-span [c text-table-cell?]) exact-positive-integer?]
              @defproc[(text-table-cell-column-span [c text-table-cell?]) exact-positive-integer?])]{The first row and column of a cell,
and how many it takes.}
@deftogether[(@defproc[(text-table-cell-from [c text-table-cell?]) exact-nonnegative-integer?]
              @defproc[(text-table-cell-to [c text-table-cell?]) exact-nonnegative-integer?]
              @defproc[(text-table-cell-break [c text-table-cell?]) (or/c exact-nonnegative-integer? #f)]
              @defproc[(text-table-cell-properties [c text-table-cell?]) (and/c hash? immutable?)])]{The range of its text, where its
break is, and what is on that. A cell that a short row lacks has no break, and an empty range where the row ends.}

@subsection{Changing a table}

@defproc[(keep-tables-whole [d rich-text?] [change rich-text-change?] [#:merged-cells? merged-cells? boolean? #t])
         (values rich-text-change? changes?)]{
What may be done of a change that knows nothing of tables, such as typing, pasting or a deletion: @racket[change] itself when
that is all of it. The second value takes a place in what @racket[change] would have given to where it is now.
@itemlist[
 @item{A deletion of a part of a table empties its cells, and one of the whole table takes it out. The line break before a table
       stays when its paragraph would run into the first cell.}
 @item{A line break that is put into a cell ends a paragraph of the cell.}
 @item{A line break that is put into a paragraph gets the attributes of the paragraph and a program's own properties, as with
       Enter; what @racket[change] sets itself counts more. In a cell it gets the attributes only.}
 @item{Without @racket[merged-cells?], what is put in has no spans, so its merged cells come in apart.}]
A change that takes back another is applied as it is, and not given to this function.}

Each command below gives two values: a change, and the selection after it. Both are @racket[#f] when there is nothing to do, as
when @racket[pos] is in no cell. A command first puts in what an uneven table lacks. No command copies a program's own properties
to a break that it makes, and a break that stays keeps those it has.

@defproc[(table-text [rows (non-empty-listof (non-empty-listof (or/c string? styled-text?)))]
                     [#:column-widths widths (or/c #f (listof (or/c #f (and/c rational? positive?)))) #f]
                     [#:lines lines (or/c #f list?) #f]
                     [#:margins margins (or/c #f list?) #f]
                     [#:heading-rows heading-rows exact-nonnegative-integer? 0]
                     [#:row-heights row-heights list? '()]
                     [#:indent indent (or/c #f rational?) #f]
                     [#:align align (or/c #f 'start 'center 'end) #f]) styled-text?]{
A table as a stretch of text, for @racket[insert-table]. A line break in a cell ends a paragraph of it. @racket[lines] and
@racket[margins] are the table's @racket['table-lines] and @racket['cell-margins], and that many rows from the first on are its head.
@racket[row-heights] has a @racket['row-height] or @racket[#f] for each of the first rows, and @racket[indent] and @racket[align] are the table's
@racket['table-indent] and @racket['table-align].}
@defproc[(insert-table [d rich-text?] [pos exact-nonnegative-integer?] [table styled-text?]
                       [#:merged-cells? merged-cells? boolean? #t])
         (values (or/c rich-text-change? #f) (or/c selection? #f))]{
Puts in @racket[table], one that @racket[table-text] made or that was copied with its last line break. It comes before the
paragraph when @racket[pos] is at its start, and else between its two parts. Nothing is done inside a table. Without
@racket[merged-cells?] the table has no spans. Raises @racket[exn:fail:contract] when @racket[table] does not end with the break
of a table.}
@defproc[(insert-page-break [d rich-text?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])
         (values (or/c rich-text-change? #f) (or/c selection? #f))]{Has what follows @racket[to] start a new page, in place of the text from
@racket[from] on: the paragraph is divided there. One with text that starts there stays as it is and gets @racket['page-break-before], or loses it
when it has that already. Nothing is done in a table.}
@defproc[(insert-paragraph-above-table [d rich-text?] [pos exact-nonnegative-integer?])
         (values (or/c rich-text-change? #f) (or/c selection? #f))]{Puts an empty paragraph above the table that @racket[pos] is in. At the
start of a text there is no other way to one, since what is typed at a table's start goes into its first cell.}
@defproc[(delete-table [d rich-text?] [pos exact-nonnegative-integer?])
         (values (or/c rich-text-change? #f) (or/c selection? #f))]{Takes out the table that @racket[pos] is in.}
@deftogether[(@defproc[(insert-table-row [d rich-text?] [pos exact-nonnegative-integer?] [#:where where (or/c 'before 'after) 'after])
                       (values (or/c rich-text-change? #f) (or/c selection? #f))]
              @defproc[(insert-table-column [d rich-text?] [pos exact-nonnegative-integer?] [#:where where (or/c 'before 'after) 'after])
                       (values (or/c rich-text-change? #f) (or/c selection? #f))])]{
A row or a column of empty cells before or after the cell at @racket[pos]. A merged cell that it goes through gets larger.}
@deftogether[(@defproc[(delete-table-row [d rich-text?] [pos exact-nonnegative-integer?])
                       (values (or/c rich-text-change? #f) (or/c selection? #f))]
              @defproc[(delete-table-column [d rich-text?] [pos exact-nonnegative-integer?])
                       (values (or/c rich-text-change? #f) (or/c selection? #f))])]{
Takes out the row or the column of the cell at @racket[pos], all of them when the cell is merged, and the table when none is
left. A merged cell that also has others gets smaller and keeps its text.}
@defproc[(merge-table-cells [d rich-text?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?]
                            [#:merged-cells? merged-cells? boolean? #t])
         (values (or/c rich-text-change? #f) (or/c selection? #f))]{
Makes one cell of those between the cell at @racket[from] and the one at @racket[to], as two corners, with all that a merged cell
among them reaches. The text of each is in it, a paragraph or more for each that has any. Nothing is done without
@racket[merged-cells?], for a document that cannot have merged cells.}
@defproc[(split-table-cell [d rich-text?] [pos exact-nonnegative-integer?])
         (values (or/c rich-text-change? #f) (or/c selection? #f))]{Takes a merged cell apart. Its text stays in the first cell.}

@examples[#:eval ev
(define empty-text (rich-text (string->rope "") empty-property-set))
(define-values (put-in caret-after) (insert-table empty-text 0 (table-text '(("Item" "Cost") ("Tea" "3")))))
(define with-table (after empty-text put-in))
(rope->string (rich-text-rope with-table))
(define-values (merging merged-caret) (merge-table-cells with-table 0 5))
(define merged (after with-table merging))
(for/list ([row (text-table-rows (text-table-at merged 0))])
  (for/list ([cell (text-table-row-cells row)])
    (list (rope-ref-string (rich-text-rope merged) (text-table-cell-from cell) (text-table-cell-to cell))
          (text-table-cell-column-span cell))))]

@subsection[#:tag "rich-text-clipboard"]{Copied and pasted}

Copied text is a @racket[styled-text], in which the line breaks have their properties. @racket[styled-text->html] and
@racket[styled-text->rtf] write its tables, and @racket[html->styled-text] and @racket[rtf->styled-text] read them with @racket[#:rich? #t].

@defproc[(rich-text-slice [d rich-text?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?]) styled-text?]{A part of
@racket[d]. What is inside one cell comes without the cell.}
@defproc[(table-cells-text [d rich-text?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?]) (or/c #f styled-text?)]{The
cells between the one at @racket[from] and the one at @racket[to], as two corners, as a table; @racket[#f] when both are not in one table.}
@defproc[(styled-text->string [st styled-text?]) string?]{The plain text of @racket[st]. A row of a table is one line, with a tab between
cells: a line break or a tab in a cell is a space.}
@defproc[(styled-text-table? [st styled-text?]) boolean?]{Whether there is something of a table in @racket[st].}
@defproc[(text->table [text (or/c string? styled-text?)] [rows exact-positive-integer?]) (or/c #f styled-text?)]{What is pasted into
@racket[rows] rows of cells, as a table: a table of more than one cell, lines with tabs, or as many lines as there are rows. Else @racket[#f].}
@defproc[(paste-table-cells [d rich-text?] [pos exact-nonnegative-integer?] [table styled-text?] [#:merged-cells? merged-cells? boolean? #t])
         (values (or/c rich-text-change? #f) (or/c selection? #f))]{Puts the cells of @racket[table] over those from the cell at
@racket[pos] on, to the right and down. Rows and columns are added where there are too few; a merged cell that is in part among them comes apart.
Nothing is done when the table would get more than 10,000 cells by it.}
@defproc[(fit-styled-text [d rich-text?] [pos exact-nonnegative-integer?] [st styled-text?]) styled-text?]{@racket[st] as it can go in at
@racket[pos]: in a cell without its tables, a paragraph for each cell, and in the middle of a line with a line break before a table that it starts with.}

@examples[#:eval ev
(define copied (html->styled-text "<table><tr><td colspan=2>a<tr><td>b<td>c</table>" #:rich? #t))
(styled-text->string copied)
(text-table-cell-column-span (text-table-cell-ref (text-table-at (rich-text (string->rope (styled-text-string copied))
                                                                          (property-set-paste empty-property-set 0 (styled-text-properties copied)))
                                                               0)
                                                0 0))]

@subsection[#:tag "rich-text-states"]{In an editor state}

@defproc[(state-rich-text [s editor-state?]) rich-text?]{The text and the properties of @racket[s].}
@defproc[(rich-text-extension [#:no-merged-cells reason (or/c #f string?) #f]) list?]{
An extension for a state whose text is a rich text. It gives every transaction to @racket[keep-tables-whole], but for undo, redo and what
@racket[rich-text-transaction] made. A caret stays where the typed text ends. Where the document cannot have merged cells, because of what
it is saved as for one, @racket[reason] says why, for the person to read; what is put in then has none.}
@defproc[(state-merged-cells [s editor-state?]) (or/c boolean? string?)]{@racket[#t] for a state with that extension, or its
reason for no merged cells; @racket[#f] without the extension.}
@defproc[(rich-text-transaction [s editor-state?] [change (or/c rich-text-change? #f)] [selection (or/c selection? #f) #f]
                                [#:annotations annotations (listof (cons/c annotation-type? any/c)) '()])
         (or/c transaction? #f)]{
A transaction that makes @racket[change], which is one step of undo, or @racket[#f] when there is none. The filter leaves it as it
is, so @racket[change] has to keep tables whole, as the commands' do.}

@examples[#:eval ev
(define rich (make-editor-state (rich-text-rope with-table) #:properties (rich-text-properties with-table)
                                #:extensions (list (rich-text-extension) history-field)))
(code:line (define cut (state-dispatch rich (make-transaction rich #:changes '((2 7 ""))))) (code:comment "from one cell into the next"))
(editor-state-string cut)
(editor-state-string (state-dispatch cut (undo-transaction cut)))]

@section[#:tag "decorations"]{Decorations}
@declare-exporting[rally-text/main]

Decorations belong to a view of the text. An extension supplies them. They are never saved, never copied
and never in undo. A @deftech{decoration set} is a sorted interval tree mapped through each change.
There are four kinds:
@itemlist[
 @item{@racket['mark] styles a range. The spec is whatever the renderer will define: a color, an
       underline, a background.}
 @item{@racket['replace] shows a range as something else, or as nothing, without touching the text. A
       fold is one.}
 @item{@racket['widget] is something at a position that takes no text, such as an image preview.}
 @item{@racket['line] styles a whole line or marks it in a margin.}]

They map differently. For a mark or a replace, the start maps to the @racket['after] side and the end
to the @racket['before] side. Text typed at either edge is outside the range and text typed inside it is
inside, so a fold survives an edit to what it hides. A range whose text is all deleted is dropped. A
widget maps its position with its own side, @racket['before] unless given, so text typed where it is
goes after it. It is dropped when the text on both sides of it is deleted. A line decoration is kept at
a position, mapped @racket['before], and drawn on the line that position is on. Typing at the start of
the line leaves it there, and deleting the line break before it moves it to the line the two became. It
is dropped like a widget.

@defstruct*[decoration ([kind (or/c 'mark 'replace 'widget 'line)] [from exact-nonnegative-integer?]
                        [to exact-nonnegative-integer?] [spec any/c] [side (or/c 'before 'after #f)])
            #:transparent]{
One decoration. For a widget or a line, @racket[from] and @racket[to] are the same position. The
@racket[side] is used by widgets only. Use the constructors below, which check their arguments, in
place of making one directly.}
@defproc[(decoration-mark [from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [spec any/c])
         decoration?]{A mark decoration. Raises @racket[exn:fail:contract] unless @racket[from] is less than
@racket[to].}
@defproc[(decoration-replace [from exact-nonnegative-integer?] [to exact-nonnegative-integer?]
                             [spec any/c #f]) decoration?]{A replace decoration, with the same
requirement on the range.}
@defproc[(decoration-widget [pos exact-nonnegative-integer?] [spec any/c]
                            [#:side side (or/c 'before 'after) 'before]) decoration?]{A widget at
@racket[pos].}
@defproc[(decoration-line [pos exact-nonnegative-integer?] [spec any/c]) decoration?]{A line decoration
at @racket[pos], for the line @racket[pos] is on.}

@defproc[(decoration-set? [v any/c]) boolean?]{Whether @racket[v] is a decoration set.}
@defthing[empty-decoration-set decoration-set?]{A decoration set with no decorations.}
@defproc[(decoration-set [ds (listof decoration?) '()]) decoration-set?]{A decoration set of @racket[ds].}
@defproc[(decoration-set-add [s decoration-set?] [d decoration?] ...) decoration-set?]{@racket[s] with
the decorations @racket[d] added.}
@defproc[(decoration-set->list [s decoration-set?]) (listof decoration?)]{The decorations of @racket[s]
in order of their starts. Ones with the same start are in the order they were added.}
@defproc[(decoration-set-count [s decoration-set?]) exact-nonnegative-integer?]{The number of
decorations.}
@defproc[(decoration-set-map [s decoration-set?] [c changes?]) decoration-set?]{@racket[s] after the
edit @racket[c], as described above.}
@defproc[(decoration-set-filter [s decoration-set?] [keep? (-> decoration? any/c)]) decoration-set?]{
The decorations for which @racket[keep?] answers true. It takes time proportional to the size of
@racket[s].}
@defproc[(decoration-set-remove-starting [s decoration-set?] [from exact-nonnegative-integer?]
                                         [to exact-nonnegative-integer?])
         (values decoration-set? (listof decoration?))]{
Takes out the decorations that start from @racket[from] up to, but not including, @racket[to]. The
values are the set that is left and the decorations taken out, in order. It takes time proportional to
the logarithm of the size of @racket[s] and the number taken out, which is what a code colorer needs
when it replaces the marks of one window of a large file.}
@defproc[(decorations-in [s decoration-set?] [from exact-nonnegative-integer?]
                         [to exact-nonnegative-integer?]) (listof decoration?)]{
The decorations that meet @racket[from] to @racket[to]: ranges that overlap it, and widgets and line
decorations at positions from @racket[from] to @racket[to] inclusive. A range that only touches it at an
edge is not included.}
@defproc[(decorations-on-line [s decoration-set?] [t rope?] [line exact-positive-integer?])
         (listof decoration?)]{The line decorations drawn on @racket[line] of the text @racket[t].}
@defproc[(decoration-set-invariant-errors [s decoration-set?]) (listof string?)]{Every broken invariant
of the tree, in words, or the empty list when it is sound.}
@defproc[(decoration-set-depth [s decoration-set?]) exact-nonnegative-integer?]{The height of the tree.}

@examples[#:eval ev
(define dt (string->rope "one\ntwo\nthree"))
(define ds (decoration-set (list (decoration-mark 0 3 'keyword)
                                 (decoration-replace 4 7 "...")
                                 (decoration-widget 3 'preview)
                                 (decoration-line 8 'current-line))))
(map decoration-kind (decoration-set->list ds))
(map decoration-kind (decorations-in ds 0 3))
(decorations-on-line ds dt 3)
(define typed-at-edge (decoration-set-map ds (changes-single 13 0 0 "XX")))
(map (lambda (d) (list (decoration-kind d) (decoration-from d) (decoration-to d)))
     (decoration-set->list typed-at-edge))
(decoration-set-count (decoration-set-map ds (changes-single 13 4 7 "")))
(define-values (rest taken) (decoration-set-remove-starting ds 0 4))
(list (decoration-set-count rest) (length taken))
(decoration-set-invariant-errors ds)
(eval:error (decoration-mark 2 2 'empty))]

@section[#:tag "rangesets"]{Range sets}
@declare-exporting[rally-text/main]

A @deftech{range set} is a persistent interval tree, the structure under property sets and decoration
sets. It is an AVL tree ordered by the start of each range, in which every node caches the largest end
in its subtree and carries a shift that applies to its whole subtree. Mapping through an edit therefore
touches only what the edit touches. Ranges wholly after it move by adding to one shift, ranges wholly
before it are shared, and only the ranges that meet it are mapped one by one.

A range is an @racket[ent]: a start, an end and a value. Ranges with equal starts keep the order they
were added in. These bindings are for a client's own sets of ranges, such as the runs of text style an
engine keeps.

@defstruct*[ent ([from exact-nonnegative-integer?] [to exact-integer?] [value any/c]) #:transparent]{
One range with its value. @racket[rangeset-insert] requires @racket[from] to be at most @racket[to].}
@defproc[(rangeset? [v any/c]) boolean?]{Whether @racket[v] is a range set.}
@defthing[empty-rangeset rangeset?]{A range set with no ranges.}
@defproc[(list->rangeset [es (listof ent?)]) rangeset?]{A range set of @racket[es], inserted one at a
time, in any order.}
@defproc[(sorted-list->rangeset [es (listof ent?)]) rangeset?]{A range set of @racket[es], which must
be in order of their starts, built balanced in one pass instead of by inserting each. Raises
@racket[exn:fail:contract] if they are not in order.}
@defproc[(rangeset-insert [s rangeset?] [e ent?]) rangeset?]{@racket[s] with the range @racket[e]. Raises
@racket[exn:fail:contract] unless @racket[e] has a start that is an exact non-negative integer and an
end that is not before it.}
@defproc[(rangeset->list [s rangeset?]) (listof ent?)]{The ranges of @racket[s] in order of their
starts, with their true positions.}
@defproc[(rangeset-overlapping [s rangeset?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])
         (listof ent?)]{
The ranges that meet @racket[from] to @racket[to]: those that start at or before @racket[to] and end at
or after @racket[from]. Both ends are inclusive, so the caller decides about ranges that only touch it
and about empty ranges at an edge.}
@defproc[(rangeset-remove-starting [s rangeset?] [from exact-nonnegative-integer?]
                                   [to exact-nonnegative-integer?])
         (values rangeset? (listof ent?))]{
Takes out the ranges that start from @racket[from] up to, but not including, @racket[to]. The values are
what is left and the ranges taken out, in order.}
@defproc[(rangeset-at [s rangeset?] [pos exact-nonnegative-integer?])
         (values (or/c ent? #f) (or/c exact-nonnegative-integer? #f))]{
For sets of ranges that do not overlap, such as runs of text style. The first value is the range with
@racket[from] at most @racket[pos] and @racket[pos] less than @racket[to], or @racket[#f]. The second
is the least start after @racket[pos], or @racket[#f]. It takes time proportional to the logarithm of
the size of @racket[s].}
@defproc[(rangeset-map [s rangeset?] [c changes?]
                       [mapper (-> ent? (-> exact-nonnegative-integer? (or/c 'before 'after) exact-nonnegative-integer?)
                                   (-> exact-nonnegative-integer? boolean?) (or/c ent? #f))])
         rangeset?]{
Maps every range of @racket[s] through @racket[c]. For each range that meets a replaced range,
@racket[mapper] is called with the range, a function @racket[map-pos] and a predicate
@racket[inside?], and answers the new range or @racket[#f] to drop it. @racket[map-pos] takes a
position and a side and gives the position after that one replacement, and @racket[inside?] says
whether a position is strictly inside the text that replacement deletes. Ranges the edit does not meet
are shifted or shared without calling @racket[mapper].}

@examples[#:eval ev
(define runs (sorted-list->rangeset (list (ent 0 4 'plain) (ent 4 9 'bold) (ent 9 12 'plain))))
(map (lambda (e) (list (ent-from e) (ent-to e) (ent-value e))) (rangeset->list runs))
(let-values ([(hit next) (rangeset-at runs 5)]) (list (ent-value hit) next))
(let-values ([(hit next) (rangeset-at runs 12)]) (list hit next))
(map ent-value (rangeset-overlapping runs 4 4))
(define (keep-run e map-pos inside?)
  (define from (map-pos (ent-from e) 'after))
  (define to (map-pos (ent-to e) 'before))
  (and (< from to) (ent from to (ent-value e))))
(map (lambda (e) (list (ent-from e) (ent-to e)))
     (rangeset->list (rangeset-map runs (changes-single 12 2 2 "XYZ") keep-run)))
(let-values ([(left taken) (rangeset-remove-starting runs 3 9)])
  (list (length (rangeset->list left)) (map ent-value taken)))
(rangeset? (rangeset-insert runs (ent 2 3 'extra)))]

@section[#:tag "multi"]{Several selections}
@declare-exporting[rally-text/main]

A selection already holds several ranges, kept sorted and merged (@secref["markers"]). Mapping one
through an edit merges ranges that the edit brought together. A transaction takes a change set that
replaces many ranges, and an explicit selection. An undo step stores the selection before and after,
so undoing restores every range. This section adds what was missing: dropping a range, finding the one
at a position, choosing the main one, mapping every range through a function (a motion), and reading
every range's text. It also makes one edit per range as one change set, one transaction and so one undo
step, and it selects every match of a string.

@subsection{Working with the ranges}

@defproc[(selection-count [s selection?]) exact-positive-integer?]{The number of ranges.}
@defproc[(selection-drop [s selection?] [i exact-nonnegative-integer?]) selection?]{
@racket[s] without the range at index @racket[i]. The main range stays the main one. When @racket[i]
is the main range, the range before it, or the first, becomes main. Raises @racket[exn:fail:contract]
when @racket[i] is not an index of a range, or when @racket[s] has only one range, since a selection is
never empty.}
@defproc[(selection-range-at [s selection?] [pos exact-nonnegative-integer?])
         (or/c exact-nonnegative-integer? #f)]{
The index of the first range that contains @racket[pos] or has an edge there, so a click on a caret or on
a selection's edge finds it, or @racket[#f].}
@defproc[(selection-set-main [s selection?] [i exact-nonnegative-integer?]) selection?]{@racket[s] with
the range at index @racket[i] as the main one.}
@defproc[(selection-update [s selection?] [f (-> sel-range? exact-nonnegative-integer? sel-range?)])
         selection?]{
Every range through @racket[(f range index)], then sorted and merged: a motion, for every caret at
once. The main range is the one the old main range becomes.}
@defproc[(selection-strings [t rope?] [s selection?]) (listof string?)]{The text of every range of
@racket[s] in @racket[t], in order.}

@subsection{One edit per range}

@defproc[(range-edit [from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [ins string?]
                     [#:select select (or/c 'end 'start 'select) 'end]) range-edit?]{
What one range does: replace the characters from @racket[from] to @racket[to] of the old document with
@racket[ins]. @racket[select] says where the selection is after it. With @racket['end] there is a caret
after the inserted text, as after typing or deleting. With @racket['start] there is a caret before it,
and with @racket['select] the inserted text itself is selected, as a format command that keeps what it
formatted selected would have it. Raises @racket[exn:fail:contract] unless @racket[from] is at most
@racket[to].}
@defproc[(range-edit? [v any/c]) boolean?]{Whether @racket[v] is a range edit.}
@deftogether[(@defproc[(range-edit-from [e range-edit?]) exact-nonnegative-integer?]
              @defproc[(range-edit-to [e range-edit?]) exact-nonnegative-integer?]
              @defproc[(range-edit-ins [e range-edit?]) string?]
              @defproc[(range-edit-select [e range-edit?]) (or/c 'end 'start 'select)])]{
The fields of a range edit.}
@defproc[(multi-edit [len exact-nonnegative-integer?] [sel selection?]
                     [edits (listof (or/c range-edit? (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?) #f))])
         (values changes? selection?)]{
One change set and the selection after it, for a document of @racket[len] characters, from one edit per
range of @racket[sel], in the order of @racket[(selection-ranges sel)]. An edit that is @racket[#f]
leaves its range to move with the text. A list of three is a @racket[range-edit] with the select
@racket['end]. Raises @racket[exn:fail:contract] unless there is one edit per range.

Edits that overlap, such as a backspace from each of two near carets, are coalesced into one
replacement of their union, with the inserted texts joined in order. Edits that only touch stay apart.
The selection puts each replacement's caret, or selected text, at its place in the new document. A
range with no edit is mapped through the change set. The result is sorted and merged, so carets the
edit has brought together are one. The main range stays the main one wherever it ends up.}
@defproc[(multi-transaction [s editor-state?]
                            [f (-> sel-range? exact-nonnegative-integer? (or/c range-edit? (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?) #f))]
                            [#:effects effects (listof effect?) '()]
                            [#:annotations annotations (listof (cons/c annotation-type? any/c)) '()])
         transaction?]{
A transaction that makes one edit per range of the selection of @racket[s], as one change set, so one
undo step, and undo restores every range as it was. @racket[(f range index)] gives the edit of one
range, as for @racket[multi-edit]. The annotations are the given ones: add a user event, and a time for
grouping typing.}
@defproc[(multi-insert-transaction [s editor-state?] [what (or/c string? (listof string?))]
                                   [#:annotations annotations (listof (cons/c annotation-type? any/c)) '()])
         transaction?]{
Typing: every range replaced by @racket[what], or, when @racket[what] is a list with one string per
range, by its own string, as when pasting as many pieces as there are carets. Raises
@racket[exn:fail:contract] for any other list. The transaction has @racket[annotations], and the user event
@racket['typing] unless they have a user event of their own.}

@subsection{Every match}

@defproc[(text-find-all [t rope?] [query string?]
                        [#:case-sensitive? case-sensitive? any/c #t]
                        [#:whole-word? whole-word? any/c #f]
                        [#:within within (or/c (cons/c exact-nonnegative-integer? exact-nonnegative-integer?) #f) #f])
         (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]{
The matches of @racket[query] in @racket[t], from left to right and not overlapping, as @racket[(cons from
to)] in the offsets of the text. With a false @racket[case-sensitive?] it compares character by
character after @racket[char-foldcase], so offsets stay exact. With @racket[whole-word?] a match needs
a character that is not a letter, digit or underscore, or an edge of the text, on each side.
@racket[within] is a pair of offsets, and a match must lie inside it. An empty query has no matches.
Raises @racket[exn:fail:contract] when @racket[within] is not inside the text.}
@defproc[(selection-select-matches [t rope?] [query string?]
                                   [#:near near exact-nonnegative-integer? 0]
                                   [#:case-sensitive? case-sensitive? any/c #t]
                                   [#:whole-word? whole-word? any/c #f]
                                   [#:within within (or/c (cons/c exact-nonnegative-integer? exact-nonnegative-integer?) #f) #f])
         (or/c selection? #f)]{
A selection with a range on every match of @racket[query], or @racket[#f] when there is none, as for
Select All Matches in a find bar. The main range is the first match at or after @racket[near], or the
first one when there is none. The other arguments are those of @racket[text-find-all].}

@examples[#:eval ev
(define mt (string->rope "foo bar foo\nfoo"))
(text-find-all mt "foo")
(text-find-all mt "FOO" #:case-sensitive? #f #:within (cons 4 15))
(text-find-all (string->rope "a cat, concat") "cat" #:whole-word? #t)
(define sel (selection-select-matches mt "foo" #:near 5))
(selection-main-index sel)
(selection-strings mt sel)
(define-values (cs sel2)
  (multi-edit (rope-length mt) sel
              (for/list ([r (selection-ranges sel)]) (range-edit (sel-range-from r) (sel-range-to r) "qux"))))
(rope->string (changes-apply cs mt))
(selection-ranges sel2)
(selection-ranges (selection-update sel (lambda (r i) (caret (sel-range-to r)))))
(selection-count (selection-drop sel 0))
(selection-range-at sel 12)
(define ms0 (make-editor-state mt #:selection sel #:extensions (list (history-extension))))
(define ms1 (state-dispatch ms0 (multi-insert-transaction ms0 "-")))
(editor-state-string ms1)
(editor-state-string (state-dispatch ms1 (undo-transaction ms1)))
(define-values (cs3 sel3)
  (multi-edit 6 (make-selection (list (caret 3) (caret 4))) (list (list 1 3 "") (list 2 4 ""))))
(list (changes-replacements cs3) (selection-ranges sel3))]

@section[#:tag "search"]{Finding and replacing}
@declare-exporting[rally-text/main]

A search is a value that says what to look for. It keeps no place, so the same one can be asked of any text, and
two made alike are @racket[equal?]. A match is a pair of the positions where it starts and ends. Matches do not overlap,
and none is empty. A text is read in stretches and never made into one string.

@defproc[(text-search [query string?] [#:case? case? any/c #f] [#:whole-word? whole-word? any/c #f]
                      [#:regexp? regexp? any/c #f]) text-search?]{A search for @racket[query]. Letters match whatever
their case unless @racket[case?]. With @racket[whole-word?], neither end of a match may be inside a word, which is made of
letters, digits, marks and @litchar{_} of any script. With @racket[regexp?], @racket[query] is a pattern in the syntax of
@racket[pregexp], matched a line at a time: @litchar{^} and @litchar{$} are the ends of a line, and no match runs over a
line break. A plain query may hold line breaks. An empty query finds nothing.}
@deftogether[(@defproc[(text-search? [v any/c]) boolean?]
              @defproc[(text-search-query [search text-search?]) string?])]{Whether @racket[v] is a search, and what it
looks for.}
@defproc[(search-error [search text-search?]) (or/c #f string?)]{What is wrong with the pattern, to show to the person
who is typing it, or @racket[#f]. A search with an error finds nothing.}
@deftogether[(@defproc[(search-next [search text-search?] [text rope?] [pos exact-nonnegative-integer?])
                       (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]
              @defproc[(search-previous [search text-search?] [text rope?] [pos exact-nonnegative-integer?])
                       (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))])]{The first match that
starts at @racket[pos] or after it, and the last that ends at @racket[pos] or before it. Where there is none they go
round the end of the text, so the answer is @racket[#f] only when the text has no match.}
@deftogether[(@defproc[(search-matches [search text-search?] [text rope?] [#:from from exact-nonnegative-integer? 0]
                                       [#:to to exact-nonnegative-integer? (rope-length text)])
                       (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]
              @defproc[(search-count [search text-search?] [text rope?] [#:from from exact-nonnegative-integer? 0]
                                     [#:to to exact-nonnegative-integer? (rope-length text)])
                       exact-nonnegative-integer?])]{The matches between two positions, in order, and how many they are.
Counting up to the end of a match says which one it is.}
@defproc[(search-match? [search text-search?] [text rope?] [from exact-nonnegative-integer?]
                        [to exact-nonnegative-integer?]) boolean?]{Whether that range is a match, as a selection has to
be before it is replaced.}
@defproc[(search-replacements [search text-search?] [text rope?] [with string?] [#:from from exact-nonnegative-integer? 0]
                              [#:to to exact-nonnegative-integer? (rope-length text)])
         (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))]{The changes that put
@racket[with] in place of every match, for one @racket[make-transaction], and so for one undo. For a pattern,
@litchar{\1} in @racket[with] is what its first group matched, up to @litchar{\9}, @litchar{\0} is the whole match,
@litchar{\n} a line break, @litchar{\t} a tab and @litchar{\\} a backslash. For a plain query @racket[with] is put in as
it is.}

@examples[#:eval ev
(define fish (make-editor-state "One fish, two fish"))
(define a-search (text-search "FISH"))
(search-next a-search (editor-state-text fish) 5)
(list (search-count a-search (editor-state-text fish) #:to 18) (search-count a-search (editor-state-text fish)))
(define names (make-editor-state "Doe, Jo\nRoe, Al"))
(define swapped (search-replacements (text-search "(\\w+), (\\w+)" #:regexp? #t) (editor-state-text names) "\\2 \\1"))
(editor-state-string (apply-transaction names (make-transaction names #:changes swapped)))
(search-error (text-search "(" #:regexp? #t))]

@section[#:tag "edits"]{Edits and patches}
@defmodule[rally-text/edits]

An @deftech{edit} replaces the characters from @racket[start] to @racket[end] of an old text with
@racket[text]. A @deftech{patch} is a list of edits, sorted and without overlaps. Nothing here knows a
format: a format's library can return a patch from its editing operations, and an editor applies it as
one undo step. These edits work on strings and need no text from @racketmodname[rally-text/main].

This module is separate from @racketmodname[rally-text/main] on purpose.
@racket[map-position] is a common name that other libraries use for something else, so a module that
required both a library with that name and all of the main module would see two bindings. A program has these
names from @racketidfont{rally/text}; @racketidfont{rally/editor} leaves them out.

@defstruct*[edit ([start exact-nonnegative-integer?] [end exact-nonnegative-integer?] [text string?])
            #:transparent]{
An edit of the characters from @racket[start] to @racket[end] of the old text, which are replaced by
@racket[text]. An insertion has @racket[start] equal to @racket[end].}
@defproc[(normalize-edits [text string?] [edits (listof edit?)]) (listof edit?)]{
A patch from @racket[edits], which may be in any order. It sorts them by start and then by end, keeping
the order of edits that begin and end at the same place. It merges insertions at one point into a
single insertion with their texts joined in that order, and drops an edit that changes nothing, which is
one whose old characters in @racket[text] are already the new text. Raises @racket[exn:fail:contract] when two
edits overlap, or when one is not inside @racket[text].}
@defproc[(apply-edits [text string?] [edits (listof edit?)]) string?]{
The new string. @racket[edits] must be a patch: sorted, without overlap, with offsets into
@racket[text]. This is not checked, so give it a result of @racket[normalize-edits].}
@defproc[(map-position [edits (listof edit?)] [pos exact-nonnegative-integer?]
                       [bias (or/c 'after 'before) 'after]) exact-nonnegative-integer?]{
Where the position @racket[pos] of the old text lands in the new one, for a patch @racket[edits]. A
position before an edit stays, one after it moves by the difference in length. An insertion exactly at
@racket[pos] puts it after the new text with the bias @racket['after] and before it with
@racket['before]. A position inside a replaced range, or at either edge of it, goes after the new text with
@racket['after] and to its start with @racket['before]. Edits that touch count as one. This is what
@racket[changes-map-pos] gives for the same edits, but there the side is @racket['before] unless you say otherwise.}

@examples[#:eval ev
(define old "Hello world")
(define patch (normalize-edits old (list (edit 6 11 "there") (edit 0 0 ">") (edit 0 0 ">") (edit 2 3 "l"))))
patch
(apply-edits old patch)
(list (map-position patch 3) (map-position patch 0) (map-position patch 0 'before) (map-position patch 8))
(map-position (list (edit 2 4 "xyz")) 2 'before)
(map-position (list (edit 2 4 "xyz")) 4 'before)
(eval:error (normalize-edits old (list (edit 0 5 "a") (edit 3 8 "b"))))]
