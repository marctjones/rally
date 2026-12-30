#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base rally/platform/search
                     rally/platform/tools/build-sqlite))
@(define ev (make-base-eval '(require rally/platform/search)))
@(define build-ev (make-base-eval '(require rally/platform/tools/build-sqlite)))
@;{ The examples need the bundled SQLite. Where it has not been built (an install
    without rally-search), they are shown without running. }
@(define have-sqlite?
   (with-handlers ([exn:fail? (λ (e) #f)])
     (ev '(sqlite-library-path))
     #t))
@(define-syntax-rule (sql-examples e ...)
   (if have-sqlite? (examples #:eval ev e ...) (racketblock e ...)))

@title[#:tag "search"]{Full-Text Search}
@defmodule[rally/platform/search]

Search needs a SQLite library. Rally does not install it, since most programs search nothing. The package @tt{rally-search}, which is in Rally's repository, brings it already built: for macOS, Linux with
glibc 2.28 or later, and Windows, each on Intel, AMD or ARM.

@commandline{raco pkg install --auto "https://github.com/marctjones/rally.git?path=rally-search"}

A program that is a package itself names that address among the @racketidfont{deps} of its @filepath{info.rkt}, beside Rally's. Update both together.

To build it yourself instead, for another kind of computer: this downloads SQLite's source from @tt{sqlite.org}, checks it and
compiles it, which takes a C compiler: on macOS @tt{xcode-select --install} installs one.

@commandline{racket -l- rally/platform/tools/build-sqlite}

@exec{raco distribute} takes the library along with a program. Without
the library this module still loads, and opening a connection raises an error that says how to get it. The other
services of this package do not need it. @secref["build-sqlite"] has the details.

One SQLite, with FTS5, on every operating system, so ranking, prefixes and diacritics behave the
same everywhere and a program keeps one schema and one query path. The library is built from the
official SQLite amalgamation by @racketmodname[rally/platform/tools/build-sqlite] and loaded by
path; the system's SQLite is never used, and a library without FTS5 is refused.

On top of it is a small database interface shaped like @tt{db/sqlite3}'s, so code moves over with
few changes: parameters are bound by position (@tt{?}), a one-statement SQL text is prepared once
per connection and kept, and transactions roll back on an exception.

@bold{Threads.} A connection belongs to one place. Racket threads of that place may share it: each
call holds the connection's lock (re-entrant, so a transaction's procedure can query), and a
transaction holds it throughout. A wait on a database that another connection has locked
(@racket[#:busy-timeout]) is the calling thread's alone: the place's other threads run meanwhile,
except those that want the same connection. Do such work on a thread of its own, not on the one that
draws the window, and keep write transactions short, or give readers their own connection in WAL
mode. So is the wait for a statement's own work, however long it takes. A break stops the statement; when it was one that writes,
the whole transaction around it is rolled back. A thread killed while it
holds the lock leaves the connection locked; stop such threads with their custodian, which also
closes the connection: a statement that runs is stopped, and the file is closed as soon as it has.

@section{The Library}

@defparam[current-sqlite-library path (or/c #f path-string?)]{
The SQLite library to load. @racket[#f], the default, means the file named by the
@tt{RALLY_SQLITE_LIB} environment variable if it is set, else the one
@racketmodname[rally/platform/tools/build-sqlite] built into the package's @tt{native/} folder, else one of the same name that
is installed among Racket's libraries. @exec{raco distribute} takes the last two along with a program.
When the library is missing, opening a connection raises @racket[exn:fail:unsupported] with a
message that says which package to install and how to build it.}

@defproc[(sqlite-library-path) path?]{The library that is loaded, loading it if needed.}

@defproc[(sqlite-library-version) string?]{The loaded library's SQLite version.
@sql-examples[(sqlite-library-version)]}

@section{Connections}

@defproc[(sqlite-open [where (or/c path-string? 'memory)]
                      [#:mode mode (or/c 'create 'read/write 'read-only) 'create]
                      [#:busy-timeout busy-timeout exact-nonnegative-integer? 5000])
         sqlite-connection?]{
Opens the database file @racket[where], or a private in-memory database for @racket['memory].
@racket['create] makes the file if it does not exist; @racket['read/write] needs it to exist;
@racket['read-only] refuses every write. When another connection holds a lock, a statement retries
for up to @racket[busy-timeout] milliseconds. The connection is closed when the current custodian
shuts down, or at exit.}

@defproc[(sqlite-close [c sqlite-connection?]) void?]{Closes @racket[c] and the statements it kept.
Closing a closed connection does nothing.}

@defproc[(sqlite-connection? [v any/c]) boolean?]{Recognizes connections.}
@defproc[(sqlite-connected? [c sqlite-connection?]) boolean?]{@racket[#t] until @racket[c] is closed.}

@section{Queries}

@defthing[sql-value/c flat-contract?]{
What a parameter may be and a column comes back as: an exact integer (64 bits), a real number
(stored as a double), a string, bytes (a blob), @racket[sql-null], or a boolean, stored as
@racket[1] or @racket[0].}

@deftogether[(@defthing[sql-null sql-null?]
              @defproc[(sql-null? [v any/c]) boolean?])]{
SQL's @tt{NULL}, distinct from @racket[#f].}

@deftogether[(@defproc[(sql-null->false [v any/c]) any/c]
              @defproc[(false->sql-null [v any/c]) any/c])]{
Turn @racket[sql-null] into @racket[#f] and back; other values pass through.
@sql-examples[(sql-null->false sql-null) (sql-null? (false->sql-null #f))]}

@defproc[(query-exec [c sqlite-connection?] [sql string?] [arg sql-value/c] ...) void?]{
Runs @racket[sql] with the @racket[arg]s as its parameters. Without parameters, @racket[sql] may
hold several statements, run in order.
@sql-examples[
  (define c (sqlite-open 'memory))
  (query-exec c "CREATE TABLE notes (title, words); CREATE INDEX by_title ON notes (title)")
  (query-exec c "INSERT INTO notes VALUES (?, ?)" "Plans" 120)]}

@defproc[(query-rows [c sqlite-connection?] [sql string?] [arg sql-value/c] ...) (listof vector?)]{
The rows of @racket[sql], each a vector of its columns.
@sql-examples[(query-rows c "SELECT title, words FROM notes")]}

@defproc[(query-row [c sqlite-connection?] [sql string?] [arg sql-value/c] ...) vector?]{
The one row of @racket[sql]; an error if there is none or more than one.}

@defproc[(query-maybe-row [c sqlite-connection?] [sql string?] [arg sql-value/c] ...) (or/c #f vector?)]{
The one row of @racket[sql], or @racket[#f] if there is none.
@sql-examples[(query-maybe-row c "SELECT * FROM notes WHERE title = ?" "Lists")]}

@defproc[(query-list [c sqlite-connection?] [sql string?] [arg sql-value/c] ...) list?]{
The values of a one-column query.
@sql-examples[(query-list c "SELECT title FROM notes")]}

@defproc[(query-value [c sqlite-connection?] [sql string?] [arg sql-value/c] ...) sql-value/c]{
The single value of a query of one row and one column.
@sql-examples[(query-value c "SELECT count(*) FROM notes")]}

@defproc[(query-maybe-value [c sqlite-connection?] [sql string?] [arg sql-value/c] ...) (or/c #f sql-value/c)]{
Like @racket[query-value], but @racket[#f] when there is no row.}

@defproc[(sqlite-last-insert-rowid [c sqlite-connection?]) exact-integer?]{
The rowid of the last row @racket[c] inserted.
@sql-examples[(sqlite-last-insert-rowid c)]}

@defproc[(sqlite-changes [c sqlite-connection?]) exact-nonnegative-integer?]{
How many rows the last @tt{INSERT}, @tt{UPDATE} or @tt{DELETE} on @racket[c] changed.}

@defproc[(call-with-sqlite-transaction [c sqlite-connection?] [proc (-> any)]
                                       [#:mode mode (or/c 'deferred 'immediate 'exclusive) 'deferred])
         any]{
Calls @racket[proc] in a transaction and commits when it returns, with its results. When
@racket[proc] raises an exception or escapes, everything it did is rolled back. Inside another
transaction this is a savepoint, rolled back alone. @racket[mode] is the @tt{BEGIN} kind of the
outermost transaction.
@sql-examples[
  (with-handlers ([exn:fail? exn-message])
    (call-with-sqlite-transaction c
      (λ ()
        (query-exec c "INSERT INTO notes VALUES ('Draft', 3)")
        (error 'save "disk full"))))
  (query-list c "SELECT title FROM notes")]}

@defstruct[(exn:fail:sqlite exn:fail) ([code exact-integer?]) #:transparent]{
Raised for an error SQLite reports; @racket[code] is its extended result code.}

@section{Full-Text Queries}

@defproc[(fts-query [text string?] [#:phrase? phrase? any/c #f] [#:prefix? prefix? any/c #t])
         (or/c #f string?)]{
The words a person typed, as an FTS5 query in which each word is a quoted string, so no word is
ever FTS syntax (@tt{AND}, @tt{NEAR}, column filters, @tt{*}). With @racket[prefix?], the last word
matches as a prefix, as a person typing expects; with @racket[phrase?], the words match as one
phrase, in order. @racket[#f] when @racket[text] has no words.

Use it with an FTS5 table that folds diacritics, @tt{tokenize = 'unicode61 remove_diacritics 2'},
and rank with @tt{bm25}:
@sql-examples[
  (fts-query "café NEAR")
  (fts-query "red fox" #:phrase? #t #:prefix? #f)
  (query-exec c "CREATE VIRTUAL TABLE fts USING fts5(title, body, tokenize = 'unicode61 remove_diacritics 2')")
  (query-exec c "INSERT INTO fts VALUES (?, ?)" "Café" "Coffee at the café on Rue Cler")
  (query-rows c "SELECT title, snippet(fts, 1, '[', ']', '…', 6) FROM fts WHERE fts MATCH ? ORDER BY bm25(fts)"
              (fts-query "cafe ru"))]}

@section[#:tag "build-sqlite"]{Building the Library}
@defmodule[rally/platform/tools/build-sqlite]

Builds the bundled SQLite: the official amalgamation, checked against a pinned SHA-256, compiled
with FTS5 into the package's @tt{native/} folder:

@commandline{racket -l- rally/platform/tools/build-sqlite}

It downloads the amalgamation from @tt{sqlite.org} with @tt{curl}, or takes a folder holding
@tt{sqlite3.c} with @tt{--source}; @tt{--dest} puts the library elsewhere and @tt{--cc} names the C
compiler. It uses @tt{cc} on Linux and macOS, and on Windows @tt{cl} when it is on @tt{PATH}, else
@tt{gcc}.

@defproc[(build-sqlite [#:source source (or/c #f path-string?) #f]
                       [#:dest dest path-string? @#,elem{the package's @tt{native/} folder}]
                       [#:compiler compiler (or/c #f path-string?) #f])
         path?]{
Builds the library and returns its path, after checking that it loads and has FTS5.}

@defproc[(sqlite-version) string?]{The SQLite version the tool builds.
@examples[#:eval build-ev (sqlite-version)]}

@defproc[(sqlite-source-sha256) string?]{The SHA-256 that @tt{sqlite3.c} must have.
@examples[#:eval build-ev (sqlite-source-sha256)]}
