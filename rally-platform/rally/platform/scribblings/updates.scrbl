#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base rally/platform/updates (only-in rally/platform/files open-url)))
@(define ev (make-base-eval '(require rally/platform/updates)))

@title[#:tag "updates"]{Updates}
@defmodule[rally/platform/updates]

Whether a newer version of a program is out. The publisher keeps a small JSON file on the web and changes it with each
version. The program asks for it when it wants to, and shows the page where the new version is. Nothing here asks by itself, and
nothing downloads or installs a version.

@verbatim|{{"version": "1.2", "page": "https://example.org/tasks", "notes": "Lists can be printed."}}|

Asking says to the server what any request does, the person's network address. Let a program say that it asks, and have a
setting that turns it off.

@defproc[(newer-release [current version-number?] [address string?] [#:timeout timeout (>/c 0) 20]) (or/c #f release?)]{
The release that the file at @racket[address] tells of when it is newer than @racket[current], else @racket[#f]. It waits for the
network, so call it on a thread of its own. It raises @racket[exn:fail] when no answer that can be read comes within
@racket[timeout] seconds, as with no network. The address starts with @tt{https://}, and the server's certificate is checked.

@racketblock[
(thread
 (lambda ()
   (define new (with-handlers ([exn:fail? (lambda (_) #f)])
                 (newer-release "1.1" "https://example.org/tasks/release.json")))
   (when new (open-url (release-page new)))))]}

@defstruct*[release ([version version-number?] [page string?] [notes string?]) #:transparent]{What the file says: the version, the
page to get it from, an @tt{https} address, and a few words on what is new, @racket[""] when it has none.}

@defproc[(read-release [in input-port?]) release?]{Reads such a file, and raises @racket[exn:fail] for any other.}

@defproc[(version-number? [v any/c]) boolean?]{Recognizes numbers with dots between them.}
@defproc[(version<? [a version-number?] [b version-number?]) boolean?]{Whether @racket[a] is older than @racket[b].
@examples[#:eval ev (version<? "1.9" "1.10") (version<? "1.0" "1")]}
