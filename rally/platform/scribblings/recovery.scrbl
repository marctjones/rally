#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base racket/file rally/platform/paths rally/platform/recovery))
@(define ev (make-base-eval '(require rally/platform/paths rally/platform/recovery racket/file)))

@title[#:tag "recovery"]{Copies of Unsaved Work}
@defmodule[rally/platform/recovery]
@margin-note{Everything here may still change before the first stable release.}

A program that edits files keeps a copy of what is not saved yet, and finds it again when it ended without saving. This needs no
window. A program that uses @tt{rally}'s @tt{document} has it already.

Each copy is in a folder of its own, a @deftech{slot}, in @filepath{Recovery} in the program's data folder (@racket[app-dirs-data]). The process
that keeps the copy holds a lock there. The system lets go of the lock when the process ends, however it ends, so a copy whose lock
is free was left behind. One document may have several slots, to keep more than its last copy.

While this program holds the slot nothing is found. Releasing it stands for the program's end:

@examples[#:eval ev #:label #f
  (define home (make-temporary-directory))
  (current-paths-backend (make-test-paths-backend home))
  (define s (take-slot "Notes"))
  (slot-write! s #:extension #".txt" #:path #f #:stamp #f
               (lambda (file) (display-to-file "not saved yet" file)))
  (recoveries "Notes")
  (slot-release! s)
  (define left (recoveries "Notes"))
  (map (lambda (r) (file->string (recovery-file r))) left)
  (for-each recovery-discard! left)
  (recoveries "Notes")
  (delete-directory/files home)]

@section{Keeping a Copy}

@defproc[(take-slot [application app-name?]) slot?]{A new slot of this process's, with no copy yet. It is held until it is released or deleted, or
the custodian it was taken under is shut down.}
@defproc[(slot? [v any/c]) boolean?]{Recognizes a slot.}
@defproc[(slot-write! [slot slot?] [#:extension extension bytes?] [#:path path (or/c #f path?)] [#:stamp stamp any/c]
                      [write! (-> path? any)]) void?]{Keeps a copy in the slot, in place of the one there. @racket[write!] is given a path and
writes the copy there; the last copy stays until this one is whole and on the disk. @racket[extension] is the file's, such as
@racket[#".txt"], or @racket[#""]. @racket[path] is the document's own file, or @racket[#f] when it has none. @racket[stamp] is anything that
@racket[write] writes and @racket[read] reads again, such as the time and size of that file when it was opened.}
@defproc[(slot-moved! [slot slot?] [#:path path (or/c #f path?)] [#:stamp stamp any/c]) void?]{The copy in the slot, where there is one, is from
now on one of the file at @racket[path], which had another name before. It stays where it is.}
@defproc[(slot-delete! [slot slot?]) void?]{Deletes the copy and gives up the slot: the work is saved, or given up.}
@defproc[(slot-release! [slot slot?]) void?]{Gives up the slot and leaves the copy for another to find.}

@section{Finding What Was Left}

@defproc[(recoveries [application app-name?]) (listof recovery?)]{The copies that no running process holds, the newest first. A folder with no
whole copy is deleted once it is a day old.}
@defproc[(recovery? [v any/c]) boolean?]{Recognizes one.}
@deftogether[(@defproc[(recovery-file [recovery recovery?]) path?]{}
              @defproc[(recovery-path [recovery recovery?]) (or/c #f path?)]{}
              @defproc[(recovery-stamp [recovery recovery?]) any/c]{}
              @defproc[(recovery-time [recovery recovery?]) exact-integer?]{})]{The copy itself; the document's own file and the stamp that
@racket[slot-write!] was given; and when the copy was made, in seconds. Where a power cut took the note of whose copy it is, the path and the stamp
are @racket[#f].}
@defproc[(recovery-slot [recovery recovery?]) (or/c #f slot?)]{The slot with the copy, now this process's, to go on with it. @racket[#f] when another
process took it or it is gone.}
@defproc[(recovery-discard! [recovery recovery?]) void?]{Deletes the copy, unless another process took it.}
@(close-eval ev)
