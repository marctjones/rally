#lang scribble/manual
@(require (for-label racket/base racket/contract/base racket/file rally/platform/disk))

@title[#:tag "disk"]{Whole Files}
@defmodule[rally/platform/disk]
@margin-note{Everything here may still change before the first stable release.}

Files that are whole after a power cut. @racket[call-with-atomic-output-file] writes a file under another name and renames it, so a
program that ends in between does no harm. When the power fails, though, the new name may have reached the disk and the content not:
then the file is empty, and what it held before is gone. Here the disk is asked to keep the content first.

Asking takes milliseconds. A thread of the system's waits for the disk, and Racket's other threads go on.

@defproc[(write-whole-file! [path path?] [proc (-> output-port? any)]) void?]{All that @racket[proc] writes to the port becomes
the file, or, when it raises, none of it.}

@defproc[(put-in-place! [from path?] [to path?]) void?]{Gives the file @racket[from], which has been written and closed, the name
@racket[to], in place of the file that had it. Both are in one folder.}

@defproc[(flush-to-disk! [path path?]) void?]{Returns once the disk has what was written to the file, or the names in the folder. Raises
@racket[exn:fail:filesystem] when it does not take a file. A folder is flushed where the system can: on Windows it cannot.

On macOS this is @tt{F_FULLFSYNC}, or @tt{fsync} on a volume that has no such thing; on Linux @tt{fsync}; on Windows
@tt{FlushFileBuffers}.}

@defparam[current-disk-flush flush (-> path? any)]{What is called to flush a file or a folder. A test puts a procedure of its own
in its place, to see when that happens.}
