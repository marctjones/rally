#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base racket/file rally/platform/earlier-copies))
@(define ev (make-base-eval '(require rally/platform/earlier-copies racket/file)))

@title[#:tag "earlier-copies"]{Earlier Copies of a File}
@defmodule[rally/platform/earlier-copies]

A program that saves by itself saves a mistake as readily as anything else, and Undo may end with the program. So it keeps copies of its file as it was
earlier, in a folder of its choice. Not all of them stay: of the last hour one for each minute, of the last day one for each hour, of the last 60 days one for
each day, and before that one for each month, always the newest of its time.

@examples[#:eval ev #:label #f
  (define home (make-temporary-directory))
  (define-values (notes copies) (values (build-path home "notes.txt") (build-path home "copies")))
  (define (save! what when)
    (display-to-file what notes #:exists 'truncate)
    (keep-earlier-copy! copies notes #:now when))
  (save! "first" 1000000)
  (save! "second" 1000060)
  (map (lambda (c) (file->string (earlier-copy-file c))) (earlier-copies copies))
  (delete-directory/files home)]

@defproc[(keep-earlier-copy! [folder path-string?] [file path-string?] [#:now now exact-nonnegative-integer? (current-seconds)]) void?]{Copies
@racket[file] into @racket[folder], which is made when it isn't there, and deletes the copies that need not stay. Call it when the file has been saved, as a document's
@tt{#:on-saved} does. The copies hold all that the file held, so what a person deletes from the file is still in them: say so where that matters, and delete the
folder with the file.}
@defproc[(earlier-copies [folder path-string?]) (listof earlier-copy?)]{The copies in @racket[folder], the newest first.}
@defstruct*[earlier-copy ([file path?] [time exact-nonnegative-integer?]) #:transparent]{One: where it is, and when it was made, in seconds as
@racket[current-seconds] counts them.}
