#lang scribble/manual
@(require "../../scribblings/version.rkt" (for-label racket/base))
@title[#:style '(toc) #:version rally-version]{Rally Platform: Services Without a GUI}
@author["marctjones"]

The @tt{rally/platform} modules, which come with the @tt{rally} package, hold the operating-system services a program needs beside its
windows: the trash, the file manager, opening files, watching folders, full-text search, processes,
standard paths, files that survive a power cut, copies of unsaved work, credentials, spelling, numbers, dates and plurals as the person writes them, and whether a newer version of the program is out. They need only @racketmodname[racket/base] and the FFI, so
a program without a GUI loads nothing that draws. Search also needs a SQLite library, which comes with them, built
(@secref["search"]).

Each service is one contracted interface with a backend per operating system (macOS, Windows, and
Linux or another Unix that follows the freedesktop.org conventions), chosen once on first use, and a
test backend that records calls and answers as told. A parameter such as
@racket[current-files-backend] selects the backend; @racket[#f], the default, means the system's.

@table-of-contents[]

@include-section["files.scrbl"]
@include-section["search.scrbl"]
@include-section["processes.scrbl"]
@include-section["paths.scrbl"]
@include-section["disk.scrbl"]
@include-section["recovery.scrbl"]
@include-section["earlier-copies.scrbl"]
@include-section["paper.scrbl"]
@include-section["credentials.scrbl"]
@include-section["spelling.scrbl"]
@include-section["locale.scrbl"]
@include-section["updates.scrbl"]
