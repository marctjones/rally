#lang scribble/manual
@(require (for-label racket/base))
@title[#:style '(toc)]{Rally Platform: Services Without a GUI}
@author["marctjones"]

The @tt{rally-platform} package holds the operating-system services a program needs beside its
windows: the trash, the file manager, opening files, watching folders, full-text search, processes,
standard paths, files that survive a power cut, copies of unsaved work, credentials, spelling, numbers, dates and plurals as the person writes them, and whether a newer version of the program is out. It needs only @racketmodname[racket/base] and the FFI, so
a program without a GUI can install it alone. Search also needs a SQLite library, which comes with it, built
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
@include-section["paper.scrbl"]
@include-section["credentials.scrbl"]
@include-section["spelling.scrbl"]
@include-section["locale.scrbl"]
@include-section["updates.scrbl"]
