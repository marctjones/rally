#lang scribble/manual
@(require "stable-names.rkt" (for-label racket/base rally rally/draw rally/test rally/element))

@title[#:tag "stable-names"]{Stable names}

Rally is a beta, and most of it may still change. The names on this page don't: they are the ones that nearly every program uses, and they are promised.

@bold{The promise.} A program that uses only stable names, in the way this manual describes, keeps working with every later version. That covers the
name, the module that gives it, its arguments, the options listed here and what it does. A stable name may accept more later, or get more options, and its faults are corrected.

@bold{What it leaves out.} How a control looks, the words of an error message, how fast something is, and options that are not listed here. An option may work today without being listed.

@bold{Taking a name back.} It happens only when Rally's owner decides so, for that name. The old way then works for at least a year, and says while the program is compiled what
to write instead. A fault in security is the one exception: if it can't be corrected otherwise, the name may go at once, and the list of changes says so first.

@bold{New stable names.} A name can become stable once it has been in a release for a month and two programs use it.

Every other name in this manual may still change. When one does, @filepath{docs/MIGRATION.md} says what to write instead. In the sections of the manual, a note
at the side says which of the names there are stable.

@section[#:tag "stable-names-list"]{The names}

Each element takes these options too: @stable-options-of-all[].

@stable-names-by-area[]
