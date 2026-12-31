#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base (only-in json write-json read-json) rally rally/documents rally/text rally/work rally/scripts rally/platform/earlier-copies))
@(define ev (make-base-eval '(require rally/work rally)))

@title[#:tag "work"]{Undo for a program's data}
@defmodule[rally/work]

A @deftech{work} is what a program is about, as one immutable value, together with the steps that led to it. Undo, a list of who did what, and taking back
any one step follow from it. It knows no window and no file, and a program that uses nothing else of this chapter can use it.

@examples[#:eval ev #:label #f
  (define state (signal (work (hash 'title "Lease" 'open? #t))))
  (define (change! label f) (signal-update! state (lambda (w) (work-change w label f))))
  (change! "Close" (lambda (v) (hash-set v 'open? #f)))
  (change! "Rename" (lambda (v) (hash-set v 'title "Old lease")))
  (work-value (signal-peek state))
  (define close (cadr (work-steps (signal-peek state))))
  (work-step-label close)
  (signal-update! state (lambda (w) (work-take-back w (work-step-id close))))
  (work-value (signal-peek state))]

The window shows @racket[work-value] of the signal, as with any other, and has @racket[(work-undo-action state)] and @racket[(work-redo-action state)] in its menu.

@section[#:style 'unnumbered]{The value and its changes}

@defproc[(work [value any/c]
               [#:undo-wants undo-wants (-> any/c any/c) (lambda (author) #t)]
               [#:check check (or/c #f (-> any/c (or/c #f string?))) #f]
               [#:limit limit (or/c exact-positive-integer? #f) 10000]) work?]{A work with no steps yet.

Undo takes back the last step of an author for whom @racket[undo-wants] gives a true value: at first everyone's. Where several people or programs share the
data, @racket[(lambda (author) (eq? author 'person))] limits it to what the person did here. Every step is kept and listed either way, and @racket[work-take-back] takes back any.

@racket[check] is asked about each value that an Undo, a Redo or @racket[work-take-back] would give. A string says why it can't be, such as a name that two things would then have,
and the step stays. @racket[limit] is how many steps are kept, @racket[#f] for all.}
@defproc[(work? [v any/c]) boolean?]{Recognizes a work.}
@defproc[(work-value [work work?]) any/c]{The value.}
@defproc[(work-change [work work?] [label string?] [change (-> any/c any/c)]
                      [#:author author any/c (current-author)] [#:group group any/c #f]) work?]{The work with the value that @racket[change] makes of the old one, and one more
step. @racket[label] is what a person reads in the list. Where nothing changed there is no step.

What changed is found by comparing the two values: in immutable hashes key by key, also in hashes within them; in a list by position, as one stretch; in anything else as a whole. So
two steps that set different keys can be taken back in any order, and two that changed one struct only one after the other. Keep in hashes what
people change apart from each other.

Changes in a row with one @racket[group] and one author are one step, as the letters typed in a field are, until something else is changed or @racket[work-pause] is called.}
@defproc[(work-pause [work work?]) work?]{The next change is a step of its own, whatever its group: for when a field loses the keyboard.}
@defproc[(work-restart [work work?] [value any/c] [#:steps steps any/c #f] [#:data->value data->value (or/c #f (-> any/c any/c)) #f]) work?]{Another value altogether, as when a file was
opened, with the same @racket[undo-wants], @racket[check] and @racket[limit]. It has no steps, or those in @racket[steps], which @racket[work->steps-data] gave.}

@section[#:style 'unnumbered]{Going back}

@deftogether[(@defproc[(work-undo [work work?]) work?]{}
              @defproc[(work-redo [work work?]) work?]{})]{The work without its last step, or with that again. Where there is none, or it can't be done, it is the same work, so
@racket[(signal-update! state work-undo)] is always safe.}
@defproc[(work-take-back [work work?] [id exact-nonnegative-integer?] [#:dependents dependents (or/c 'refuse 'with) 'refuse]) work?]{The work without one step,
whoever made it and whatever came later. When later steps were built on it, it is refused, which gives the same work, or with @racket['with] these go too.}
@deftogether[(@defproc[(work-undo-off [work work?]) (or/c #f off-because?)]{}
              @defproc[(work-redo-off [work work?]) (or/c #f off-because?)]{}
              @defproc[(work-take-back-off [work work?] [id exact-nonnegative-integer?] [#:dependents dependents (or/c 'refuse 'with) 'refuse]) (or/c #f off-because?)]{})]{Why
the step back can't be made, such as that a later step was built on it, which is named, or what @racket[check] said; @racket[#f] when it can.}
@deftogether[(@defproc[(work-undo-action [state signal?] [#:move move (-> (-> work? work?) any) (lambda (f) (signal-update! state f))]) action?]{}
              @defproc[(work-redo-action [state signal?] [#:move move (-> (-> work? work?) any) (lambda (f) (signal-update! state f))]) action?]{})]{Undo and Redo for a menu bar or a button,
with their usual keys, for the work in @racket[state]. They say why they are off. A program that writes each change to a store gives @racket[move], which is called with the
function from the old work to the new.}
@defproc[(work-steps [work work?]) (listof work-step?)]{The steps that led to the value, the newest first. One that was taken back is not among them.}
@defstruct*[work-step ([id exact-nonnegative-integer?] [label string?] [author any/c] [time real?]) #:transparent]{One: its number, for @racket[work-take-back]; its label; who made it; and
when, in seconds.}
@defproc[(work-history [work work?]) history?]{The steps as @racketmodname[rally/text] has them, for a view that shows a history.}
@defproc[(work-differences [old any/c] [new any/c]) (listof (cons/c (or/c 'add 'remove 'change) list?))]{What differs between two values, for a program that writes only that to a store of its
own: @racket[(list 'add _path _new)], @racket[(list 'remove _path _old)] or @racket[(list 'change _path _old _new)], where a path is a list of keys. It serves an Undo as well as a change.

@examples[#:eval ev #:label #f
  (work-differences (hash 'a 1 'b (hash 'c 2)) (hash 'b (hash 'c 3) 'd 4))]}

@section[#:tag "work-file" #:style 'unnumbered]{The steps in a file}

A program writes @racket[work-value] to its file, and then Undo ends with the program. It can keep the steps there too. @bold{Then whoever gets the file can read what was
deleted or changed since, by whom and when}, so do that only for a file that stays with the people who worked on it, say so in the program, and offer a copy
without the steps:

@racketblock[
(code:comment "in #:write")
(write-json (hash 'matters (matters->json (work-value w)) 'steps (work->steps-data w)) out)
(code:comment "in #:read, with the hash read from the file")
(work-restart (work (hash)) (json->matters (hash-ref file 'matters)) #:steps (hash-ref file 'steps '()))
(code:comment "Save a Copy Without History")
(document-save-copy! document #:content work-forget-steps)]

The other way to go back further than the program's start is @racketmodname[rally/platform/earlier-copies #:indirect], which leaves the file as it is.

@defproc[(work->steps-data [work work?] [#:value->data value->data (or/c #f (-> any/c any/c)) #f]) list?]{The steps as strings, numbers, booleans and lists, which @racket[write-json] and
@racket[write] both take. The value itself is not in it, but what each step changed is, and which commands made it with what they were given (@racketmodname[rally/scripts]). What was taken back is left out.

Strings, numbers, booleans, symbols, lists and immutable hashes have a form of their own. For anything else, such as a struct, @racket[value->data] gives something made of these, and
@racket[work-restart] is given the @racket[_data->value] that turns it back. Without it such a value is an error.}
@defproc[(work-forget-steps [work work?]) work?]{The work with its value and no steps.}

Steps that don't lead to the value given to @racket[work-restart], because the file was damaged or another program changed it, are left out, and the logger @racketidfont{rally-work} says so. The value stands.
