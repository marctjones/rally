#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base rally/platform/spelling))
@(define ev (make-base-eval '(require rally/platform/spelling)))

@title[#:tag "spelling"]{Spelling}
@defmodule[rally/platform/spelling]

The misspelled words of a text, with suggestions, from the system's own checker, so the words a user
taught it in other applications count here too.

@tabular[#:sep @hspace[2] #:style 'boxed
  (list (list @bold{macOS} @bold{Windows} @bold{Linux})
        (list "NSSpellChecker (AppKit, no running application needed)"
              "Spell Checking API, ISpellChecker (Windows 8 and later)"
              "Enchant 2 over Hunspell dictionaries"))]

Languages are BCP 47 tags with a hyphen, such as @racket["en-US"]; @racket[#f] means the user's
own. On macOS @racket[#f] finds out the language of each text, and takes the user's own where it cannot tell, as for a word or two.
Positions are string positions in the text checked, whatever units the system counts in.

@deftogether[(@defproc[(misspelling [start exact-nonnegative-integer?] [end exact-nonnegative-integer?]
                                    [suggestions (listof string?)] [#:kind kind (or/c 'misspelled 'repeated) 'misspelled])
                       misspelling?]
              @defproc[(misspelling? [v any/c]) boolean?]
              @defproc[(misspelling-start [m misspelling?]) exact-nonnegative-integer?]
              @defproc[(misspelling-end [m misspelling?]) exact-nonnegative-integer?]
              @defproc[(misspelling-suggestions [m misspelling?]) (listof string?)]
              @defproc[(misspelling-kind [m misspelling?]) (or/c 'misspelled 'repeated)])]{
What is wrong with the text from @racket[start] up to @racket[end]. A @racket['misspelled] word has
suggestions, replacements with the best first, and may have none. A @racket['repeated] word is the
word before it once more, as in ``the the'': it is to be taken out, and has no suggestions.}

@defproc[(check-spelling [text string?] [#:language language (or/c #f string?) #f] [#:suggestions? suggestions? any/c #t])
         (listof misspelling?)]{
The misspelled and the repeated words of @racket[text], in order. A word counts as repeated when
only spaces are between it and the same word, in upper or lower case.

Words are split in the same way on every system, at the word boundaries of Unicode (UAX #29). An
apostrophe inside a word, @litchar{'} or @litchar{’}, belongs to it, and a hyphen parts two words.
A word with a digit, a full stop or an underscore in it, such as @litchar{example.com}, is not
checked, and neither are scripts that put no spaces between words, such as Chinese and Thai. Raises @racket[exn:fail:unsupported] when the system has no dictionary for
@racket[language]. With @racket[#f], macOS finds out the language of each text, and uses the user's first preferred language where it cannot tell.

With @racket[#f] for @racket[suggestions?] no word has any, and on macOS, where they take nearly all of the time of a check, it is many times as fast. Mark the words of
a text that way, and ask again with the suggestions for the one word that a person opens a menu on (rally #518).
@examples[#:eval ev
  (parameterize ([current-spelling-backend
                  (make-test-spelling-backend '("I" "saw" "the" "cat"))])
    (check-spelling "I saw teh cat cat"))]}

@defproc[(spelling-languages) (listof string?)]{The languages the system has dictionaries for, sorted.}

@defproc[(learn-word! [word string?] [#:language language (or/c #f string?) #f]) void?]{
Adds @racket[word] to the user's own dictionary, which the system keeps for every application. On
macOS the dictionary is the same for every language.}

@defproc[(forget-word! [word string?] [#:language language (or/c #f string?) #f]) void?]{
Takes @racket[word] out of the user's own dictionary. Windows 10 or later.
@examples[#:eval ev
  (parameterize ([current-spelling-backend (make-test-spelling-backend '("cat"))])
    (learn-word! "Rackmac")
    (define before (check-spelling "Rackmac cat"))
    (forget-word! "Rackmac")
    (list before (check-spelling "Rackmac cat")))]}

@section{Spelling Backends}

@defproc[(spelling-backend? [v any/c]) boolean?]{Recognizes a backend.}

@defproc[(make-spelling-backend [#:name name symbol?]
                                [#:check check (or/c (-> string? (or/c #f string?) boolean? (listof misspelling?))
                                                     (-> string? (or/c #f string?) (listof misspelling?)))]
                                [#:languages languages (-> (listof string?))]
                                [#:learn! learn (-> string? (or/c #f string?) any)]
                                [#:forget! forget (-> string? (or/c #f string?) any)])
         spelling-backend?]{
A backend from its procedures. @racket[check] receives the text and the language, @racket[#f]
for the user's own, and returns misspellings in string positions. One that takes a third argument is told whether suggestions are
wanted, and may leave them out and be quicker when they are not; those of any other are dropped then.}

@defproc[(spelling-backend-name [b spelling-backend?]) symbol?]{
The backend's name: @racket['macos], @racket['windows], @racket['unix] or @racket['test].}

@defparam[current-spelling-backend backend (or/c #f spelling-backend?)]{
The backend the service uses; @racket[#f] means @racket[(system-spelling-backend)].}

@defproc[(system-spelling-backend) spelling-backend?]{
The backend for the running system, made once. On Linux, raises @racket[exn:fail:unsupported] if
Enchant 2 is not installed.}

@defproc[(make-test-spelling-backend [words (listof string?)]
                                     [#:languages languages (listof string?) '("en-US")])
         spelling-backend?]{
A backend that knows exactly @racket[words], without regard to case, whatever the language. Its
suggestions are the known words within two edits, nearest first. @racket[learn-word!] and
@racket[forget-word!] change its list.}
