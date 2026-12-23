#lang scribble/manual
@(require "../../scribblings/constructor-entry.rkt"
          (for-label racket/base racket/contract/base rally rally/draw rally/editor rally/element rally/test rally/rally-kit/main))

@title{A console}
@declare-exporting[rally/rally-kit/main]

What a program prints and what a person types to it, in one text: an interactions window, a shell or a log. What it shows is a
@deftech{transcript}. The program makes the transcript and keeps it, so it can be printed to before the console is on screen
and while it is not, and two consoles of one transcript show the same.

@racketblock[
(define talk
  (make-transcript #:on-enter (lambda (s) (send-to-the-program s))))
(open-window (console talk))
(parameterize ([current-output-port (transcript-output talk)]
               [current-error-port (transcript-error-output talk)])
  (thread run-the-program))]

Running the program is not the console's business. @filepath{demo/apps/racket-console.rkt} evaluates Racket in a process of its
own, shows pictures as results, and can stop a program that prints without end.

@constructor-entry[(rally/rally-kit/console console) ([transcript transcript?]) element?]{Shows a @tech{transcript}. It is a
@racket[text-view] and takes the keywords of one, such as @racket[#:completions], but for @racket[#:on-change] and
@racket[#:read-only?].

Return enters what is typed, and Shift with Return starts another line. Up and Down go through what was entered before, once
they have come to the first or the last line of what is typed. What is above the prompt can be selected and copied, and does
not change: what is typed there goes to the end, and Return there only goes back to it. Undo takes back edits of what is being
typed, and nothing that was entered.

While the end of the text is in view, it stays in view as more is printed. A person who has scrolled back keeps their place.}

@defproc[(make-transcript [#:prompt prompt (or/c #f string?) "> "]
                          [#:on-enter on-enter (or/c #f (-> string? any)) #f]
                          [#:complete? complete? (-> string? any/c) (lambda (s) #t)]
                          [#:history history (listof string?) '()]
                          [#:limit limit exact-positive-integer? 5000]
                          [#:show show (-> any/c (or/c #f string? inline-image? inline-view?)) value-content])
         transcript?]{A transcript with nothing in it but its prompt. The prompt is not empty and has no line break. With
@racket[#f] for a prompt it is a log, which takes no input.

@racket[on-enter] gets each string that is entered, without a line break at its end. When it is @racket[#f], what is entered is
read from @racket[transcript-input]. @racket[complete?] is asked when Return is pressed: when it says @racket[#f], Return starts
another line, as it should inside an open parenthesis. @racket[history] is what was entered before, the newest first.

@racket[limit] is how many lines are kept above the prompt; older ones are dropped. They are dropped too when there are more
than 200 times as many characters. @racket[show] says how @racket[transcript-value!] shows a value. For picts, which the kit
does not know of:

@racketblock[
(make-transcript
 #:show (lambda (v) (if (pict? v) (inline-pict v #:key (gensym)) (value-content v))))]}
@defproc[(transcript? [v any/c]) boolean?]{Whether @racket[v] is a transcript.}

@section{Printing}
@declare-exporting[rally/rally-kit/main]

All of these may be used from any thread. They do not wait: what they print is gathered, and shown as one change when the
interface's thread comes to it. A program that prints faster than that loses only lines that the limit would drop.

@deftogether[(@defproc[(transcript-output [t transcript?]) output-port?]
              @defproc[(transcript-error-output [t transcript?]) output-port?])]{Ports that print above the prompt, the second in
the theme's colour for errors. The bytes are UTF-8. @racket[write-special] shows a value among the text, as the transcript's
@racket[#:show] has it.}
@defproc[(transcript-value! [t transcript?] [v any/c] [#:style style (or/c #f symbol? text-style?) #f]) void?]{Shows a value, as
the transcript's @racket[#:show] has it, on lines of its own. @racket[#:show] is called on the thread that calls this.}
@defproc[(transcript-add! [t transcript?] [content (or/c string? inline-image? inline-view?)]
                          [#:style style (or/c #f symbol? text-style?) #f]
                          [#:text text string? "\uFFFC"]) void?]{Adds text, a picture or an element where the output has got to.
@racket[text] is what stands for a picture or an element when the text is copied; it is not empty and has no line break. Each
@racket[inline-view] in a transcript needs a key of its own, as in any text view.}
@defproc[(transcript-clear! [t transcript?]) void?]{Drops all that is above the prompt. What is being typed stays.}
@defproc[(value-content [v any/c]) (or/c #f string? inline-image? inline-view?)]{How a transcript shows a value unless it is told
otherwise: a @racket[picture?] as an image, void not at all, and anything else as @racket[print] has it.}

@section{What was entered}
@declare-exporting[rally/rally-kit/main]

@defproc[(transcript-input [t transcript?]) input-port?]{A port that gives what is entered, each with a line break after it, when
the transcript has no @racket[#:on-enter]. A thread that evaluates can @racket[read] expressions from it, and what it evaluates
can call @racket[read-line].}
@defproc[(transcript-enter! [t transcript?] [s string?]) any]{Enters @racket[s] as if it had been typed, for a command such as Run
Selection. What is being typed stays as it is. It is for the interface's thread, as are the two below.}
@defproc[(transcript-history [t transcript?]) signal?]{A signal of the strings that were entered, the newest first, at most 1000.
Blank ones are left out, and one that is the same as the last. To have them back at the next start, keep its value in a
@racket[setting] and give that as @racket[#:history].}
@defproc[(transcript-text [t transcript?]) string?]{All of the text, prompts and what is being typed included.}
