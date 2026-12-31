# The language for interfaces

Status: released in 0.53 (#597). Tested on Linux, macOS and Windows in both notations. It is new, so its names may still change. It is ordinary Racket underneath: a program in it and one in plain
Racket with `rally` make the same elements and can require each other. Rally itself is not written in it.

It has two notations over one core, `#lang rally` in s-expressions and `#lang rally/rhombus` in Rhombus's. The same program in both:

```racket
#lang rally
;; What a loan costs each month
(state amount "10000")
(state years 5)
(state fixed? #t)
(derived sum (string->number (string-trim amount)))
(define (monthly sum years rate)
  (define r (/ rate 1200.0))
  (/ (* sum r) (- 1 (expt (+ 1 r) (* -12 years)))))

(window "Loan" #:width 360 #:height 260
  (column #:padding 12 #:gap 8
    (text-field amount #:name "Amount")
    (text (format "Years: ~a" (inexact->exact (round years))))
    (slider #:value years #:min 1 #:max 30 #:step 1 #:name "Years")
    (checkbox "Fixed rate" #:checked? fixed?)
    (text (if sum
              (format "~a a month" (round (monthly sum years (if fixed? 5 4))))
              "Type a number"))
    (button "Clear" #:enabled? (not (string=? amount "")) #:action (lambda () (set! amount "")))))
```

```
#lang rally/rhombus
// What a loan costs each month: the program of loan.rkt in Rhombus's notation

state amount = "10000"
state years = 5
state fixed = #true
derived sum = String.maybe_to_number(amount.trim())

fun monthly(sum, years, rate):
  let r = rate / 1200.0
  sum * r / (1 - (1 + r) ** (-12 * years))

window "Loan":
  ~width: 360
  ~height: 260
  column:
    ~padding: 12
    ~gap: 8
    text_field(amount, ~name: "Amount")
    text("Years: " +& math.exact(math.round(years)))
    slider(~value: years, ~min: 1, ~max: 30, ~step: 1, ~name: "Years")
    checkbox("Fixed rate", ~checked: fixed)
    text(if sum | math.round(monthly(sum, years, if fixed | 5 | 4)) +& " a month" | "Type a number")
    button("Clear", ~enabled: amount != "", ~action: fun (): amount := "")
```

## 1. What it is for

A program in plain Rally says twice what it means: `amount` is a signal, so a text about it is `(signal-map (lambda (a) ...) amount)`, and a field that shows it
needs an `#:on-change` that writes it back. In the language a program keeps **state** and describes what is shown **as a function of it**. The rest is done for it:

- An argument of a control follows the state that it reads.
- A control that is given a state writes to it.
- What can be known to be wrong is said when the program is compiled, at its place in the file.
- The structure is fixed enough for a visual designer to read and to change (section 7).

## 2. The forms

| `#lang rally` | `#lang rally/rhombus` | |
|---|---|---|
| `(state name value)` | `state name = value` | what the program keeps. Its name is its value, and `(set! name v)` or `name := v` changes it |
| `(state name #:from signal)` | `state name ~from signal` | the same over a signal from elsewhere, as one of `setting` |
| `(derived name value)` | `derived name = value` | what follows from state. Setting it is an error |
| `(window "Title" option ... definition ... element)` | `window "Title":` and a block | the program's window, which opens when the file is run. Another module opens it with `(open-main-window)` |
| `(window (name parameter ...) "Title" ...)` | `window name(parameter, ...):` | a window that `(name argument ...)` opens, as often as wanted. A file may have any number |
| `(part (name parameter ...) definition ... element)` | `part name(parameter, ...):` | a component. Its parameters follow what it is given, and one that is given a state can set it |
| `(each ([x items]) #:key key element)` | `each (x in items, ~key: key):` | an element for each item, which keeps its state while its key is there |
| `(snapshot value)` | `snapshot(value)` | the value of now, on purpose |
| `(signal-of value)` | `signal_of(value)` | a signal of it, for a procedure of plain Rally that takes one |
| `(in-background work #:done f #:failed g)` | `in_background(...)` | slow work in a thread of its own; it returns what stops it |

State, derived values and definitions stand at the top of a module, where every window shares them, or in a window or a part, where each has its own. A window's
options are `open-window`'s, and `#:document`, `#:menus`, `#:focus` and `#:on-open`; they can name what its body defines. `if`, `cond`, `case`, `when` and `unless`
choose between elements, and `for/list` makes several.

An event is a procedure, as in Rally: `#:action (lambda () (set! n (add1 n)))`. There is no other notation for it, so that it is plain when something happens.

## 3. How following works

The language has its own application. `base/option-names.rkt` marks the call of every constructor, a program's own too, and for such a call each argument that is
not plainly constant becomes a computed signal of its expression. When that read no signal, the control gets the value itself, so what can't change costs one call.
What an expression reads is noticed while it runs, not looked for in its text, so it doesn't matter how many functions it goes through. (The trial looked for names, and text made
by a function went stale.)

- **A branch.** What stands in `(when problem (text problem))` is made when the branch is chosen and stays while it is. It must not hear of the change that ends the
  branch, for it has no right value then; each signal made in a branch asks first whether that still stands. The same holds for elements made in a loop.
- **What a person did stays.** When an element is made again, its scrolling, selection and focus go over to the one in its place.
- **Several elements** from one expression in a row or a column stand as the container's own children do, with its gap.
- **The items of an `each`** are in one table by their keys, which follows the list: after a change inside one item only that one is put in again. Each row picks its item out of it, and
  what a row shows runs again only when its own item is another (#686).
- **A definition that reads state once** is an error, since `(define total (sum prices))` would go stale without a word. The message offers `derived` and `snapshot`.
  It comes when the program is compiled where the name is in sight, and otherwise when the definition runs.
- **State can't be set by what is being shown or derived.** That is an error when it runs.

## 4. Mixing

Files mix freely; one file has one notation. A module of the language provides its state, parts and windows as any names. From plain Racket a state's name is its value, and
`signal-of` gives its signal. A part is a procedure there. `rally-demo/rhombus/mixed.rkt` has a window in s-expressions, parts in Rhombus with a part in s-expressions in them, and state that goes both ways.

Rhombus has lists of its own. The language makes Racket's of them where a control or a procedure of Rally's takes them. A procedure of plain Racket gets what the
program gives it, so there a list is written `PairList[...]`.

In Rhombus's notation a name has `_` for `-` and no `!`, a predicate begins with `is_`, and an option leaves its `?` out: `~enabled`. Rally's other modules are there
under such names as `rally/rhombus/grid`.

## 5. What is checked, and when

| Before the program runs | When it runs, with the file and line |
|---|---|
| an option that a control, a part or a window hasn't, with the one that was meant | a value that an option doesn't take |
| setting a derived value; a field that shows one and has no `#:on-change` | setting a part's parameter that was given no state |
| a control that a screen reader could not name | setting state while something is being shown |
| a definition that reads state once, in sight, also of several names (`define-values`, `match-define`) | the same through a function |
| an event given what is done at once, `#:action (set! n 2)` | an error in an expression that is shown or derived, whichever function raised it |
| a text or a number where an element belongs | |
| an `each` without a key, or with one that says nothing of the item; two windows that open by themselves; a window without an element | |

Each expression that follows state is evaluated under a mark of its place (`rally/private/base/site.rkt`), and a computed signal puts that place at the end of the message of what was raised under it. This costs nothing that can be
measured: a row takes 13 µs to make with and without it. An exception of a program's own opaque type can't be made again with another message, so for that one only the log has the place.

An option's value is not checked earlier, though a contract is there for each: that would load Rally into the compiler. In Rhombus's notation misspelt options are said in its own spelling, and
the other messages still show Racket's.

## 6. What it costs

Measured on a cloud machine with Linux, 2026-12-29, medians.

| | plain Rally | `#lang rally` | `#lang rally/rhombus` |
|---|---|---|---|
| The loan: from nothing to an open window | 0.67 s | 0.67 s | 0.84 s |
| Memory after that | 128.0 MB | 128.8 MB | 162.7 MB |
| The packaged program | 110 MB | 111 MB | 123 MB |

- `rally/startup` runs before the rest of a program is read (#681): the language gives each module the submodule `configure-runtime` that requires it, unless the module has its own. Medians of 15 starts in turn, on an uneven machine on
  which everything took longer than in the table: the loan in `#lang rally` 0.68 s, and 0.82 without it; in Rhombus's notation 0.83 and 0.94. A packaged program has it too.
- A row that never changes takes 10 µs to make and 6 µs in plain Rally; one that follows state 28 µs and 37.
- A change and its frame, since #686: 300 rows that follow one state 9 ms (plain 14); one row of an `each` of 300 in a scroll area 2.0 ms (`keyed-view` 1.5), of 10,000 61 (29).
  `docs/BENCHMARKS.md` has them beside 0.57.
- The table of expenses with 20,000 rows: an edit 36 ms (plain 53), a sort 34 (57), five letters in the filter 93 (97). About three quarters of the filter's time is the program's
  own comparison of texts, the same in both.
- A program that doesn't use the language loads none of it.
- Rhombus is a package of its own, `raco pkg install rhombus-lib`, which Rally doesn't depend on. It is compiled when it is installed: over six minutes of processor time.
  Without it, `#lang rally/rhombus` says what to install.

## 7. A visual designer

`rally-tools/language-source.rkt` is a proof for #657. It reads the controls of a file in either notation, with their options and children and their places in the text, and
changes the text: an option set, added or taken out, a control added, moved or removed. Only that part of the text changes. The test sets each option of every program in
`rally-demo/language` and `rally-demo/rhombus` to what it was and compares the text, and counts the comments after each removal. It finds a control by its place in the text, so what is
made in a loop is one control, as in the designer's trial. It doesn't yet write a new `state` for a new field.

## 8. What the programs showed

Written in the language, with the tests that the plain versions pass: notes, a table of expenses, and a registration with a slow server (whose dark switch is simpler than the plain one's); also a settings window.
Words in the program: notes 323 (plain 382), expenses 969 (1,550), registration 830 (1,153).

What was missing, and is there now:

- What stands in a branch heard of the change that ended it. The registration found it (section 3).
- Slow work: a thread, a custodian and `call-soon` in every program that has it. Now `in-background`.
- A field had no way to be told what is wrong with it, nor to say that it was left. `text-field` has `#:problem` and `#:on-leave`, for plain programs too.
- `focus!` on a row with a field in it gave the row the focus. It goes to the field now.
- What Rally's fields gave was a string that can change, which Rhombus's `String` refuses.

What still takes plain Racket:

- `document` and `grid-source` want signals: `(signal-of note)`, `#:revision (signal-of ...)`.
- A table's cells, sorting and steps back are procedures, as in plain Rally. Undo for state came later (section 10).
- Tabs are made again when a label reads state.

**Three larger programs**, the samples in `rally-demo/old-ideas`, were rewritten in it from finished programs in plain Racket, with the same tests (#683, on Linux). Words of the files that have the windows:

| | Plain | Language | Lines, plain | Language |
|---|---|---|---|---|
| Card file | 3,936 | 3,708 | 400 | 390 |
| Cardstock, with its questions | 12,185 | 10,902 | 1,030 | 1,019 |
| Fieldbook, four files | 10,200 | 9,435 | 983 | 971 |

- **Shorter by 6 to 11%, not by half.** They were compact already, and much of them is what the program does, which a language for windows doesn't shorten. What went is `signal-map`, `signal-peek`, `signal-view` and the lists of signals that views depend on.
- **Speed.** Typing in Fieldbook's sample takes 6.5 ms where it took 15.1, since only what read the value is made again. Cardstock is as fast as before. So is the card file, whose larger cards open 10 to 18% faster;
  only Undo in its small sample takes longer, 5.8 ms where it took 5.1. A place that changes is an element of its own, so a window has more of them (4,630 in place of 3,724 for the card with 150 lines). Memory: 2 to 11 MB more.
- **Only Cardstock uses `kept`** and `#:files`. The card file's steps have proposals and facts in them, and Fieldbook has a history for each book and what-if, so both keep `state` over a history of their own.
- **What works on data without a window gained nothing** and stayed plain Racket: models, formulas, rules, scripts, the programs for assistants, and drawing.
- **An object that holds several signals and is made while the program runs**, as Fieldbook's book of a file and its what-ifs, has no form. Its views begin with a `state name #:from signal` for each one that they read.
- **A program's own names can hide the language's.** Cardstock's model has a `part`: `(except-in "model.rkt" part)`.
- **A procedure's argument is an ordinary expression**: `(if a b c)` in it follows nothing by itself, and `when` without a branch gives void. A helper around elements is a `part`, or a small `define-syntax-rule`.
- **`state` compares with `equal?`.** For a value of thousands of things that is slow: `(state all #:from (signal first #:equal? eq?))`.

## 9. What stays out

- Rally's own insides, and drawing.
- Exact Python syntax.
- Two-way binding other than a control and the state it is given.

## 10. A whole application: what is kept, and what a person can do (#683)

Released in 0.76. A program in the language gets undo, files, recovery and its menus over `rally/work` and `rally/app`, by three words more. The whole of
`rally-demo/language/matters.rkt`, but for what a matter is:

```racket
(window "Matters" #:id "org.example.matters" #:files '(("Matters" ("*.matters")))
  (kept all (hash))                                ; a matter's number -> the matter

  (command (new [title (text-value) "What is it called?"] [due a-day "Until when?"]) "&New Matter…"
    (set! all (put all (matter (add1 (apply max 0 (hash-keys all))) title due #t))))
  (command (close [m a-matter "Which matter?"]) "&Close Matter" #:keys '((meta #\k))
           #:enabled? (or (matter-open? m) (off-because "It is closed already"))
    (set! all (put all (struct-copy matter m [open? #f]))))

  (column
    (list-view #:name "Matters" #:source (list-source (in-order all) #:key matter-id #:label matter-title))
    (text (format "~a open" (count matter-open? (hash-values all))))))
```

| | |
|---|---|
| `(kept name value #:label "Change the Name")` | state of a window that has undo and goes into the window's file. It is read and set as `state` is, so what a program began with as `state` gets undo by the other word. In a window's body only: undo is that of a window |
| `(command (name [thing kind "Which one?"] ...) "Title" option ... body ...)` | what a person can do. In a window's body it is in the menu Commands, on its keys, in the menu of each thing it works on, and at the door. What it needs and was not given is asked for by pointing, or, for one of `rally/forms`' values, in a dialog. `(close m)` in the program does it to `m`; `close` alone is the command, for a button. The options are `command`'s of `rally/objects`; `#:enabled?` can read state, and the first thing by its name |
| `(step "Title" #:group g #:author who body ...)` | what the body changes of what is kept is one step with this name. Steps in a row with an equal group, as the letters typed in one field, are one. In a command's body it names the command's step, when the title says too little |
| `this-work`, `this-document` | the window's work, which can be set, and its document: `(work-steps this-work)`, `(set! this-work (work-take-back this-work id))` |
| `#:files` | the kinds of file that a person can save it as, which gives New, Open, Save and recovery |
| `#:own-file` `#:folder` `#:earlier-copies?` | in place of that: one file that the program saves by itself |
| `#:read` `#:write` `#:keep-steps?` | the program's own form of file, and whether the steps are in it |
| `#:file-name` | what the first Save proposes for a new file |
| `#:check` | a procedure of the value: `#f`, or words that say what is wrong with it. A file with such a value isn't opened, and a step isn't taken back when that would make one |
| `#:on-load` | a procedure called when the window shows another file or a new one, before anybody sees it: what belongs to the old file, as a choice or a permission, is let go there |
| `#:id` | the application's, as in `app` |

**What is one step.** A command is one, named by its title, however much it sets. So is a `step`. By itself each `set!` is one, called "Change the-name" or by `#:label`. What a person types or drags in a control that shows
something kept is one until something else changes.

**The value** in the work is that of the one name, or with several names a hash by name. So commands of plain Racket (`change-command`), `find-in-work` and the door find what `rally/app` says, and steps that changed different
names can be taken back in any order.

**The file**, when the program says nothing about it, is a line for each name with its value as Racket writes it. It is read as data and never run. A name that the file lacks begins with its first value, so a newer program opens an older
file; a name that only the file has stays in the file, so an older program doesn't lose what a newer one wrote. What a file can't hold, as a struct that isn't `#:prefab`, is said with its name before anything is written.

**Scopes.** The first value of something kept, `#:files`, `#:own-file`, `#:folder`, `#:read` and `#:write` are needed before there is a window, and see the module and the window's parameters but not what its body defines. All other options see the body.

**Menus.** File (with `#:files`), Edit and Commands come by themselves. `#:menus` gives a list of menus in place of Commands, or a whole `menu-bar`.

**Choices.** `kept` is a word beside `state` and not an option of it, since it is the first thing a reader wants to know of a value. The application stays a `window` and gets no form of its own, so a program grows into one without being rewritten.
A command's body sets state and is no function from an old value to a new: that is how the rest of the language reads. What it costs is asking beforehand what a command would do (`change-command-result`); a program that needs this, as one with proposals does, keeps the change
in a function of its own and calls that in the command.

**Part or procedure.** A parameter of a `part` follows, one of a procedure is a plain value. So a piece whose arguments never change while it is shown is a procedure, or nearly each definition in it
would have to be `derived` (Rackmac's trial, 2026-12-31). The manual says when to write which.

**A piece of the window that chooses its view is a `part`.** A place for an element that is any other expression than `if`, `cond`, `case`, `when`, `unless` or an element is computed: it is run again, and its elements made again, when something it reads changes. So a
function that reads state with `case` or `match` and gives a view loses the caret and what is typed at each change; as a `part` it has its choices followed. Where a view shall be made again for each key, `(let ([k key]) ...)` says so.

**Options of a choice.** `choice` and `radio-group` make their buttons once. When the options read state the language makes the control again as they change. A control of `rally-kit`, as `segmented`, needs the `let` above.

**Limits.** After a live reload the menu bar still has the commands of before. A list of thousands that is edited in place, as the table of expenses, is better kept as `mutable-items`, which tells the grid what changed; that has no undo yet.
Only programs with something `kept`, or with a `command`, load what these need. Rhombus's notation doesn't have them: it is frozen.
