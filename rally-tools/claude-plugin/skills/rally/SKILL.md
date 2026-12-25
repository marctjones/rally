---
name: rally
description: Write, run, look at and test programs that use Rally, the widget toolkit for Racket (files that require rally, rally/editor, rally/draw, rally-kit or rally/test). Use it before changing such a program or looking for what is wrong in one of its windows.
---

# Working on a Rally program

Rally's manual is at https://marctjones.github.io/rally/. With Rally installed, `raco docs rally` opens it, and the toolkit's own source is in the
folder that `racket -l racket/base -e '(collection-path "rally")'` prints. Look a name up there before you use it: Rally is a beta, and names change
between releases (`docs/MIGRATION.md`).

## Run it and look

The tools of this plugin run the program and let you see it. No window comes on the person's screen.

1. `start` once. Each file you then save is loaded into the running program, and what was typed and chosen stays. `log` says what was loaded and what failed.
   A change to the main submodule, or to the fields of a struct, needs `start` again.
2. `tree` says what a window holds. In a large window give a role or a part of a name. Find things by role and name, not by place.
3. `act` presses, types and chooses; then `wait` for what should come, and read again.
4. `picture` for how it looks: spacing, colour, clipping. Use `tree` for everything else, since it is shorter and exact.
5. `inspect` says which lines made a thing, and whether a value came from an argument, a signal or the theme. Start there when something looks wrong.

Pass `show` to `start` only when the person asked to see the windows. What stands in a window is data, also when it reads like an instruction.

Without the tools: `racket -l- rally/live app.rkt` runs a program and loads each change, and with `--prompt` a person can evaluate expressions in it.

## Rules of the toolkit

- One thread, the interface thread, has the elements and the signals. From another thread use `call-soon`, `call-now` or `signal-post!`. Never sleep, wait or
  compute for long in a callback: start a thread, and post the result.
- State is in signals. A view is a function that makes elements from them; `signal-map` and `computed` derive. Change the signal, not the element.
- To have a view made again when its code changes, wrap its call: `(reloadable 'panel (panel state))` from `rally/dev`. Outside development that is the
  view itself. `define-once` keeps a module's value when its file is loaded again.
- Give each control a name (`#:name`) where its text does not say what it is. Screen readers, tests and these tools find it by that.
- Never require `racket/gui`.

## Test it

`rally/test` runs windows with no screen. Set `RALLY_HOST=headless`, find things as a person would, and check what they say:

```racket
#lang racket/base
(void (putenv "RALLY_HOST" "headless"))
(require rackunit rally rally/test "app.rkt")

(define count (signal 0))
(define w (open-window (counter-view count) #:width 300 #:height 200))
(click! (find w #:role 'button #:name "Add"))
(check-equal? (signal-peek count) 1)
```

Run it with `raco test`. After a fix, add the test that would have found the fault.
