# From 0.1 to 0.2

What a program that uses Rally has to change. One line for each change; the manual says the rest.

## Windows

- `open-window` gives a value of its own type: `window?` tells one, and it prints with its title. The functions that take a
  window take nothing else.
- On a closed window, only `window-close!`, `window-request-close!` and `window-closed?` may be called. `window-resize!`,
  `set-window-title!` and `window-to-front!` did nothing there, and `ask-choice` and `choose-file` took another window; now
  they raise a contract error, as everything else does. Ask `window-closed?` first where a window may have closed meanwhile.
- A callback sees the parameters of the code that gave it, and no longer those of the thread that runs the loop: a window's
  callbacks those of its `open-window` call; a thunk, a timer or a dialog's answer those of the call it was given to. Put
  `parameterize` around that call.
- `set-event-wrapper!` is gone. `current-event-wrapper` is a parameter: set it before the first window opens, or around
  `open-window`.
- In a test, set `current-choice-answer` and `current-file-choice` around the turns of the loop, where the dialog is answered,
  and not around the call that opens it alone.

## Input events

- Match an event by field: `(struct* pointer-event ([type 'click] [x x] [y y]))` in place of
  `(pointer-event 'click x y _ _ _ _)`. The old form does not compile, and the error names the fields.
- Make one with a function that takes keywords: `make-pointer-event`, `make-wheel-event`, `make-key-event`,
  `make-text-event`, `make-edit-event`, `make-focus-event`. For a host, `make-host-pointer` and `make-host-wheel`.
- A `pointer-event` has a `device`, an `id` and a `pressure` too, and a `wheel-event` a `phase`.
