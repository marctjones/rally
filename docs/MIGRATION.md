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
- Rally runs the loop on a thread of its own, from the first window on. What follows `open-window` in the main thread may no
  longer change what shows: `signal-set!`, `set-property!`, adding or removing elements in a window, `focus!`, `set-menu-bar!`,
  `set-window-title!`, `window-resize!` and the like raise there. Put the function that opens and sets up the window
  inside `(call-now (lambda () ...))`, or use `call-soon` or `signal-post!`. `(wait-for-windows)` still ends the program.
  Nothing changes on the headless host, whose test turns the loop.
- A callback may run before `open-window` has returned to another thread. When it uses the window itself, open it with `call-now`.
- What a callback raises past the invoker is reported, and no longer ends `wait-for-windows`.
- `run-host-step!` raises on a native host, unless `current-host-loop` was `'stepped` before the host was first used.
- `window-width`, `window-height`, `window-active?` and `window-placement` may be asked inside `computed`, which then follows them.
  A program that kept them in signals of its own, from `#:on-activate` say, no longer has to.
- A window closes when the custodian it was opened under is shut down.
- A parameter that is set by calling it after a window has opened changes nothing for that window's callbacks.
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

## Drawing

Colours, fonts, paths and pictures are values of Rally's own: they cannot change, and two that say the same are `equal?`.
`racket/draw`'s objects are no longer taken or returned. A name that went is an error that says what to write instead.

- Colours: `(rgba 0 120 212)` in place of a `color%`, read with `rgba-red` and the others. Strings work as before.
- Fonts: `(font #:family "Inter" #:size 13)` in place of `make-font`. The size is in logical pixels on every system, where a
  point was larger on Linux and Windows than on macOS. `font-with` changes a part of one.
- An underline belongs to a run of text, `(styled-run "here" f "black" #:underline? #t)`, and no longer to its font.
- Paths: `(path '((move 0 0) (line 10 0) (line 5 8) (close)))` in place of `make-path` and the calls that added to it.
- Pictures: `render-picture` in place of `make-image` and `image-gfx`; `read-picture` and `write-picture` for files.
  `inline-image-picture` in place of `inline-image-bitmap`.
- A `gfx` is no longer made from a `dc<%>`. `write-pdf` makes the bytes of a PDF; printing is to come (#283).
- `headless-picture` in place of `headless-bitmap`, and a window's icon is a picture.
- `lay-out-text` and `make-text-flow` take no shaper: `text-shaper` and `current-text-shaper` are gone, and `rally/pango-text` with them.
- `register-font-file!` takes the family's name too.

On macOS Rally draws with Skia where its library is installed or built (`native/rally-skia`), and with Cairo elsewhere. Lines of text
can be slightly less high, `'monospace` is Menlo and not Courier New, and `'system` is the system's own font. `RALLY_DRAWING=cairo`,
or `(use-drawing-backend! 'cairo)` before the first window or text, goes back to Cairo for one more release.

## Themes

- An element style that names a part, or a state or a property of a type's own, says for which type: `(element-style #:for slider
  [#:part thumb ...])`. The name after `#:for` needs `slider-style-names`, which comes from `rally` with `slider`.
- `#:with-states`, `#:with-properties` and `#:with-names` are gone. An element type declares its names with `define-element`'s
  `#:style-names`, a control's own element style with `define-style-names`. The names of a theme of your own need no declaring.
- `make-theme`, `theme-refine` and `theme-set-control` raise when a rule names a role, a metric, a type role or an effect that
  the theme lacks. It drew the colour of `'text`, or nothing. They take only rules (`element-style`, `style-rule`) in the lists.
- The element style of an icon is `'image`; `'icon` styled nothing. A status bar's background and line are the part `band` of
  `'toolbar`, class `status`; the default theme now draws them.
- A checkbox, a switch and a radio button have a part `mark` for what is in their box. Without rules for it, it looks as before.
- `opacity`, `shadow` and `shadow-radius` are refused in a rule for a part, where they did nothing.

## The clipboard

- A `clipboard` has three procedures and holds clips: `(read wanted on-answer)` calls `(on-answer form value)`, `(write clip)`,
  and `(forms on-forms)`. One written for text only answers `'text` and `#f` for the rest, or use `memory-clipboard`.
- Plain text is `set-clipboard-text!` and `request-clipboard-text`, of `rally`, which now use `current-clipboard`; `copy-to-clipboard!`
  and `call-with-clipboard-text` did the same and are gone from the public modules. A clipboard of a program's own is a
  `memory-clipboard`: making one from procedures is for a host.
- A backend has no `set-clipboard-text!` and `request-clipboard-text!` fields: its clipboard is a `clipboard` in `services`.
