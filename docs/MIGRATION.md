# From 0.12 to 0.13

Nothing has to change. Two things behave differently:

- Racket collects no garbage until 256 MB have been allocated, and collects once when the first window is left alone (#431, #450). A program that turns the loop itself,
  with `run-host-step!`, can call `collect-garbage` when it has the time.
- A checkout of Rally that is compiled with `raco make main.rkt` needs `raco make skia/backend.rkt` too. `raco setup`, `raco pkg install` and `raco exe` compile it by themselves.

# From 0.11 to 0.12

- A list of which several rows can be chosen has the state `'multiselectable`, as a grid has, and no longer `'multi-selectable` (#299). A test with
  `rally/test`, or a client of the door, that looks for the old spelling looks for this one.
- A copy of unsaved work that does not say whose it is, is offered as one of an untitled document (#442). It was deleted after a day.
- `rally/text` has new names (#475): the decorations that `rally/editor` has, such as `decoration-mark` and `decoration-set`, and `edit`, `edit?`,
  `edit-start`, `edit-end`, `edit-text`, `apply-edits`, `normalize-edits` and `map-position`. `rally` has `grid-source-cell-edit-text` (#481). A module that
  defines one of its own is not affected; one that requires it from elsewhere too leaves out one of the two.
- `word-completions` no longer offers the end of a word that has a letter such as é or 中 in front of it, as "printer" for "éprinter" (#447).
- `rally/platform/disk` and `rally/platform/recovery` are new modules of `rally-platform` (#442, #415).

- On Windows and Linux colours that let the ground through are stronger, as they are on macOS and as they are written. Tests that compare pixels
  change there, and a program that made up for it with a stronger colour takes the one it wants.
- Rally needs the native libraries of 0.12. A working copy that has built its own builds it again: `cargo build --release --locked` in `native/rally-skia`.

# From 0.10 to 0.11

- A picture with more than 100 million pixels is not read (#410): `read-picture` gives `#f` for it, and one from the clipboard or a drag is left out. To
  open larger ones, `(current-picture-limit #f)` or a number of your own; `#:too-large` of `read-picture` tells such a picture from a file that is none.
- `current-picture-limit` is a new name of `rally/draw`.
- Rally needs the native libraries of 0.11: a paragraph can be justified (#405), and a library of 0.10 or before says that it is another version.
- `line-look` has five more fields, `align`, `space-before`, `space-after`, `indent-start` and `indent-end` (#405, #363). A program that makes one itself, or matches on it,
  adds them; `line-decoration` takes them as keywords and needs no change.
- `text-view-state` has one more field, `corners` (#363). A program that makes one itself, or matches on it, adds it.
- `styled-text-plain?` is `#f` for a text with a paragraph's attributes or a table's properties, which HTML and RTF now say (#363).
- `view-context` has one more field, `typed` (#363). A program that matches on it adds it.
- `rally/text` is new (#413): the text model for a program with no window. A program that required `rally/rally-text/main` by its path requires this.
- `rally/editor` has the names of rich text (#363, #413), such as `rich-text`, `text-table-at`, `insert-table` and `rich-text-extension`. A module that defines
  one of its own is not affected; one that requires it from elsewhere too leaves out one of them.
- The functions of a history (`history-record`, `history-undo` and the others) check what they are given, and an error names the caller (#413).
- In a table's cell a text view uses Tab and Shift-Tab; elsewhere they leave it, as before. A keymap of a program's own that binds Tab keeps its own.
- A line's prefix, and an indent that all its rows share, stand on the right in a wrapped line that is read from the right (#418).
- A grid's scroll bar counts rows, as a list's does (#105). With rows of one height, as all were, it goes to the same places. An `#:on-edit` over a source
  with `#:merges`, which is new, puts the text in the cells of `grid-source-edit-cells`, not in all of the edit's range.
- `rally/description` and `rally/describe` have new names (#407): `editor/data`, `grid/data`, `cell-data`, `shared-text`, `text-edited`, `text-selected`,
  `cells-edited` and what goes with them. A module that defines one of its own is not affected.
- `rally` has new names for grids (#105, #407): `cell-style` and its accessors, `grid-view-selected-range`, and `grid-source-cell-style`, `-loading?`,
  `-merges`, `-merges?`, `-merged-at`, `-whole-range` and `-edit-cells`. A module that defines one of its own is not affected; one that requires it from elsewhere
  too leaves out one of the two.
- `element-keep-keys!` is a new name of `rally/element` and `rally/test` (#407).
- While a text view waits for new completions, Return and Tab accept an entry of the list still on show only when it goes on from what is typed (#424).
  Otherwise they do what they do with no list. A test that presses Return right after a key may have relied on the old entry.
- Rally's themes look different (#420): a selected row has a coloured ground, on macOS the solid accent while the list has the focus; a button's outline
  is stronger; a button of the class `'subtle` has its text in the accent's colour; a tab's mark is as wide as the tab. A program that drew its own
  selection over a list's takes it out. The theme has the new colours `row-selection`, `on-row-selection`, `selection-ground` and `strip-line`,
  and a list has the part `selected-view`, the ground of a selected row that `#:row` made. To have quiet buttons in plain text again:
  `(theme-refine theme 'button (element-style [#:class subtle foreground 'text] [#:class subtle #:states (disabled) foreground 'text-disabled]))`.
- In Rally's themes on Windows menus, popups' lists and dialogs have corners of 8 pixels, the metric `radius-overlay`, and the focus ring is black with a
  white line inside it (white and black in a dark scheme), the colours `focus-ring` and `focus-ring-inner`. A look has `focus-inner` beside `focus`, and
  the look's `focus` is no longer the accent on Windows: a painter that used it as the accent asks for the accent. To have the ring as it was, write
  `focus 'accent focus-inner #f` in the element style. A focus ring of a program's own drawer may draw `focus-inner` or leave it.

# From 0.9 to 0.10

- `choose-file` gives its procedure a list of paths, as `document-path` and `run-application` do, and no longer strings (#404). Take out a
  `string->path` around one, which raises now; where a string is needed, such as to show it or to compare it with one, write
  `(path->string p)`. `#f` still says that the person cancelled. In a test `current-file-choice` may answer with either.
- `call-with-transaction` of `rally/platform/search` is `call-with-sqlite-transaction`, so that a program can require that module and `rally`,
  which has a `call-with-transaction` for signals (#404). Change the name; the arguments are the same.

# From 0.8 to 0.9

No name changed. What a program that uses `rally/platform/search` may notice:

- While a statement runs, the place's other threads run too. Those that want the same connection still wait.
- A break stops a statement that runs. When it was one that writes, the whole transaction around it is rolled back.

# From 0.7 to 0.8

- Skia draws everything, and Cairo is gone. Without Skia's library Rally does not start: `(require rally)` raises an error that says so;
  installing Rally brings the library.
- `use-drawing-backend!` and the environment variable `RALLY_DRAWING` are gone. Take the call out; the variable does nothing.
- `rally` no longer depends on `draw-lib`. A program that uses `racket/draw` itself names `draw-lib` in its own `info.rkt`.

# From 0.6 to 0.7

What a program that uses Rally has to change, or may notice.

- `headless-move!`, `headless-down!`, `headless-up!`, `headless-click!` and `headless-right-click!` take `#:mods`, the keys held.
- `check-spelling` also gives the repeated words ("the the"), as a `misspelling` whose `misspelling-kind` is `'repeated`; it has no
  suggestions. A program that wants only the misspelled ones takes those of kind `'misspelled`.
- `misspelling` is a function and no longer a structure type, so it cannot be a pattern of `match`. Its accessors are as before.
- What a word is no longer depends on the system: the word boundaries of Unicode, without words that have a digit, a full stop or
  an underscore in them.
- The menu bar drawn on Windows and Linux has the measures of Windows 11, GNOME or KDE, so it is a few points higher or lower.
  A theme of your own changes them with the metrics `'menu-bar-height`, `'menu-title-height`, `'menu-title-padding` and
  `'menu-title-radius`; `'control-height` and `'radius-sm` no longer do.

# From 0.1 to 0.6

What a program that uses Rally has to change. One line for each change; the manual says the rest. Versions 0.2 to 0.5 were never
released. What is new is in [CHANGELOG.md](../CHANGELOG.md).

## Names

No old name was kept beside its new one. For the names of `racket/draw`'s objects and the old clipboard functions the error says what
to write instead; any other old name is simply unbound.

| 0.1 | 0.6 |
| --- | --- |
| `bar-submenu`, `menu-submenu` | `submenu` |
| `bar-item?` | `menu-entry?` |
| `menu-item`, `menu-command` | `action` |
| `view-data`, `view-data?`, `view-data-...` | `description`, `description?`, `description-...` |
| `data-view` | `description-view` |
| `bc`, `bc?`, `bc-...` | `constraints`, `constraints?`, `constraints-...`; `bc-constrain` is `constraints-clamp` |
| `over`, `shade` | `color-over`, `color-shade` |
| `mark?`, `mark-column`, `mark-text`, `mark-style` | the same with `gutter-` in front; `gutter-mark` makes one |
| `rule`, `rule*`, `rule?`, `rule-...` | `style-rule`, which takes keywords as `rule*` did, `style-rule?`, `style-rule-...` |
| `split-edit`, `move-tab-edit`, `resize-edit`, `resize-side-edit`, `close-edit`, `select-edit`, with their predicates and fields | the same with `dock-` in front |
| `draw-box*`, `draw-focus-ring*`, `draw-text*`, `draw-text-input*`, `draw-slider*`, `draw-progress*`, `draw-split-pane*` | the same with `!` in place of `*` |
| `draw-image*` | `draw-picture!` |
| `draw-text-in`, `draw-check-mark`, `draw-radio-mark`, `draw-switch-mark` | the same with `!` at the end |
| `(root-focus! (window-root w) field)` in an application | `(focus! field)`, or `(focus! field w)` when `w` is only about to show the field |

- What only the author of a control needs is in `rally/element` and no longer in `rally`: `perform`, `edits/c`, `action-check-now` and
  the other questions about an action; `key/c`, `key-chord`, `named-keys` and what else reads keys, with `shortcut-matches?`;
  `theme-value`, `theme-control-rules`, `theme-style-names`, `has-theme-source?`; `ease`, `interpolate`, `mixable?` and the fields of a
  transition and a `cubic-bezier`; the fields of a `drag` and a `drop-target`; `line-break-symbols`, `list-view-role`, `root-element`,
  `root-focus!`.
- `window-menu-strip` is in `rally/test`.
- No longer public, with nothing in their place: what a menu keeps for itself (`menu-entries`, `menu-highlight`, `menu-activate!`,
  `menu-open-submenu`, `menu-close-submenu!`, the fields of `menu-item`, `menu-command-shortcut`, `menu-bar-command-for`),
  `shortcut-key`, `shortcut-mods`, `word`, `resolve-roles`, `shadow-reach`, `measure-gfx`, `make-layout-line`, and the contracts `os/c`,
  `size/c`, `kind/c`, `align/c` and `relation/c`.
- `text-view-state` and `view-context` have no public constructor, so `struct-copy` does not work on them either. Their predicates
  and accessors stay. A `text-view-state` holds a selection of one or more ranges: `text-view-state-anchor` and
  `text-view-state-caret` give the ends of the main one.

A program that followed `develop` after 0.1 may have names that no release had: `blur`, `saturate`, `tint`, `fade`, `shift`, `scale`
and `rotate` are `blur-filter` and so on; `moment?` and its fields begin with `history-`; `style-properties` and `style-property?` are `styled-text-keys` and
`styled-text-property?`; `text-style-source` is `styled-text-source`; `view-styles` is `view-context-styles`; `global-key!` is
`set-global-key!`.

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
- A `gfx` is no longer made from a `dc<%>`. To make a PDF, `write-pdf` takes a procedure
  for each page and gives the bytes.
- To print, make pages of a tree of elements with `paginate` and give them to `print-pages!`, which shows the system's print dialog;
  `pages->pdf` makes a PDF of them. `print-pages!` answers `#f` where the system has no such dialog, as with GTK before 4.14.
- `headless-picture` in place of `headless-bitmap`, and a window's icon is a picture.
- `lay-out-text` and `make-text-flow` take no shaper: `text-shaper` and `current-text-shaper` are gone, and `rally/pango-text` with them.
- `register-font-file!` takes the family's name too.

Rally draws with Skia where its library is installed or built (`native/rally-skia`), and with Cairo elsewhere. Lines of text
can be slightly less high. On macOS `'monospace` is Menlo and not Courier New, and `'system` is the system's own font. `RALLY_DRAWING=cairo`,
or `(use-drawing-backend! 'cairo)` before the first window or text, goes back to Cairo in 0.6 and 0.7.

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
- A tab strip has the element style `'tab-list` and no longer that of a list, so a theme's rules for its tabs go there.

## Controls

- A canvas's `#:on-key` answers whether it used the key: `#f` passes it on to the window. Tab and Shift-Tab leave the canvas unless the
  answer is `#t` itself.
- A number field reads and writes numbers as the person's system does: `2,5` where the decimal sign is a comma.
- A misspelled keyword in a call of a constructor is an error when the module is compiled, and no longer when the line runs.

## The clipboard

- A `clipboard` has three procedures and holds clips: `(read wanted on-answer)` calls `(on-answer form value)`, `(write clip)`,
  and `(forms on-forms)`. One written for text only answers `'text` and `#f` for the rest, or use `memory-clipboard`.
- Plain text is `set-clipboard-text!` and `request-clipboard-text`, of `rally`, which now use `current-clipboard`; `copy-to-clipboard!`
  and `call-with-clipboard-text` did the same and are gone from the public modules. A clipboard of a program's own is a
  `memory-clipboard`: making one from procedures is for a host.
- A backend has no `set-clipboard-text!` and `request-clipboard-text!` fields: its clipboard is a `clipboard` in `services`.
