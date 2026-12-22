# Release notes

Rally is in beta: names and behaviour may change from one version to the next. The newest version is first.

## 0.6 (draft, not released)

Everything since 0.1. Versions 0.2 to 0.5 were never released: their work was done side by side and comes out together here.

**What to know first**

- A program written for 0.1 has to be changed. See "What a program has to change" below.
- Most of this version has been compiled and not yet run, on macOS too. The full test suite runs on the release itself, and
  this line and "What has not run" are to be brought up to date with what it shows.
- Nothing listed under "New" is known to have run on Linux or Windows.

### New

**Drawing**

- Colours, fonts, paths and pictures are immutable values of Rally's own. `rally/draw` no longer takes or returns the objects
  of `racket/draw` (#364).
- On macOS Rally draws with Skia, on the GPU where there is a usable one. Skia's library does not come with Rally yet: build it
  with `cargo build --release` in `native/rally-skia`. Without it, and on Linux and Windows, Rally draws with Cairo as before.
  `RALLY_DRAWING=cairo` goes back to Cairo, and `RALLY_GPU=off` keeps Skia on the processor (#364, #374, #375).
- Effects on any element, with `#:effects`: blur, saturation, tint, fade, shift, scale and rotation. Cairo only fades and
  moves (#358, #263).
- Glass: a material that blurs what is behind it. On macOS it can be the system's own, behind the window. Where neither can be
  had, a plain colour shows (#262).
- Elements can move to their new place, arrive and leave with a transition, and a transition can be a spring (#359). The mark
  of a list's selected row slides, and a wheel's steps glide (#275).
- With Skia, the system look on macOS uses San Francisco, the system's font (#305).
- `write-pdf` makes PDFs whose text can be selected and searched (#202). `paginate`, `pages->pdf` and `print-pages!` make pages
  of an interface, and print them (#283).

**Windows and applications**

- Rally runs its loop on a thread of its own. `call-now` runs a procedure there and gives its result (#365).
- `run-application`: files opened from the desktop, one running copy, recent files, and Settings and About in the menu where
  the system has them (#344).
- `document` and `open-document-window`: New, Open, Save, asking before closing, and copies of unsaved work that are offered
  after a crash. `setting` and `keep-settings!` keep settings on disk (#347).
- Notifications, a tray icon, shortcuts that work in every program, and progress on the Dock or taskbar icon. `host-offers?`
  says whether the system has one (#361).
- The clipboard, and drags on macOS and Linux, carry HTML, RTF, pictures, files and forms of a program's own, beside plain
  text (#43, #380). On macOS a drop can take files that another program only promises, such as attachments in Mail (#293).
- Numbers, dates and plurals as the person's system writes them: `format-number`, `parse-number`, `format-date`, `plural`.
  Number fields use them (#348).
- `raco rally-bundle` makes an application that people can install: a disk image on macOS, a Flatpak on Linux, an installer on
  Windows (#349).

**Controls and layout**

- `dialog`, a dialog inside the window (#215), and `wrap-row`, a row that goes on to the next line (#216).
- A `text` can hold several styles and links in one sentence (#345, #220).
- Dragging cells, rows and columns of a grid (#278), and dragging and dropping in views described as data (#249).
- Scroll areas spring back at their ends on macOS, and `#:on-zoom` lets a pinch zoom a text (#384).
- 62 more icons (#265).

**Text and undo**

- A text view can have several selections (#355), a list of completions at the caret (#352), and a painter over the text
  that can ask where a position is (#351).
- With `#:styled? #t` a text view takes bold, italic, headings and links, by commands and by pasting (#380, #343).
- Any earlier step can be undone, with the steps that build on it (#204). Undo also covers lists, hashes, whole values and dock
  layouts (#205).

**rally-kit**, controls made of Rally's parts. Require `rally/rally-kit/main`; the path will change later, and all of it may
still change (#362).

- For moving about: a command palette, navigation sidebar, breadcrumb, segmented control, pager and wizard.
- For showing: badge, card, avatar, information bar, empty state, charts, progress ring and loading outlines.
- For choosing: calendar and date picker, colour picker, star rating, list of check boxes, property list, shortcut recorder.
- For text and history: a console, a list of changes with an Undo button for each, and a slider back through them.

**For people who write controls, themes and tools**

- A misspelled keyword, such as `(button "Save" #:on-clik save!)`, is an error when the module is compiled. Write your own
  controls with `define-control` to get the same (#346).
- An element type declares what a theme may style, and a theme is checked when it is made (#357). A theme can draw one part of
  a control itself (#356).
- Events can be matched by field name and have room to grow. macOS reports the phases of a scroll, and pinch, rotate and swipe
  (#360).
- `rally/rally-racket-draw/pict`, `plot` and `lang` show picts, plots and coloured `#lang` code. They need `pict-lib`,
  `plot-lib` and `syntax-color-lib`, which Rally does not install (#353).
- `rally/door` and `rally/door-client` let a script or a model on the same machine read a program's windows and act in them.
  There is no door until the program opens one (#366).
- The log says when a callback keeps the interface thread for more than two seconds (#368).
- The manual marks the names that may still change (#369), has a section on moving a program from `racket/gui` (#354), and can
  be written as plain Markdown with `tools/plain-manual.rkt` (#370).

### What a program has to change

[MIGRATION.md](MIGRATION.md) has the changes to windows, events, drawing, themes and the clipboard. The ones most programs meet:

- After `open-window`, only the interface thread may change what shows. Put the code that opens and fills a window inside
  `(call-now (lambda () ...))`.
- Colours, fonts, paths and pictures are made with `rgba`, `font`, `path` and `render-picture`.
- An element style that names a part, or a state or property of one type, says for which: `(element-style #:for slider ...)`.

These are not in MIGRATION.md:

| 0.1 | 0.6 |
| --- | --- |
| `bar-submenu`, `menu-submenu` | `submenu` |
| `menu-item`, `menu-command` | `action` |
| `bar-item?` | `menu-entry?` |
| `view-data` and `view-data-...` | `description` and `description-...` |
| `data-view` | `description-view` |
| `bc` and `bc-...` | `constraints` and `constraints-...`; `bc-constrain` is `constraints-clamp` |
| `over`, `shade` | `color-over`, `color-shade` |
| `mark?` and `mark-...` | `gutter-mark?` and `gutter-mark-...` |
| `rule*`, `rule?` and `rule-...` | `style-rule`, `style-rule?` and `style-rule-...` |
| `split-edit`, `move-tab-edit`, `resize-edit`, `resize-side-edit`, `close-edit`, `select-edit` | the same with `dock-` in front |
| `draw-box*`, `draw-text*` and the other painters that end in `*` | the same with `!` for the `*`; `draw-image*` is `draw-picture!` |
| `draw-text-in`, `draw-check-mark`, `draw-radio-mark`, `draw-switch-mark` | the same with `!` at the end |
| `(root-focus! (window-root w) field)` | `(focus! field)`, or `(focus! field w)` |

- What only the author of a control needs has moved from `rally` to `rally/element`: `perform`, `key-chord`, `theme-value`,
  `interpolate`, `root-element` and others like them.
- `text-view-state` and `view-context` have no public constructor. Their accessors stay.
- A canvas's `#:on-key` answers whether it used the key: `#f` passes it on. Tab leaves the canvas unless the answer is `#t`
  (#379).
- A number field reads and writes the person's own decimal sign, so `2,5` where numbers are written that way (#348).

### What has not run

**Linux.** Rally's tests, and the checks of its GTK windows, last ran on Linux right after 0.1, before the work listed above.
Since then the Linux code has only been compiled, on a Mac. That covers:

- the new loop and the new drawing values in GTK windows;
- the clipboard's new forms, and drags that carry them;
- notifications, the tray icon, shortcuts for every program, and progress on the icon;
- printing, which needs GTK 4.14, and the print system's paper size;
- one running copy, and files opened from the desktop;
- number and date formats, which need the ICU library: without it a number field raises an error;
- the shadow of a popup that reaches past the window, and the Flatpak that `raco rally-bundle` makes.

Rally has also never been checked on a real Linux desktop, only in containers without a GPU (#316).

**Windows.** Rally's tests last ran on Windows on 21 December, before 0.1. The window loops, dialogs and frame pacing were
rewritten after that and have never run there, and neither has anything in this version: windows, the clipboard, notifications, the
tray icon, printing, number formats, one running copy, or the installer (#54, #371).

**Not there on Linux and Windows**

- Skia. Both draw with Cairo, so there is no blur, tint, scale or rotation, and no glass (#382, #381).
- Touch, pens, gestures and the phases of a scroll (#383).
- On Windows: dragging to and from other programs (#311), following the reduced motion setting (#306), and buttons on
  notifications (#361).

The prebuilt screen reader and search libraries at
[libraries-0.1](https://github.com/marctjones/rally/releases/tag/libraries-0.1) were installed and loaded on both systems. That
does not show how a screen reader behaves with them.

**macOS.** To be brought up to date after the test suite. Besides that, these need a person or a certificate: the direction of
swipe and rotate on a trackpad, pasting styled text into Word, printing on paper, and signing a bundle.

## 0.1, beta (22 December 2026)

The first version with a number, tagged `v0.1`.
