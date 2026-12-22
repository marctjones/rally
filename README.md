# Rally

A widget toolkit for Racket: a retained element tree with properties, layout (row, column, grid),
element styles, signals and keyed views, an accessibility tree, inline input-method composition, and
elements such as a text field, a list view for 100,000 rows, a choice and a scroll area. It draws everything itself, with
Skia on macOS where its library has been built and with Cairo elsewhere, in windows opened by its own native hosts (AppKit
on macOS, GTK 4 on Linux, Win32 on Windows), with a headless host for tests. It is developed for
macOS, Windows and Linux (GNOME) and is the GUI framework of the [Rackmac](https://github.com/marctjones/rackmac)
editor, but requires nothing of it.

Its default theme is Fluent-inspired: colour tokens imported from Avalonia's Fluent 2 theme, in
light, dark and high contrast, with density and per-system axes, Inter bundled, and a subset of
Fluent UI System Icons. See THIRD-PARTY-NOTICES.md for their licences.

**Version 0.6.1, beta.** The API is not stable: names and behaviour may change from one version to the next. The design, as
built and as it is changing, is in
[docs/DESIGN.md](docs/DESIGN.md).

## Install

Rally needs Racket 9.0 or later. On Linux it also needs GTK 4.10 or later, which a current GNOME desktop has; elsewhere
install the package `libgtk-4-1` (Debian and Ubuntu, from Ubuntu 24.04 and Debian 13) or `gtk4` (Fedora and Arch). macOS and
Windows need nothing more.

```sh
raco pkg install --auto https://github.com/marctjones/rally.git
```

That installs the `main` branch and builds the manual, which `raco docs rally` then opens. A program requires `rally`:

```racket
#lang racket/base
(require rally)
(void (open-window (column #:padding 12 (text "Hello")) #:title "Hello" #:width 300 #:height 200))
(wait-for-windows)
```

`rally` is for an application. There are seven more modules for particular work: `rally/editor` (editing text),
`rally/draw` (what a canvas paints), `rally/element` (a new kind of element), `rally/test` (tests without a window),
`rally/description` (an interface sent as data), and `rally/door` with `rally/door-client` (a script or a model in
another process reads a program's windows and acts in them, when the program opens a door). The manual has a section
for each.

Screen readers work on macOS as installed. On Linux and Windows they need a small library that is not shipped built
yet. With Rust 1.89 or later, which [rustup](https://rustup.rs) installs (Ubuntu 24.04's own package is older), build it in
the installed package, and again after each `raco pkg update`, which replaces the package's folder:

```sh
cd "$(racket -l racket/base -l pkg/lib -e '(display (pkg-directory "rally"))')/native/rally-accesskit"
cargo build --release
```

Without it everything else works.

To learn it, start with "Getting started" in the manual ([its source](scribblings/tutorial.scrbl)). It makes a small
application in steps, whose programs are in [demo/tutorial](demo/tutorial), and has recipes for common tasks.

From version 0.9 the manuals are published with each release at <https://marctjones.github.io/rally/>, and as plain Markdown
for a language model, starting at <https://marctjones.github.io/rally/llms.txt>. Until then, and for the version you have
checked out, one command makes the same folder of files:

```sh
RALLY_HOST=headless racket tools/manual-site.rkt manual     # then open manual/index.html
```

## Develop

```sh
git clone https://github.com/marctjones/rally.git
cd rally
raco test tests rally-text/tests
```

[demo/editor.rkt](demo/editor.rkt) is a small text editor built on Rally alone: tabs that split, folding, find and a
menu bar. [tools/editor-bench.rkt](tools/editor-bench.rkt) times a keystroke in it.

```sh
racket demo/editor.rkt README.md
```

[demo/apps](demo/apps) holds small complete applications to use and to read, a file each. In a program of your own, write
`rally` where they write `"../../main.rkt"`, and so on for the other public modules.

```sh
racket demo/apps/notepad.rkt     # a text editor: files, find and replace, word wrap, zoom
racket demo/apps/cardfile.rkt    # people on cards: a searched and sorted list, a form that checks its fields, undo, files
racket demo/apps/calculator.rkt  # a calculator: a grid of buttons over one pure function
racket demo/apps/minesweeper.rkt # a game: an element of its own for the field, by mouse and by keyboard
racket demo/apps/timer.rkt       # a timer that goes on with no window: a tray icon, a notification with a button, progress on the Dock icon, a global shortcut
racket demo/apps/tasks-door.rkt  # the tutorial's Tasks with a door open; `racket demo/apps/drive-tasks.rkt` drives it from another process
racket demo/apps/file-manager.rkt # a tree and a list of files, read on threads of their own; it only looks
```

[demo/gallery.rkt](demo/gallery.rkt) has a page for each of Rally's main features. Each page can be used, checked and
timed, and lists what is still missing there; the first page sums it up. With `--report` it writes the same as text,
without a window, and fails if a check does. [tools/gallery-gaps.rkt](tools/gallery-gaps.rkt) compares what it lists as
missing with the open issues.

```sh
racket demo/gallery.rkt
racket demo/gallery.rkt --report
```

### See changes as you save

`rally/live` runs an application and shows each change to its files as soon as it is saved, with what you typed, chose
and scrolled kept:

```sh
racket -l- rally/live demo/gallery.rkt
```

Command-Option-I, or Ctrl-Alt-I, opens an inspector: the window's elements, where each property came from, and the line of
code that made each.

It works for any application whose views stand in a `reloadable`; the manual's section "Changing a running program" says
how.

## License

MIT, see [LICENSE](LICENSE).
