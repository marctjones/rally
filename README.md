# Rally

A widget toolkit for Racket: a retained element tree with properties, layout (row, column, grid),
element styles, signals and keyed views, an accessibility tree, inline input-method composition, and
elements such as a text field, a list view for 100,000 rows, a choice and a scroll area. It draws through
`racket/draw`, in windows opened by its own native hosts (AppKit on macOS, GTK 4 on Linux, Win32 on Windows),
with a headless host for tests. It is developed for
macOS, Windows and Linux (GNOME) and is the GUI framework of the [Rackmac](https://github.com/marctjones/rackmac)
editor, but requires nothing of it.

Its default theme is Fluent-inspired: colour tokens imported from Avalonia's Fluent 2 theme, in
light, dark and high contrast, with density and per-system axes, Inter bundled, and a subset of
Fluent UI System Icons. See THIRD-PARTY-NOTICES.md for their licences.

Early work: the API is not stable. The design, as built and as it is changing, is in
[docs/DESIGN.md](docs/DESIGN.md).

## Install

```sh
raco pkg install --auto https://github.com/marctjones/rally.git
```

To learn it, start with "Getting started" in the manual ([its source](scribblings/tutorial.scrbl)). It makes a small
application in steps, whose programs are in [demo/tutorial](demo/tutorial), and has recipes for common tasks.

```sh
raco scribble --htmls --dest manual scribblings/rally.scrbl     # then open manual/rally/index.html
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

[demo/apps](demo/apps) holds small complete applications to use and to read: a file each, and
[files.rkt](demo/apps/files.rkt) for what those with a document do to open and save it. In a program of your own, write
`rally/signal` where they write `"../../signal.rkt"`.

```sh
racket demo/apps/notepad.rkt     # a text editor: files, find and replace, word wrap, zoom
racket demo/apps/cardfile.rkt    # people on cards: a searched and sorted list, a form that checks its fields, undo, files
racket demo/apps/calculator.rkt  # a calculator: a grid of buttons over one pure function
racket demo/apps/minesweeper.rkt # a game: an element of its own for the field, by mouse and by keyboard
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

It works for any application whose views stand in a `reloadable`; the manual's section "Changing a running program" says
how.

## License

MIT, see [LICENSE](LICENSE).
