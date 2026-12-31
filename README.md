# Rally

A widget toolkit for Racket, for desktop applications on macOS, Windows and Linux (GNOME). It opens its own native windows (AppKit
on macOS, Win32 on Windows, GTK 4 on Linux) and draws everything in them itself, with Skia. It does not use `racket/gui`. It is the GUI
framework of the [Rackmac](https://github.com/marctjones/rackmac) editor, but requires nothing of it.

**Version 0.78, beta.** 130 names that nearly every program uses are stable and stay
([the manual lists them](https://marctjones.github.io/rally/)). All others may change from one version to the next.
[CHANGELOG.md](CHANGELOG.md) says what each version brought, and [docs/MIGRATION.md](docs/MIGRATION.md) what a program changes
to follow. [ROADMAP.md](ROADMAP.md) has what comes next. No 1.0 is planned yet.

## What it has

- **Interfaces**: a tree of elements with rows, columns, grids and docks, signals that keep views up to date, and element styles.
- **A language for windows**, `#lang rally`: a shorter way to write a program, in Racket's notation or in Rhombus's, that finds many mistakes before the program runs. A whole application can be said in it, with undo, files, recovery and commands. It is optional, and mixes with plain Racket.
- **Controls**: text fields, choices, tabs, trees, menus, dialogs, lists of 100,000 rows that can also be shown as tiles, and grids with frozen, merged and styled cells, cell borders, marks in a cell's corner, drawings in a cell, and text that runs over empty neighbours.
  `rally-kit` adds larger ones, such as a command palette, calendar, font picker, time picker, charts and wizard.
- **Text**: an editor with several selections, completions, folding and undo by author; rich text with tables, which are copied and pasted
  as HTML and RTF, and which can be edited and printed on pages of paper, with headers and footers that are edited on the page, notes at its foot, sections that have paper of their own, pictures and boxes that the text goes round, and a zoom; and the same text model for a program with no window.
- **Names linked to things**: a client's name in a table, a text or a drawing stays linked to the client. A right-click offers what can be done with it, and a command that needs one lets the person point at it. Each command is declared once, for menus, buttons, the things themselves, scripts and assistants.
- **Text that recognizes things**: a client's name or a matter's number that somebody types, pastes or opens becomes the real thing, with its commands on a right-click. The program says what to recognize, and nothing of it is saved in the text.
- **Commands that say why they are off**, such as "This invoice is already sent", with a button for the step that would allow them: in menus, buttons, shortcuts, the command palette and to a screen reader.
- **Looks**: a look of Rally's own and six more themes, each light and dark, and high contrast; a theme of your own from a few colours. They follow some of each system's ways. Effects, transitions and glass.
- **Undo for a program's own data**: every change is a step with a name and an author, so a person sees who did what, an assistant too, and takes back any one step.
- **What was done, done again**: a person picks steps that they did, says what is asked each time, and has a command that does them again as one step for Undo. Nothing has to be recorded beforehand. What an assistant proposes is the same kind of script.
- **A whole application by one function**: say what the data are, how a file has them, what can be done and what the window shows; files, undo, menus, several windows and recovery come with it. No class to start from.
- **Key profiles**: the usual shortcuts of each system, or those of Emacs, for a whole program at once, and profiles of your own. A shortcut can be keys pressed in sequence, such as Ctrl-X Ctrl-S.
- **Applications**: documents with recovery after a crash, settings, printing, PDFs that screen readers can read, the clipboard, drags, notifications, a tray icon, and a display that stays on during a show.
  `raco rally-bundle` makes a disk image, a Windows installer, a Flatpak or a `.deb`.
- **Extensions**: views from code that the program's author did not write, where a mistake costs that view and not the window. Code that nobody vouches for runs in a program of its own in the system's sandbox.
- **Work on strangers' files**: a worker that the system holds to the files it is given, with no network, on macOS, Linux and Windows.
- **Accessibility**: a program works with VoiceOver, NVDA and Orca, which also read tables, headings and lists inside a text; larger text throughout; and composing text with input methods.
- **Development**: changes shown as you save, which can be undone, an inspector that also shows what the program did step by step and goes back to an earlier state, a prompt inside the running program, and tests that need no window.
- **AI assistants and scripts**: tools with which Claude Code runs, sees and uses a program that you write; and for the people who use it, a door that they can open to an assistant and a prompt for scripts, both off until they say yes.

The lesser colours of the themes, such as those of warnings, come from Avalonia's Fluent 2 theme, the icons are a subset of Fluent UI System Icons, and Inter is bundled.
[THIRD-PARTY-NOTICES.md](THIRD-PARTY-NOTICES.md) has their licences.

Before a release the tests run on all three systems, on Windows and Linux only on GitHub's machines, without a graphics card. The changelog says
for each version what was not tried.

## Install

Rally needs Racket 9.0 or later. Each release is tested with 9.4 on all three systems, and with 9.0 on Linux. On Linux it also needs GTK 4.10 or later, which a current GNOME desktop has; elsewhere
install the package `libgtk-4-1` (Debian and Ubuntu, from Ubuntu 24.04 and Debian 13) or `gtk4` (Fedora and Arch). A program that shows web pages (`rally/web-page`) needs WebKitGTK there too, `libwebkit2gtk-4.1-0` on Debian and Ubuntu. macOS and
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

Two parts have a library that most programs don't need, so each has a package of its own: `rally-web-page` for `rally/web-page`, and `rally-search` (SQLite) for full-text search in `rally/platform/search`.

```sh
raco pkg install --auto "https://github.com/marctjones/rally.git?path=rally-web-page"
raco pkg install --auto "https://github.com/marctjones/rally.git?path=rally-search"
```

The same in Rally's own language, which the manual's chapter "The language" explains and [rally-demo/language](rally-demo/language) has programs in:

```racket
#lang rally
(state name "")
(window "Hello" #:width 300 #:height 200
  (column #:padding 12 #:gap 8
    (text-field name #:name "Your name")
    (text (if (equal? name "") "Hello" (string-append "Hello, " name)))))
```

`rally` is for an application. What not every one needs has a module of its own: `rally/grid` (grids of cells, tables of data, a table of records to sort and edit), `rally/dock` (panes that can be moved),
`rally/documents` (files that are opened, saved and recovered), `rally/print` (paper), `rally/records` (a record declared once), `rally/work` (undo for a program's own data, with who did what), `rally/app` (a whole application joined from its parts), `rally/scripts` (what was done, made into a command that does it again), `rally/forms` (a form over a record), `rally/transfer` (the clipboard in several forms, drag and drop),
`rally/system` (notifications, the tray, keys that work everywhere) `rally/sign-in` (signing in at a service through the person's browser), `rally/web-page` (a web page in a window of its own, with the package below) and `rally/owners` (other people's code in a program's windows). There are twenty more modules for particular work: `rally/startup` (for a program that is to open its window sooner), `rally/dev` (changing a program while it runs, and the inspector),
`rally/live` (runs that program and shows each change as it is saved),
`rally/editor` (editing text),
`rally/text` (texts, changes and undo in a program with no window),
`rally/draw` (what a canvas paints), `rally/objects` (names on the screen linked to what they stand for), `rally/diagram` (things and what joins them, laid out as a graph), `rally/pictures` (pictures from strangers, decoded in the system's sandbox), `rally/element` (a new kind of element), `rally/test` (tests without a window),
`rally/description` (an interface sent as data) with `rally/describe` (its constructors alone), `rally/door` with `rally/door-client` (a script or a model in
another process reads a program's windows and acts in them, when the program opens a door), `rally/door-mcp` (the same as a model's tools), and `rally/extensions` with `rally/extension-program`
(code that nobody vouches for, in a program of its own that the system holds). The manual has a section
for each.

`rally-kit` comes with it, as `rally-kit/main`. The services that need no window, such as watching files, searching, keeping
passwords and keeping copies of unsaved work, are in `rally/platform/files`, `rally/platform/search` and others. `rally/platform/processes`
starts a program that the system holds to the files it is given, for work on files from strangers.

Installing Rally also brings the libraries that Rally loads, built for your computer: Skia, which draws, a small program that shows web pages with the system's web view, and on Linux and Windows
AccessKit, for screen readers, and a small program that holds a worker in the system's sandbox. Nothing is compiled but Racket code. On Linux Skia needs glibc 2.35 or later (Ubuntu 22.04,
Debian 12). `raco pkg remove --auto rally` removes Rally and them.

`raco rally-new my-notes` makes a folder with a program to start from, its test, and the descriptions of its package and its application.

To learn it, start with "Getting started" in the manual ([its source](rally/scribblings/tutorial.scrbl)). It makes a small
application in steps, whose programs are in [rally-demo/tutorial](rally-demo/tutorial), and has recipes for common tasks.

The manuals of the latest release are at <https://marctjones.github.io/rally/>, and as plain Markdown for a language model,
starting at <https://marctjones.github.io/rally/llms.txt>. For the version you have checked out, one command makes the same
folder of files:

```sh
RALLY_HOST=headless racket rally-tools/manual-site.rkt manual     # then open manual/index.html
```

## Develop

`main` is the latest release, and work goes on in `develop`. [docs/DESIGN.md](docs/DESIGN.md) is the design, as built and as it is
changing. [SECURITY.md](SECURITY.md) says how to report a vulnerability.

```sh
git clone https://github.com/marctjones/rally.git
cd rally
raco test rally-tests rally-text/tests
```

Speed and memory, measured the same way every time, headless: `racket rally-tools/speed-suite.rkt`. The figures are written to
`rally-tools/speed-suite.rktd`. [docs/BENCHMARKS.md](docs/BENCHMARKS.md) says how to run it and what each metric is.

[rally-demo/editor.rkt](rally-demo/editor.rkt) is a small text editor built on Rally alone: tabs that split, folding, find and a
menu bar. [rally-tools/editor-bench.rkt](rally-tools/editor-bench.rkt) times a keystroke in it.

```sh
racket rally-demo/editor.rkt README.md
```

[rally-demo/apps](rally-demo/apps) holds small complete applications to use and to read, a file each. In a program of your own, write
`rally` where they write `"../../rally/main.rkt"`, and so on for the other public modules.

```sh
racket rally-demo/apps/notepad.rkt     # a text editor: files, find and replace, word wrap, zoom
racket rally-demo/apps/cardfile.rkt    # people on cards: a searched and sorted list, a form that checks its fields, undo, files
racket rally-demo/apps/matters.rkt     # matters and deadlines in files: a whole application joined by rally/app
racket rally-demo/apps/calculator.rkt  # a calculator: a grid of buttons over one pure function
racket rally-demo/apps/minesweeper.rkt # a game: an element of its own for the field, by mouse and by keyboard
racket rally-demo/apps/timer.rkt       # a timer that goes on with no window: a tray icon, a notification with a button, progress on the Dock icon, a global shortcut
racket rally-demo/apps/tasks-door.rkt  # the tutorial's Tasks with a door open; `racket rally-demo/apps/drive-tasks.rkt` drives it from another process
racket rally-demo/apps/file-manager.rkt # a tree and a list of files, read on threads of their own; it only looks
racket rally-demo/apps/racket-console.rkt # a Racket console, which evaluates in a process of its own
```

[rally-demo/old-ideas](rally-demo/old-ideas/README.md) has three larger samples that try ideas of HyperCard, Lotus Agenda and FileMaker on Rally:
a card file, Cardstock and Fieldbook.

[rally-demo/gallery.rkt](rally-demo/gallery.rkt) has a page for each of Rally's main features. Each page can be used, checked and
timed, and lists what is still missing there; the first page sums it up. With `--report` it writes the same as text,
without a window, and fails if a check does. [rally-tools/gallery-gaps.rkt](rally-tools/gallery-gaps.rkt) compares what it lists as
missing with the open issues.

```sh
racket rally-demo/gallery.rkt
racket rally-demo/gallery.rkt --report
```

### See changes as you save

`rally/live` runs an application and shows each change to its files as soon as it is saved, with what you typed, chose
and scrolled kept:

```sh
racket -l- rally/live rally-demo/gallery.rkt
```

Command-Option-I, or Ctrl-Alt-I, opens an inspector: the window's elements, where each property came from, and the line of
code that made each.

It works for any application whose views stand in a `reloadable`; the manual's section "Changing a running program" says
how. With `--prompt` before the file there is also a prompt in the terminal, whose expressions are evaluated inside the running program.

### Let Claude run and see your program

In Claude Code, the plugin that comes with Rally gives Claude tools that start your program, read its windows, take pictures of them, use them, and find the code of what they show:

```
/plugin install rally --marketplace marctjones/rally
```

Or without the plugin, in the folder of your program: `claude mcp add --scope project rally -- racket -l- rally/door-mcp --app app.rkt`. The program's windows stay off your screen
unless you ask to see them. The manual's section "Tools for a model" has the rest, and how the people who use your application can let an assistant in.

## License

MIT, see [LICENSE](LICENSE).
