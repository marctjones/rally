# Rally's design

This is Rally's design as built, and the changes the core redesign of 2026-12-21 makes to it. It replaces the
design artifacts that lived outside the repository. It describes rally `develop` as of 2026-12-29, the 0.58 line; when the code and
this document differ, one of them has a bug, and the fix is filed as an issue.

Where it comes from:

- [A modern Racket-native widget set: design](https://claude.ai/artifact/22XP3gcrsADFv9GCfwZRkK) (2026-12-20),
  with its approved changes, glossary and second design pass. Its decisions are summarised here; its research
  (what people complain about in racket/gui, the survey of other toolkits, licensing, names) stays there.
- The Rally section of the adopted core redesign,
  [Rackmac core architecture: a clean-slate redesign](https://claude.ai/artifact/3nTkq9suX7Hnw4jRWzKwJ1), and
  Rackmac's [ARCHITECTURE.md](https://github.com/marctjones/rackmac/blob/develop/docs/ARCHITECTURE.md) and
  [DECISIONS.md](https://github.com/marctjones/rackmac/blob/develop/docs/DECISIONS.md).
- The [Rally redesign review](https://claude.ai/artifact/JLntNsSVA54oNhsGRWcGxZ) (2026-12-21). Its three
  corrections and two riders were approved by Marc on 2026-12-21 and are written as "Amendment approved"
  sections on #120, #121, #123, #124, #126 and #127. **Those sections govern** where the redesign's wording
  differs, and this document follows them.

**Status.** Signed by Marc on 2026-12-21 (15:52 UTC), as one of the core redesign's first-stage specifications.
The items in section 12 stayed open at the sign-off.

Sections 1 to 10 describe what is built. Section 11 is what the redesign changes, milestone by milestone.
Section 12 lists what is still open.
Section 13 is the next expansion: designs Marc approved on 2026-12-22, none of them built. Section 14 is the redesign after 0.82, which Marc asked for on 2026-12-31. A paragraph in an
earlier section that begins **Planned** says what section 13 will change there; the text around it stays true until then.

## 1. What Rally is

Rally is a widget toolkit for Racket: a retained tree of elements, drawn by Rally itself with Skia,
in windows opened by Rally's own native hosts on macOS (AppKit), Linux (GTK 4) and Windows (Win32), and in a
headless host for tests. It has signals for state, function views, layout, themes, input routing with focus,
an accessibility tree bridged to screen readers through AccessKit, inline input-method composition, and data
views (list, tree, grid) that virtualise their rows.

Drawing goes through a replaceable backend (13.3), of which there is one: Skia's.

Three facts bound everything else:

1. **Rally knows nothing of Rackmac.** No Rally module requires a Rackmac module or a Rackmac concept. Rackmac's
   kernel has values, transactions and `gen:presentable`; Rally has none of them and requires none of them.
   Rally offers hooks that carry an application's values opaquely, and Rackmac fills them.
2. **No racket/gui.** Windows open only on the native hosts (owner decision, 2026-12-21: no racket/gui
   anywhere, no fallback). The old `host/gui/` is deleted (#77), and the layering test holds the whole repository to it.
3. **One process, one interface thread.** Layout, paint and input run on one thread, which Rally starts (§9).
   Other threads post work to it. No part of the toolkit runs in a second process but the decoding of pictures from strangers, when a program asks for it (§9, #445).

### What belongs in it

Marc decided this test on 2026-12-30, after a review of Rally as one design:

> Rally is for desktop programs about a person's own things: records, documents and text. What is on the screen is the thing itself, each operation is declared once, and every change has a name, an author and a way back,
> whoever made it.

An idea is taken up when it makes that truer. The test rules out web content embedded in a window, more themes and small controls, a visual designer, a word processor's rules, file formats, formulas and network protocols.

Four areas are finished. Their faults are corrected, and nothing is added to them:

- extensions in the system's sandbox (`rally/extensions`)
- diagrams (`rally/diagram`)
- the themes and the small controls of `rally-kit`
- the language in Rhombus's notation

A part with a library that most programs don't need is a package of its own (section 3).

## 2. Idiom rules

These hold for every module, and each is checked by a test or by review. They are the project's
idiomatic-Racket rules applied to Rally, plus the rules the redesign set for its changes, as amended.

1. **Data first.** Values a caller builds or receives are immutable structs with contracts, or immutable hashes
   and lists: themes, style rules, input events, menu bars, grid selections and edits, and (from the redesign)
   semantics, actions, view descriptions, dock layouts and dock edits. Mutation lives in the element tree, the
   signal graph, caches and the hosts, never in a value handed across an API.
2. **Element types are descriptors, not classes.** An element type is one immutable descriptor built by
   `define-element` (section 3). Element types do not inherit. Behaviour two types share is an ordinary function
   both call.
3. **Per-element declarations are hooks.** What varies per element, such as its accessible name, value and
   presented value, comes from a hook in the descriptor that returns an immutable struct for that element
   (`#:semantics`, section 7). The descriptor holds the hook, not the per-element data.
4. **State flows one way.** Signals in, elements out. An element shows a value and reports a change by calling an
   action with the new value; it never writes into the signal it was given. No element reaches into another.
5. **Rally has no transactions of its own and borrows none.** A change Rally proposes, such as a person dragging a
   dock splitter, is reported as an edit value, and a pure function applies it. The application decides how to
   store it (section 11, the dock).
6. **Contracts, documentation and tests are exit criteria.** Every public binding is provided through
   `contract-out` with real contracts, has a Scribble entry with an example that runs on the headless host, and
   has rackunit tests (approved 2026-12-20). Code moved into Rally from Rackmac keeps all three, and gains what it
   lacks.
   **Contracts** (#490, #612, Marc's choice of 2026-12-28) are for a program's calls. A module of `rally/private/` requires
   `base/contract.rkt` in place of `racket/contract/base`: its `contract-out` gives the rest of Rally the plain names, and the module's
   submodule `checked` the same names under contract, which is where the public modules take them from (`rally-tools/surface.rkt`).
   `rally-tests/rally-surface-test.rkt` holds how many public names have one. Two kinds of module keep `racket/contract/base` for Rally's own
   calls too, since a wrong value there does harm that an error later doesn't undo:
   - those that pass on to native code: the hosts and their driver (`host/`), the windows and printing (`windows/window.rkt`, `print.rkt`), so that no call reaches a window that has
     closed, the drawing backend, pictures and materials
     (`drawing/`), and the services (`tree/clipboard.rkt`, `drag.rkt`, `print-service.rkt`, `service.rkt`, `settings.rkt`, `app-progress.rkt`,
     `keep-awake.rkt`, `global-keys.rkt`, `backdrop.rkt`);
   - those that read what comes from outside the program: the door (`base/door-*.rkt`, `base/mcp.rkt`, `base/one-copy.rkt`, `windows/door*.rkt`),
     the picture worker, and `description/`. `mechanisms/cell-look.rkt` makes a described cell's style with the constructors of `checked`,
     since their contracts say what a style is.

   What a program's own procedure gives is checked by its contract, or by hand where it comes in when its contract says `any/c`
   (`item-source.rkt`, `view.rkt`). Compiled with `RALLY_CHECKS=on`, every module gives its names under contract to the rest of Rally too: a full
   round runs the suite that way once, on Linux, beside the runs of what ships.
7. **Classes and the foreign interface stay in named places.** `racket/class` appears only inside the hosts. The one use
   outside a test is `rally-racket-draw/private/drawn.rkt`, which draws a pict or a plot with `racket/draw`; that package is
   outside Rally's host rule. `ffi/unsafe` appears under `host/`, in the drawing backend (`drawing/skia/`), and in these
   other modules, each for the reason named:
   - `drawing/metal.rkt`: the Mac GPU backend that the drawing layer and the Cocoa host share
   - `drawing/drawing-backend.rkt`: a frame's pointer, and copying its pixels
   - `tree/invoker.rkt`: atomic mode, so a call can be ended from another thread
   - `base/interface-thread.rkt`: a custodian at the root, for the threads a host keeps
   - `base/start-collector.rkt`, `base/put-off.rkt` and `base/memory.rkt`: VM hooks, so Racket's collector works otherwise until the first window, and not in the middle of a word
   - `base/parallel-work.rkt`: a custodian at the root, so stopped work does not freeze Racket
   - `rally/platform`'s `private/` modules, which make the foreign calls for the services: a backend for each system, SQLite's
     (`sqlite-ffi.rkt`, `sqlite-connection.rkt`) and the disk's (`disk-flush.rkt`). No public module of `rally/platform` has any
   **Planned** (13.3): `racket/class` and the foreign interface are allowed only in hosts and drawing backends, and the
   exception for `gfx.rkt` goes. A module outside `host/` that needs the foreign interface is a named backend module.
8. **Parameters, not globals,** for ambient context: the current theme, the callback invoker, test answers for
   dialogs.
9. **No new element without a reason.** A new control is a function over the primitives unless the manual states
   why composition cannot do the job. `rally-tests/rally-layering-test.rkt` fails if `controls/` uses `define-element`.

Two places keep a check off a path every frame takes. The structs of `geom.rkt` and `property.rkt` check their
fields with a guard and are provided as they are, and a theme's palette is checked when the theme is built and
not when it is read. Contracts on both reads had doubled the time of a full repaint; as written they add about 6% to
one and nothing measurable to typing or scrolling (`rally-tools/host-bench.rkt`, macOS, 2026-12-21).

An element's constructor checks its arguments itself and carries a contract that lists its keywords (section 4), instead
of being wrapped by `contract-out`; `look.rkt` provides syntax, which a contract cannot wrap. `rally-tests/rally-manual-test.rkt`
holds rule 6's manual entries: it fails for a public name, a struct's field or a constructor's keyword without one in the
modules it covers (#154, #62).

## 3. Repositories, packages and layers

### Packages

Rally is one package with one install address (#455). It holds several collections, each a folder at the repository's root:

| Collection | What it holds | May require |
| --- | --- | --- |
| `rally` | the toolkit: its public modules on top, everything else in `rally/private/`, a folder for each layer | `base`, `rally-text`, `rally/platform` |
| `rally/platform` | services with no GUI: files and watching, trash, processes, search over SQLite, paths, whole files, copies of unsaved work, paper, credentials, spelling, numbers, dates and plurals, news of updates | `racket/base`, `json`, `net/url` and the foreign interface |
| `rally-text` | the text model: rope, changes, markers, decorations, range sets, several selections; and undo by source, for any kind of data | `racket/base` libraries only |
| `rally-kit` | controls made of Rally's parts: the command palette, badges, cards, a console and more. All may change | the public modules of `rally` only |
| `rally-racket-draw` | what Racket's own libraries make: `pict-view`, `plot-view`, and `lang-source`, which colours `#lang` code. All may change | the public modules of `rally`, `racket/draw`, `pict-lib`, `plot-lib`, `syntax-color-lib` |
| `rally-bundle` | `raco rally-bundle`, which makes an application people can install, and `raco rally-new`, which makes the folder of a new program | `rally/platform` |
| `rally-tests`, `rally-demo`, `rally-tools` | for work on Rally. An install does not compile them, nor the tests inside the others | anything here |

An `info.rkt` in each folder says what an install leaves out, since Racket reads that from a collection's and not from the package's.

The native libraries are packages of their own. `rally` depends on those of AccessKit, the sandbox and Skia, which every window or every program that decodes a stranger's picture may need:

| Package | Where | What it holds | Made with |
| --- | --- | --- | --- |
| `rally-accesskit-<platform>-<set>` | `native/rally-accesskit/` | the AccessKit adapter as a C library, built for one platform, with the licences of what is linked into it | Rust and AccessKit |
| `rally-webpage-<platform>-<set>` | `native/rally-webpage/` | the program that shows a web page, in a file named as a library (section 9, "A web page") | Rust, the system's compiler |
| `rally-sandbox-<platform>-<set>` | `native/rally-sandbox/` | the program that holds a sandboxed worker, for Linux and Windows, in a file named as a library (section 9, "The sandbox") | Rust |
| `rally-skia-<platform>-<set>` | `native/rally-skia/` | Skia behind Rally's own C interface, on macOS with Metal, with the licences of what is linked into it | Rust and Skia |
| `rally-platform-sqlite-<platform>-<set>` | `rally/platform/tools/build-sqlite.rkt` | SQLite with FTS5, built for one platform | SQLite's source |

The web page's program and SQLite come with `rally-web-page/` and `rally-search/`, two packages that a program adds when it uses them (#737, Marc 2026-12-30). Each is a folder with an `info.rkt` that names the
libraries' addresses, and depends on `rally`. The modules `rally/web-page` and `rally/platform/search` stay in Rally: they load without the package and name it when its library is wanted
(`rally/platform/private/optional-package.rkt`). So no path changed, the tests see both cases, and Rally's own modules are not spread over packages that must fit each other. `rally/sign-in` uses the person's browser and needs neither.

`rally-tools/native-packages.rkt` makes them, for Linux and Windows from any system and for macOS on a Mac. Each puts its
library among Racket's own as it is installed (`copy-foreign-libs`), where `host/native/accesskit.rkt`, `drawing/skia/library.rkt` and
`rally/platform/search` find it by name, and `rally/platform/private/sandbox.rkt` its program, after one that was built in the source folder (`rally/platform/private/built-file.rkt`, which a packaged program uses only for a file it carries). They are published with
a release, and `rally` depends on them by address (#338, #90). `rally/platform/private/native-set.rktd` has the set's number, its release
and the interface numbers of Skia's and AccessKit's libraries, for the loaders, the tool and the workflows; a test compares `info.rkt` with it (#460).
A library of the system's own is loaded by `rally/platform/private/system-library.rkt` and nothing else: `ffi-lib` takes a file of that name in the current folder where the system has none, and a program is started from any folder. Racket's `ffi/unsafe/objc` asks for a library that way itself, so on macOS everything of Rally's requires `rally/platform/private/system-objc.rkt` in its place, which has the process and Racket in the root folder while that module loads. A packaged program goes there before it loads anything, and stays.

A program requires `rally-kit/main` (#362). The layering test holds it to Rally's public modules. Its words are its own
table (`current-kit-words`).

Of `rally-racket-draw` (#353) a program requires `rally-racket-draw/pict`, `plot` or `lang`, each alone, since `plot` is slow to load.
The package does not depend on the libraries it needs, so an install leaves the folder out of what it compiles, and Racket compiles it
where it is used. A pict or a plot is drawn by
`racket/draw` on a bitmap of the display's own resolution and comes in as a picture; it never sees a `gfx`. `lang-source` keeps its
tokens in chunks with the lexer's mode at each end, and after an edit reads on only until it meets an old chunk in the
mode that chunk was read in.

**Planned** (13.3): font packages.

A program with no window requires `rally/text` (#413). It gives the text model from the same files as `rally/editor` does, which are
the only files of Rally's it loads; `rally-tests/rally-without-window-test.rkt` holds that. Both give the names of rich text, all of them,
since a program with a view also makes tables, changes them from its toolbar and reads them; only what fits a paste to its place is internal.
Decorations are in `rally/editor` alone. `history.rkt` has contracts for what a program gives; `state.rkt` records every keystroke through its
submodule `unchecked`, the same functions without them. The rest of the model has its contracts in `rally-text/main.rkt`, over
`model.rkt`, which has the same names without them (#465).

Rally's modules reach `rally-text` without contracts, through `base/text-lib.rkt` and `base/rich-text.rkt`, and `rally/platform` through `base/platform-lib.rkt`,
which names only what Rally itself uses: folders for documents' copies and settings, and how numbers and dates are written, which `rally`
gives a program too. Modules of the package require each other by relative path, so a checkout runs without being installed; in an
installed copy that is the same module as the one the collection's name gives, so a process has one copy of every struct.

Up to 0.13 `rally/platform` was the package `rally-platform`. Racket refuses to install two packages with one module, so the folder
`rally-platform/` stays as a package with no module, for those who have the old one to update to. It depends on the `rally` of its own version, so that an
older one is not left without `rally/platform`.

Packages of their own for the collections, with a catalog entry each, come with #389 and change no path.

### Layers

Each layer is a folder of `rally/private/`. A module requires only modules of its own layer or a lower one;
`rally-tests/rally-layering-test.rkt` reads that from the folders, so a new module is placed by where it is. A module of a
layer lives at `rally/private/<folder>/<file>`, as `rally/private/runtime/root.rkt`, with the root's parts in
`rally/private/runtime/root/`. In this document a module of `rally/private/` is named from there: `runtime/root.rkt`, or
`root.rkt` where there is only one, and `tree/subscribe.rkt` for what section 5 calls `subscribe!`.

| Folder, the lowest first | What |
| --- | --- |
| `base/` | values and helpers that draw nothing: geometry, words, the accessibility tree's roles, states and actions, the mapping policy for those words, which system the look and the keys are for, structs that may get more fields, work on other threads, what a word is, the door's format and its client, and the ways to the text model and the services |
| `drawing/` | the drawing layer, colours, fonts, icons, pictures, effects, transitions (section 6, "Motion"), themes and the shared look, text styles (section 11, C2), the layout of a paragraph (section 6), and the backend, `skia/` |
| `tree/` | elements, properties, the invoker, signals, actions, keys, semantics, what is dragged and dropped, the clipboard, what a text's decorations say (section 11, C2), what a host service is, and settings |
| `mechanisms/` | layout, element styles, input events, the accessibility tree, the tooltip, item and grid sources, menu bar data, dock layouts, a long text in rows, their heights and places, a text view's state, and what a program shows outside its windows |
| `runtime/` | the root (`root/`, its parts), what an element may ask of it, what an element shows while it changes, function views, reloading a running program, the kept accessibility tree and its sessions |
| `host/` | the headless host, the native driver and its backend interface (`native/`), and the backends `cocoa/`, `gtk/` and `win32/` |
| `paint-kit/` | the look resolver and the drawers that elements and controls share |
| `elements/` | the primitives: everything that defines an element type |
| `controls/` | the controls, composed from primitives |
| `description/` | interfaces as data, and the views that show them |
| `theme/` | the default theme and its imported tokens |
| `windows/` | the host facade, what a program does with files and printers, a tree as pages of paper, and the door for scripts |
| `entry/` | the test kit, the inspector, the prompt of a program that is being written, and what `rally` gives of drawing and looks |

Above them are the public modules, `rally/*.rkt`, which nothing in `rally/private/` requires but `rally/private/language/`: the language for interfaces
(`#lang rally`, and `rally/rhombus/` for Rhombus's notation; `docs/LANGUAGE.md`, #597) is made of `rally/main.rkt`, and nothing of Rally's requires it.

A menu is a control, but the root opens context menus, and a grid, a dock and a drawn menu bar open menus of their own. They ask the root for
its **menu service** (`root-menus`, `runtime/menu-service.rkt`, #457), a struct of procedures that whoever makes the root gives it (`root-set-menus!`). `open-window`,
and `make-root` and `make-headless` as `rally/element` and `rally/test` have them (`entry/with-menus.rkt`), give `controls/menu.rkt`'s `menus`. In a
root without one an element can still be a context menu, and a list of entries is an error that says what is missing.

The test checks more rules: beside the layers `rally/` has only the public modules; each other collection keeps to the table under
"Packages"; nothing in the repository, tests and tools included, requires racket/gui (GTK 4 cannot share a process with racket/gui's
GTK 3); and `controls/` defines no element type.

## 4. Elements and properties

### The element and its type

An element is one mutable struct (`tree/element.rkt`, whose parts are the modules of `tree/element/`, lowest first in its header, #599; `element.rkt` is the public module, under contract): a process-unique id (also its accessibility node id), its type,
a key for keyed views, parent and children, local property values, its resolved style map, states, dirty flags,
size and bounds, cached intrinsic size, whose code made it (`owner`, section 5) and, at the top of a tree that shows, its host (the root
that holds the tree, as a struct of procedures). The tree belongs to the interface thread.

An element type is an immutable descriptor, made by `define-element`:

```racket
(define-element dial
  #:properties (properties [value 0.0 paint accessibility #:contract (real-in 0 1)]
                           [on-change #f #:contract (or/c #f (takes/c (-> real? any)))])
  #:role 'slider
  #:focusable? #t
  #:intrinsic (λ (el) (size 48.0 48.0))
  #:paint (λ (el g w h) (draw-dial g w h (element-style-states el) (property el 'value)))
  #:on-event (λ (el e) (match e [(struct* pointer-event ([type 'pointer-move] [x x] [y y])) ... #t] [_ #f])))
```

The options are `#:properties`, `#:content` (the property a first positional argument sets), `#:intrinsic`
(natural size, side-effect free), `#:layout` (size under constraints; a panel places its children here),
`#:paint`, `#:hit`, `#:on-event` (the type's own handling of a routed event, `#t` when consumed), `#:focusable?`,
`#:role`, `#:states` (states the type adds, such as `checked`), `#:semantics` and the options beside it (section
7), and `#:out-of-flow?` (a popup: its panel gives it no room). It
defines `dial-type`, `dial?` and the constructor `dial`. Dispatch is a field reference, and tools can enumerate a
type's properties and hooks.

The constructor takes properties as keywords and children as positional arguments; `#f` children are dropped, a
non-element first argument sets the content property, and an unknown keyword is an error. Each value, or a
signal's current value, is checked against its property's flat contract, blaming the caller.

An option that does not exist is an error while the caller's module compiles, at the option, and the message names the one that was
meant (#346). The names come from the syntax of `#:properties`: a type, a list from `define-properties` and a constructor are bound to
what knows them (`base/option-names.rkt`), so `(append look-properties (properties ...))` and `(type-properties stack-type)` can be read,
and a control defined with `define-control` takes the names of its element's type. Applied, a constructor's name checks its literal
keywords and becomes a call of the procedure; anywhere else it is the procedure. Where the names do not show, or a keyword comes
by `keyword-apply`, the procedure refuses it when it runs. This is for constructors, not for `inputs` or the data forms.

The procedure is a `make-keyword-procedure` wrapper, of which Racket shows only `(arity-at-least 0)`. It carries its contract instead (`tree/constructor.rkt`, #34): a `->*` with every keyword, made
from the property table, which `value-contract` gives. It is not wrapped around the constructor, which checks each value
against the same property contracts itself. A control's own keywords are properties too, so `control-procedure`
and `define-control` make the same kind of constructor. The manual's entry for a constructor is made from it
(`rally/scribblings/constructor-entry.rkt`), so its keywords, contracts and defaults are the code's.

### Properties: three sources and context

A property is data (`property.rkt`): name, default, whether it is context, what a change invalidates (`measure`,
`arrange`, `paint`, `accessibility`, `style`) and a flat contract. Its value comes from the first of:

1. the **argument**: a constant, a signal's current value, or the element's own change to a property nobody bound
   (`set-uncontrolled!`, for a checkbox nobody controls);
2. the **element style**: the theme's rules for the element's type, states and style class;
3. the **default**.

`property-source` answers which source gave a value, for the inspector. **Context** (theme, direction, scale) is a
separate mechanism: set on a subtree and read by descendants. Layout hints (`#:grow`, `#:align-self`,
`#:grid-row` and the rest) are properties every element has and its parent reads. Applications never set a
property after construction; they change the signal they passed.

A property given a signal follows it: `bind-property!` observes the signal and sets the local value on each
change. Later values are checked against the property's contract too: one that fails is reported through the
invoker and the last good value stays (`check-bound-values?` turns this off). An element in no root follows nothing (section 5, "Lifetimes").

### The tree and invalidation

`append-child!`, `insert-child!`, `remove-child!` and `set-children!` change the tree; `invalidate!` marks flags,
and `measure` climbs to the root so the next frame lays out the path to it. Every mark tells the root, which
schedules a frame. Building, reordering and keyed reconciling are linear in the number of children (#131):
appends are constant time and join the child list when it is next read, `set-children!` is one pass in which a
child that stays keeps its layout wherever it now stands, and a subtree that joins the tree is marked in one walk
and told to the root once. `rally-tools/engine-bench.rkt` counts the work. `measure` climbs only to the nearest
relayout boundary, and the root lays out from there (#133; section 6, "Containing a change").

Nothing on a frame's path walks to the root for each element (#132). An element caches its context: the
inherited values set on its path, and whether it and every ancestor are enabled and visible. A cache holds while
a global epoch stands; setting an inherited property, `enabled?` or `visible?` anywhere, or moving a subtree,
moves the epoch on, and each element then makes its answer again from its parent's the next time it is asked. So
a read straight after a change is right with no frame between, and a root's thunk theme is still asked on each
read. A change that reaches a subtree marks it in one walk and tells the root once (`invalidate-subtree!`). Tab
order is one walk down, routing finds the target's origin once, the drawing theme is set only where a subtree's
theme differs, and elements in one state share one merged style map.

## 5. Signals and views

### Signals

`signal.rkt` is Rally's state (names adopted 2026-12-20):

| Binding | What it does |
| --- | --- |
| `(signal v #:equal? same?)` | a writable signal; a value that is the same (`equal?` unless given) is no change |
| `signal-ref`, `signal-set!`, `signal-update!` | read, set, update |
| `signal-peek` | read without depending on it |
| `signal-post!` | set from another thread: queued, and made on the interface thread as one transaction |
| `(computed thunk)`, `(signal-map f s ...)` | read-only derived signals; they record what they read |
| `signal?`, `writable-signal?` | predicates; `signal-set!` on a derived one is a contract violation |
| `(signal-observe! s proc)` | observe, until the result is called |
| `with-transaction`, `call-with-transaction` | changes inside notify once, after the outermost ends |

A Rally transaction batches notifications. It is not a Rackmac kernel transaction and has no undo. It is over when its body returns,
raises or jumps out. What the body started for later, such as a timer, a thread or a window with its events, keeps the parameters of
its maker but not the transaction: its changes are told at once (#750). The same holds for a computed signal's thunk and what it reads.

A change marks what depends on it; a computed signal recomputes only when something reads it, at most once for a
change, and after everything it reads, so a diamond is computed once and never sees a mixed state (#119).
Observers run through the one invoker, so one that fails stops no other (#135). A host looks for posted changes
at the start of its turn and before each queued thunk, and sets them; a post only wakes it (`set-signal-wake!`), so no flag
says whether a look was asked for (#511). `box-cas!` may fail for no reason on ARM, so whatever uses it tries again.

A computed signal keeps what it read. What it read keeps it only while it is held: while it has an observer, or something
held is computed from it (#280). So an observer hears until it is stopped, whatever the program keeps, and a computed
signal nobody observes is collected. A view's own observers do not hold (`signal-observe-weakly!`): a computed signal's
thunk often refers to the view, and a view that is dropped without a word must go with it.

### Views

A view is any function that builds elements. It is defined with plain `define`, local state is lexical, and
properties given signals follow them. There is no view value and no general reconciler (second design pass,
2026-12-20). Elements are created and discarded only by:

- `signal-view`: the child is made again from the signal's value; `#:keep?` keeps each child by value.
- `keyed-view`, over `keyed-children!` in `view.rkt`: a child whose key stays keeps its
  element and state (focus, caret, scroll); new keys build, missing keys discard; duplicate keys are an error.

```racket
(define (file-list files)
  (keyed-view files (λ (f) (file-row f)) #:key file-path #:gap 2))
```

### Lifetimes

An element is attached while a root holds its tree, as the window's tree or as an overlay (#31).

- **What Rally follows for it**, a bound property's signal and a keyed view's list, is observed only while it is
  attached. That starts and stops inside the change to the tree, and an element that joins catches up with its signals
  before it is laid out. A pane behind another tab or a closed popup's content therefore costs a signal nothing, and an
  element that is gone leaves nothing on one. The other side of it: a property of an element in no root is what it was.
- **What an application ties to it** goes through `while-attached!`: a procedure that runs each time the element joins
  a root, under a custodian that is shut down when it leaves, and that may give a procedure to call first. Both run
  once the frame's layout is done, through the invoker, so a move within a frame neither stops nor starts anything and
  application code never runs inside a layout. `place-view`'s thread and an open popup's overlay are tied this way.
- A host calls `root-close!` when its window has closed. For a root dropped without it, Rally's own observers still hold
  their elements weakly.
- An element is in one container, and an error names both when a second is to take it (#63). In a view's new inputs an
  element may stand elsewhere than before, and moves.

- **`subscribe!`** (`tree/subscribe.rkt`; #140) hears any Racket event for as long as its element is in a root. A
  thread waits for the event and the callback runs on the interface thread. Each value taken is heard, in order; at
  most 100 wait for the interface thread, and beyond that the source is not asked for more.
- **`task-view`** (`controls/task-view.rkt`; #140) shows the result of work on a parallel thread, with a view for the
  meantime and one for a failure. A new input, or leaving the root, shuts the run's custodian down. Each run posts to a
  signal of its own, so an answer that was already on its way when the run was cancelled reaches nobody. What the view
  shows is computed from the last finished run and the input there is now, so a result is never shown for another input.
  Arriving items run their work the same way, through `base/parallel-work.rkt`. It kills the threads before it shuts
  the custodian down: on Racket 9.3 the custodian alone can stop the whole program for good (#396). For the same reason
  the work's custodian is not below its caller's; a watcher stops the work once the caller's is shut down. All of Racket waits
  while a parallel thread stops, so a text's completions, which are stopped as the person types, use an ordinary thread.
- Threads are killed as a matter of course here, so nothing an application's thread calls may hold a lock while it
  runs: `signal-post!` and the native host's queue swap a box whole.

### Views from other code (#411, #412, #461)

A program that shows views it did not write gives each such part an owner (`tree/owner.rkt`): a value with a name, a custodian and a
limit for one call. This is protection against mistakes and none against an attacker, since all the code is in one process.

- **Whose code runs** is a parameter that only `run-as` sets, with the owner's custodian. What is made while an owner's code runs keeps
  the owner: an element, inputs and the element made from them later by whoever shows it (#645), an action, an observer, a computed signal, a timer (through the settings it is given with), an overlay's
  `#:on-dismiss`. Rally calls it as the owner's again, and the program's code that an owner's code sets off, such as an observer of a
  signal that both have, runs as the program's. Nothing of a closed owner's is called.
- **A type's hooks** (layout, paint, semantics, events, drags) go through the invoker when the type is not Rally's own, which
  `define-element` of the public module marks, or when the element has an owner. Rally's own types in a program's own view are called
  directly, so a frame costs what it did. A hook that fails gives way to what there was: the last layout with its children put back, the
  last painting, no semantics, an event not taken.
- **`owned-view`** holds such a view. It is marked as an edge and clips. What Rally looks up by name in the tree (a label's target) stops at
  an edge, and so does an event that an owner's code fires.
- **What an owner's code reaches** (`entry/reach.rkt`) is decided by who asks and not by what is asked for: `element-parent` gives the
  program the parent, and an owner's code nothing beyond its edge. The functions that lead out of an element are wrapped there for the
  public modules only, with the contracts they have, so Rally's own modules pay nothing, and a control in an owner's view opens its
  popup as anywhere. What sets something for the whole program calls `check-program` where it is defined.
- **Ending a call** (`tree/invoker.rkt`, `host/native/watchdog.rkt`). A thread cannot be made to leave Rally's own code half way without
  leaving the tree half changed, and killing the interface thread ends every window. So the loop holds breaks back, and a call through the
  invoker lets them in; what Rally does on behalf of the called code, a property set or a signal settled, holds them again
  (`unbroken`), but for the application's code that this calls in turn. The watchdog then breaks the thread in the one call. It is marked
  as ended, so it answers its default whatever the invoker does with the break, and a break that comes too late for its call is taken up
  as the call returns. Calls that wait for a loop inside them, as for a dialog's answer, are not at work and are not timed. A foreign
  call that does not return cannot be ended.
- The watchdog has two limits: the turn's, for which it calls `current-watchdog-action`, at first a report; and each owner's, over which
  the call is ended too. It looks as often as the shortest limit, so a call ends after between one and two limits. Reading the clock at
  each call would cost every callback.

- **Pastes** (`tree/paste-check.rkt`, #503). Every paste into an element goes through `paste!` (`elements/paste.rkt`), which asks the
  program's check first, with the element and who asked. That is one value for the program and no parameter, since a window or a timer keeps the
  settings it was opened or given with. The person is never told from the program by what code says of itself: where input comes in
  (`root-key!`, `root-pointer!`, a host's menu, assistive technology) it is marked as input, unless an owner's code is behind the call,
  also through the program's code (`owner-behind`). The system's key for Paste, or a chosen action that is Paste and is called so, then
  marks the one element that hears of it, for one paste. A button of an owner's takes the mark off, and so does a turn of the loop
  inside a callback. The door marks nothing, so its pastes are the program's.
  Direct calls of the clipboard's procedures are not asked about, and an element without an owner cannot be told from the program's own.

Which of the clipboard, files and notifications an owner's code may use is not decided here: code that needs holding goes into a process of its own (section 9, "Extensions"), which has none of them.

## 6. Layout, styles, input and the frame

**Layout** (`layout.rkt`): single-pass box constraints. A parent calls `layout-child!` with constraints, gets a
size, and calls `place-child!`; edges, not sizes, are rounded to device pixels. A cached, side-effect-free
`intrinsic-size` serves auto tracks and leaves. Height for a width is what `layout-child!` answers under a
bounded width. An element that can be narrower than its natural width says how narrow (`#:min-content`,
`min-content-width`), and what would hand out more room than it has takes width back from those: a row whose
children do not fit, a grid's auto columns, and a scroll area that goes both ways (#217). A wrapping label has a
minimum, and so does `wrap-row`, a row that goes on in a new line when a child does not fit (#216). `size-under` asks what
`layout-child!` would answer and lays out and moves nothing for it: a scroll area that has a bar asks whether its content would fit
without, and lays it out once, beside the bar. An element keeps the size it had under the constraints before these, so in a list where one row changed the question
goes into that row alone (#686). Where a program's own hook would have to run for it, there is no answer, and the content is laid out both ways. Panels: `row` and `column` (one element type, `stack`, with gaps
and `grow`; start and end, so `'rtl` reverses a row), `wrap-row` and `grid` (pixel, auto and fractional tracks).

**One look, with touches of each system** (decided by Marc 2026-12-23). Rally has one look, its own, on macOS, Windows and Linux, and
takes from each system what a person there would miss. A touch is a role or a metric that `rally-theme` sets from `#:os`, so no control
asks which system it is on. The system itself is a host capability (`host/native/backend.rkt`): when the host starts it sets
`current-host-os` and `current-key-os`, and a test backend may stand in for another system. `drawing/theme.rkt`, `tree/keys.rkt`,
`theme/default.rkt` and `elements/menu-strip.rkt` read those, and do not call `system-type`. A painter reads every size from the look
or the theme, with no private fallback: a list's row takes `list-row-pad`, the list `list-pad`, and a dock strip `dock-strip-pad`.
A drawn menu bar whose look has no size takes the theme's menu-bar height, title height and title padding, so a theme with no rules still opens a window.
The first is the selected row: in the list with the focus it is `row-selection`, the solid accent on macOS and
the paler `selection` elsewhere; in any other list it is `selection` everywhere. The menu bar's measures were such a touch already.
Windows has one more (Marc, 2026-12-24): the focus ring is near black with a white line inside it, or the other way round in a dark scheme (`focus-ring`,
`focus-ring-inner`), so that it shows on any ground. macOS has two of its own (#437): a compact control is 28 high, Apple's default, and the
focus ring is 3 wide and touches the control (`focus-width`, `focus-gap`), as AppKit's does, which was measured on macOS 26. AppKit's is the accent at
half its strength, about 2.3 to 1 on a light window; Rally's is the accent at the strength that shows at 3 to 1 or better, with any accent (Marc, 2026-12-25). Elsewhere, in high contrast and in a theme that names neither, the ring is the accent's, in one
line. The ring of a text and of a grid's active cell is the accent's on Windows too: it says where typing goes (`typing-ring`).
A list or a tree has a ground (`surface`) and a thin border (`stroke`), and a line under its column headings. A row under the pointer is `row-hover`, told from that ground; `subtle-hover` is flattened onto the window, and in a dark scheme it is nearly the list's ground. A disabled accent button
keeps a disabled accent ground (`accent-disabled`). A check box, a switch and a radio button have rounded corners on their focus ring,
a little padding between the ring and the text (#438).

**What tells one thing from another** (#420). What is selected has a ground of its own, never the one that is under the pointer. A standard
button has a fill that shows on the window and on the surface; a quiet one has no box, and is in the accent, so that it is not taken for a label. What is
switched on, as a toolbar's button, is tinted (`selection`, with `accent-on-selection` on it), and only a window's main button is filled with the accent. The chosen
tab lies on the window as a card (`surface`), with a mark as wide as the tab. In high contrast, where all grounds are one colour, lines do what fills do elsewhere
(`high-contrast-rules` in `theme/controls.rkt`, and the effect `control-line`). A `list-view` with `#:row` draws a selected row on `selection-ground`, the part
`selected-view`, because the elements in the row keep their own colours.

**Themes and element styles** (`theme.rkt`, `style.rkt`, `theme/`): a theme is an immutable value of colour
roles, effects, fonts, a type ramp, metrics, axes (scheme, density, OS, reduced motion, primary modifier, dialog button
order) and one element style per element type. An element style is an ordered list of rules; a rule matches on
states, part and style class only, and the last match wins. A style or a class that an application gives and the theme has
no rules for is logged once for each theme, with the names there are (#321); it is no error, since a frame is being drawn and
a theme set later may never have heard of an extension's style. `resolve-look` is pure and memoised, so elements in
one state share one map. Lookup never walks to another element type. The default theme has a look of its own, round and with filled
controls (chosen by Marc, 2026-12-29), over the structure of Fluent, with
tokens imported from a pinned Avalonia release by `rally-tools/import-fluent-tokens.rkt` and icons by
`rally-tools/import-fluent-icons.rkt`; licences are in `THIRD-PARTY-NOTICES.md`. Rules are written with `element-style` or
`define-element-style`; `style-rule` builds one at run time.

**Families** (`theme/families.rkt`). A theme with another face is data over the same mechanism: a `theme-family` has three or four colours for
light and as many for dark (`window`, `surface`, `text`, and an `accent` of its own if it wants one), and where it wants them, metrics, effects and
rules. `rally-theme` and `system-theme` take one as `#:family`; what they do otherwise stays the same: density, the system's touches, the type ramp,
motion. `theme/colors.rkt` works out the other roles from the few, and moves a text or an outline that could not be read until it can, so a
family is legible whoever wrote it. A role that a family names itself wins, and is its author's to check. Rally's usual look is a family as the others are, `rally-family`. All that come with Rally have an accent of their own; one without has the person's, and `system-theme`'s `#:accent` wins over both.
High contrast leaves the family out as a whole, since a person who asks for it has asked for its colours. The axis `family` holds the id, which is what a
program keeps in its settings; `rally-kit/theme-picker.rkt` chooses one. The contrast matrix in `rally-theme-test.rkt` covers each family that comes with Rally.
Corners are metrics (`radius-sm`, `-md`, `-lg`, `-overlay`), and `radius-mark` is a check box's, at most 5, so that it never looks like a radio button.

**What a style may name** (#357). A type declares its parts, and the states and properties of its own that a style may use, with
`define-element`'s `#:style-names`; a control that has an element style of its own (`'checkbox`) does with `define-style-names`. Either
binds a compile-time value to `slider-style-names`, beside `slider`, and `(element-style #:for slider ...)` reads it, so a
misspelt part is a syntax error for another author's type as for Rally's. It is a name of its own, and `slider` stays an ordinary
variable that `dynamic-require` and live redefinition can use. Without `#:for` a style may name what every element
has: the states the root sets, the look properties (`tree/look-properties.rkt`, one definition for both phases) and a few of
every element's properties. What a rule gives as a value is a name in a theme, which exists only at run time: `make-theme`,
`theme-refine` and `theme-set-control` check that the theme has every role, metric, type role and effect that the rules
name, once, and raise with the names there are. A type's own property is left alone there, since its symbols may mean anything.
The default theme requires the controls' modules for the names. Gap: a theme's axes have no schema.

**A part's drawer** (#356). `draw`, a property of a part's rules only, is a procedure `(g x y w h look)` that draws the part in
place of the type's painter. It travels in the part's look, so a painter that is handed looks needs nothing more:
`draw-look!` in `paint-kit/base.rkt` calls the look's drawer, or the painter's own, and `draw-part!` is the same for an author who
has the element. A drawer gets a rectangle and a look and nothing of the element, so structure, layout, hit testing, keys and
semantics stay the type's. What is inside a box is a part of its own (`mark`: a check, a knob, a dot), since a drawer
for the box could not know where it goes. Every element has the part `focus-ring`, whose rules go over the look of what
the ring goes round. A part that is text or an icon has no drawer. `backdrop` in a style draws a whole element. The theme
checks that both are procedures of the right number of arguments when it is made; `same-theme?` compares them by identity.

**Paints, shadows and opacity** (`paint.rkt`, #21, #260, #261). A paint is a colour or a gradient, and a shadow is
CSS's: an offset, a blur, a spread and a colour. Both are immutable values, whose colours may be roles.

- A theme names them as its *effects* (`make-theme`'s `#:effects`); `theme-value` turns a name, or a value with roles in
  it, into what is drawn. A background and a border take any paint. Text, icons and single lines stay one colour.
- A gradient runs over the box of its shape, or over a number of pixels from one edge, so that the shade along the
  bottom of a button is the same at every size.
- `shadow`, `shadow-radius` and `opacity` are properties of every element, so an element style can set them by state, and an
  application can on anything. A shadow follows the type's `#:outline`, which is a button's box where the button is taller than it.
- A gradient may also go from any point to any other, or be an oval, turned, whose colours start at a focus, and go on past its last stop (#658). Its
  places are fractions of the shape, or of the surface (`#:units`), which is what a drawing with one gradient over many shapes needs. The rule that says
  what is inside a path is the path's own, so a fill and a clip cannot differ.
- `call-with-mask` shows a group through what another drawing leaves (#658): by its alpha, or by its lightness. The library draws both on layers. On
  a page the masked part stays text and shapes; a mask by lightness is a picture of 300 dots to the inch there, since Skia's PDF masks by alpha alone.
- A shadow is a rounded box blurred three times by a box blur, which is near a Gaussian. What is between the corners is
  the same all along, so one small image, kept by its blur, corners and colour, is drawn as nine pieces at any size: a menu
  that grows a row blurs nothing. A menu's shadow of 220 by 300 takes 2 ms at 2x, and the blur 10 ms, once.
- `opacity` is of a group: the subtree is drawn on an image of its own and laid down once, so what overlaps in it does not
  show through. That costs an image as large as what is repainted, about 5 ms for 220 by 300 at 2x and 60 for a window:
  it is for a part of a window, not for all of one.
- A shadow is outside its element's bounds, which is all that damage knew. The root keeps the few elements that have a
  shadow or are not opaque in a table. When one changes, moves, comes or goes, by itself or with what holds it, its shadow's extent is
  damage too, cut by whatever clips the element; and a paint goes into an element whose shadows meet the damage though its
  bounds do not. A window with none pays for an empty table. `rally-tests/rally-effects-test.rkt` makes random changes and
  compares each frame with one painted whole.
- A type whose painter draws outside its bounds says how far with `#:overflow`, by its state and style (a ring round what
  has the focus, #272). The same table holds it, so damage, a repaint boundary's clip and a group take it in.
- A control's size is its box's, and its focus ring is drawn outside it by that same rule (`ring-overflow` in
  `paint-kit/base.rkt`, #272). So boxes, labels and headings in a column share an edge, and a `#:gap` is what shows between two
  boxes. What `#:overflow` allows also shows past a container that clips, on each side where the control's own box ends inside
  it (#319): the outermost such container draws that part once its content is painted, and hits, layout and the content's
  clip stay as they are. The window's edge still cuts a ring, so controls there need a padding of `focus-margin`.
- A recorded list has both as operations (`shadow` and `opacity`), so a later backend draws them its own way.
- High contrast has no shadow and plain outlines, by its effects and not by a test in a painter. The default theme uses
  them lightly: an outline for buttons, a shadow for menus, lists in popups and tooltips. One rule in a theme turns a
  popup's shadow off. A popup on a native window of its own has it too: that window is larger than the popup by the
  shadow's reach, and the backend leaves those margins out of the popup's place and its input (#330).
- A transition may cover them ("Motion" below). A gradient is in the look a painter reads, like any colour. The root draws
  shadows and opacity itself, so it moves them itself, with the same step (`drawing/on-the-way.rkt`), and runs no painter
  for it.

- **Filters** (`effect.rkt`, #358, #263): the property `effects` is a list of immutable values from a closed set, or the
  theme's name for one: `blur-filter`, `saturate-filter`, `tint-filter` and `fade-filter` change the picture of the element and all in it, then
  `shift-filter`, `scale-filter` and `rotate-filter` move it. A fade is folded into the element's opacity. The root's one table holds them with the shadows,
  and one display list operation, `layer`, draws them. Layout knows nothing of them.
- What a blur or a matrix touches is painted as a whole: a change anywhere in it damages all that the outermost such
  element shows. A point goes back through the matrices for hits and events, and what assistive technology, a popup and an
  input method are told goes forward through them (`element-shown-bounds`). A focus ring in a filtered element is cut
  by a container that clips.
- **A kept layer** (#303): while an element's opacity or filters are on their way, its layer has a keeper, and the backend keeps
  the picture. Each frame records the element's list again, from the painters' kept lists, and compares it with the last;
  the picture is drawn again only when they differ. When the motion ends the keeper goes, and the picture with it, so
  there are never more kept pictures than moving elements. A kept picture has the window's scale; one that has stopped is
  drawn at the size it shows, so its text is sharp.

- **Materials** (`material.rkt`, #262): a `background` may be glass over what is painted under the element: a blur, a
  saturation and a tint, always with a plain fallback. `material-shown` alone decides between them, by high contrast, reduced
  transparency (`system-look`), the backend's feature `blur`, a popup of the host's, which has nothing under it, and a window
  with three frames in a row over 40 ms. The root lays the glass and tells the painter through the look, which then has no
  background; `theme-value` of a material is its fallback, so a painter that knows nothing of glass is right too.
- Glass reads what the frame holds, so damage that meets a pane, or three sigma round it, grows to all of that (`with-glass`).
  Glass in a group or a layer finds only what is drawn in that. The default theme has it behind a dialog only.
- A material that is a name is the system's, of what is behind the window. It is a host service (`tree/backdrop.rkt`): the
  root clears the element's box in the frame, whatever was painted there (operation `clear`, a backend's feature), and after
  each layout tells the host the boxes when they changed. macOS lays an `NSVisualEffectView` under each. An overlay inside
  the window has the fallback, since a hole to the desktop over the window's own content would look broken; so the default
  theme leaves menus plain, which would otherwise look one way inside the window and another past its edge, and has a
  style `'sidebar` for a program's panels. Windows waits for a way to present with transparency, Linux for GTK.

**Input** (`input.rkt`): host-neutral transparent structs: `pointer-event`, `wheel-event`, `gesture-event`, `key-event`,
`focus-event`, `text-event` (an input method's composition or commit), `edit-event` (Copy, Paste, Undo and the like,
chosen from a menu, #83). Hosts normalise once: a wheel's
notches and a trackpad's pixels both come as steps of `wheel-step` pixels, or parts of one, and everything that scrolls
scrolls by pixels (#267, #268); the root routes to
the target and bubbles through ancestors until a handler answers `#t`. That protocol is for element authors.
Applications pass actions, bind keys with `#:keys` (a key to an action or a thunk), and give `#:context-menu` a
list of actions. An action that is a standard editing command says so (`#:edit 'copy`): a menu offers it to the
element with the focus first (`root-perform!`), and runs the application's own procedure when no element takes it.

An event may get more fields later, so it is matched by field, `(struct* pointer-event ([type 'click] [x x]))`, and made
with a function that takes keywords (`make-pointer-event`). One matched or made by position does not compile, and the
error says what to write (`base/event-struct.rkt`, #360). The host's `host-pointer`, `host-wheel` and
`host-gesture` are the same. A pointer event has the device, which finger or pen, and the pressure; a wheel event has the
phase of a scroll: `'began`, `'changed`, `'ended` for the fingers, then `'momentum` and at last `'momentum-ended` if it runs
on. A gesture event is a pinch, a rotation or a swipe the system recognised (`root-gesture!`), and tells what changed since
the one before.

macOS and GTK say the phases and send the gestures (#360, #383), and GTK tells fingers and pens (`host/gtk/pointer.rkt`). macOS
itself lets a scroll run on; GTK leaves that to the toolkit, so its host makes the `'momentum` events.
Pens on macOS are planned.

**Fingers** (`root/fingers.rkt`, `mechanisms/touch.rkt`, #383): every pointer that is down has a contact by its id, so two fingers press
two things. What a finger means is not known when it comes down, so what it is on looks pressed and is told of the press only
once it is a tap, a hold where no context menu opens, or a move that nothing scrolls by. A move that way of an element with
`#:pans` (a scroll area, a text view) scrolls it, as wheel events with a touchpad's phases, and the root lets it run on. A hold of half a second opens the
context menu. An element hears one finger at a time, and two fingers are not a pinch yet. A pen is a mouse with a pressure.

**The root's modules** (`runtime/`, #456). `root.rkt` is what hosts, tests and tools require, with the contracts. `element-services.rkt` is
what an element's author gets of it: the focus, overlays, time, the theme, commands and hooks. `elements/`, `controls/` and `paint-kit/`
require that one. The work is in `root/`, a module for each part, from the struct (`state.rkt`) up to a root made and closed
(`open.rkt`) and its frame (`frame.rkt`); `root.rkt` lists them. None requires a later one, so what would go back up is a
value that the later one sets (`set-root-made-hook!`) or that a host gives it (`root-set-menus!`).

**The root and the frame** (`root.rkt`): one root per window holds the tree and runs a frame in phases, each
skipped when clean: style, layout, damage (at most six rectangles), then the accessibility update. Handlers only
mark things dirty, so no observer sees a half-updated tree. What a layout finds must happen and may run application
code, as when the dock moves the focus, waits until layout is done (`element-after-layout!`, #185): a change made to
an element while it is being laid out would be lost with its flags. The root also finds the pointer's shape (`root-cursor`, #64): the element under the pointer says it, by its
`#:cursor` or its type's, or its nearest container that does, and what is pressed keeps its own; `'none` hides it, but not
under an open menu, which the pointer is needed for (#493); the driver hands each change to the backend. The root also owns focus (Tab order, roving groups,
focus return, and whether it shows its ring: `'focus-visible` while the person uses the keyboard, not after a press, #269), pointer capture, the overlay layer for popups, menus and tooltips, context menus, key hooks (a
drawn menu bar's shortcuts run before focus), time (`root-tick!`, deadlines) and the caret rectangle for input
methods. An element that leaves the tree loses the focus, the hover and the pointer capture once the frame's layout
is done (#157), so no container has to repair them; one that only moves keeps them. An element may be given the focus
before the frame that adds it (#166): it has the keys from then, and loses them if that frame does not add it. A popup
that closes ends a press only if the pressed element was in it (#178), and then the element is pressed no more; a
press elsewhere goes on, so a tooltip that goes away does not interrupt a drag.

**Drag and drop** (`drag.rkt`, #16): the root runs every drag, so a view only says what a press on it drags (`#:drag`) and
what it takes (`#:drop`). A press becomes a drag once it has moved 5 pixels, unless an element claimed it for itself
(`claim-press!`: a text's selection, a divider, a scroll bar). The press ends then, with no click. The target is the nearest element
under the pointer that takes the data; the state `drop-target` is on it. A drag that leaves the window is offered to the
host, and one from outside comes in by the same procedures (`root-drag-over!`, `root-drop!`), so a target cannot tell them apart
and needs no code of its own for either. The driver hands a drag that leaves to the backend (`window-begin-drag!`) and answers each
`host-drag-over` with what the target says (`window-answer-drag!`). The OS wants that answer inside its own callback, where no
application code may run: a backend waits a moment for it where turns can be given (`turns.rkt`), and otherwise gives the last
one, which the next move corrects. GDK takes the answer whenever it comes, and is told what a drop did once the driver has done it,
so `window-answer-drag!` comes for a drop too. What is dragged is a `clip`, the clipboard's value with its forms, and a
value that stays in the process. A target knows the forms at once (`drag-data-forms`), has the text and the files at hand, and
asks for the rest as of the clipboard (`request-drag-data`), since the data may come later: files that Mail or Photos only
promised are written once they are dropped (#293). On Windows Outlook and others promise them as a list of names (`FILEGROUPDESCRIPTORW`)
with the content of each by its number, as a stream, a storage or memory (`host/win32/promised.rkt`, #577); a name is made safe before a
file has it, and no path among them leads out of the folder. Over a window of the same process the drag is the original one, value and all. The dock's tabs are dragged this way; where a pane would go stays the dock's geometry.

**Drawing** (`gfx.rkt`): about 25 stateless calls (fills, strokes with ends, corners and dashes of their own, paths, images, clips, a clip of a path, translation, a turn and a scale, text). They draw
nothing: each is kept as an operation of a display list, plain data. One value, a `drawing-backend`
(`drawing/drawing-backend.rkt`), does everything a rasteriser does: it shapes text, lays a list on a frame, reads and writes
pictures, and writes a PDF or an XPS document. `drawing/current-backend.rkt` has the one in use, Skia's (`drawing/skia/`), which turns a list into numbers for a library of
Rally's own (`native/rally-skia`), which draws on the processor or on the Mac's GPU. Without the
library nothing can be drawn, and requiring Rally raises an error that says so. It is opened when it is first asked for, so
`rally/private/description/describe`, and a module that compiles with it, need none (#428). Each element has a display list (#134): the root runs an element's painter on a
`gfx`, keeps what it drew on the element, and replays it for as long as the element is clean, so damage
that passes over an unchanged element runs none of its code. A painter runs again when its element was marked for
paint, when its layout ran, or when an ancestor's painter ran after its own, since an element may draw by what is
above it (a label takes its button's look). An element that draws with its parent's look is marked for paint when the parent is, unless it is marked already, so its list is not kept after the parent has changed and then been clipped away before it painted. So a painter may read its element's properties, states, data and
style, and its ancestors' properties, states and style; when anything else it reads changes (an ancestor's data,
a model, a box), the element must be marked for paint. A layout
that ran re-records its own element without making the elements inside it draw again. A text layout's drawing
is one operation of the list.

An element that draws many parts that change apart may ask to be damaged by difference (`#:damage-differences?`,
#183). Marked for paint, it damages nothing at once. When the frame's layout is done the root runs its painter,
compares the list with the kept one, which is what is on screen, and damages where the two differ
(`drawing/display-difference.rkt`). Two clips that are alike are compared by what is in them, and an operation that
does not say where it draws counts as all of its clip, so the painter gives each part a clip of its own, and once a whole clip differs nothing more in it is compared; a replay
passes over the clips that lie outside the damage. The text view draws its rows so: a key repaints its row, a moved
caret two slivers. The grid does so too (#644), and keeps the list of each row beside the text, kind, alignment, style and selection it was
painted with, relative to the row's top: a row where these are the same is not painted again, wherever it has been scrolled to. A row with a
border, a merged cell, a program's own drawing, a text over its neighbours or the open editor is painted each time, since it goes by more
than its own cells. What holds for all rows (looks, theme, scale, widths) is compared once. The rows are not elements, so the element tree, hit testing and accessibility do not see them.
An element that is hidden keeps no list, since something else is then on screen in its place. A move is still damage
where the element was and where it is. Damaged rectangles that touch are joined only when that adds little: a scroll
thumb's strip beside a row stays apart.

Painting through a clip gives the pixels painting without one would, so what is on screen does not depend on which
rectangles it was painted in (#188, #191). A few rules see to it. An image's surface starts `'aligned`, and a smoothing
mode ends with the clip or translation it was set in. And
`root-paint!` lays the ground of each damaged rectangle as it paints it, since two may overlap, and only where the first opaque
fills of what is painted leave it to be seen (`drawing/covered-ground.rkt`, #747). Skia reckons a
smoothed edge from where the clip's bounds cut the shape, so on pixels in memory `native/rally-skia/src/frame.rs` holds the clip
itself: it lays it round one drawing at a time, as a region with the bounds of the whole canvas. Its paints of one colour
give it as a shader, which keeps Skia from the older way of drawing it has on Windows and Linux, where an edge is rounded otherwise in runs than in pairs. What is left is 1 of 255 in a pixel, seldom, of a picture that is turned or scaled.
That a clip leaves no trace is also what lets a repaint of 4 million pixels or more be drawn on several cores, a band of rows each (#759). A frame list is gone over once before that, so that the threads only read what they share. An opaque box on whole
pixels has no edge to round, so it is filled without a shader.

A picture shown at less than half its size is drawn from smaller copies of itself, which it keeps from then on (#759).
Pixels have no colour space and are taken for sRGB, so a file is turned into that when it is read (#761). Skia keeps up to 32 MB of drawn letters, not its own 2,
which a window of Chinese text at two pixels to a unit overflows (#760).

An element that does not clip shows children that its layout put past its edge. `layout.rkt` keeps which those are
(`overflowing-elements`), and the root counts them where it reckons what an element shows: in its damage, in whether a paint goes
into it, and in the box its filters are laid on. Damage takes whole pixels, since what is drawn on part of one changes it.

An element draws below its children. A type may also draw above them (`#:paint-over`, #277), for what they must not cover: a
list's mark of where a drop would go. That is a second list, made by the same run, compared and replayed like the first.

`rally-tests/rally-damage-difference-test.rkt` compares the window with one painted whole after each kind of change, and
`rally-tests/replay.rkt`, in four parts
(`rally-tests/rally-replay-check-1-test.rkt` to `-4-test.rkt`), runs the other headless suites and, after every paint, compares each list kept in the window with what its painter
draws at that moment, so a control that changes what it draws and marks nothing fails there. Display lists are internal; tests read them as text
through `runtime/display-list.rkt`.

A frame (`frame`, in `drawing/drawing-backend.rkt`) is what a window, a popup or a picture is drawn on: pixels in memory, or a
texture on a GPU of a kind that the window backend lists in `frame-kinds` (#372). A window of another size needs another frame, and `make-frame` may give that the memory of the one before, so a drag of
the window's edge does not take memory for all its pixels at each step. The backend's `paint` answers `#f` when a texture is lost, and so does the host's `window-present!`; the driver then
paints all of it again in memory and goes on there.

On Linux and Windows the driver draws on memory that the host gave (`window-pixels!`, and `pixels!` for a popup, #765), and the host shows it from there, so a finished frame is not copied and the window is held once. On Linux the
nodes of GTK's drawing read their strip of it when GTK draws them (`host/gtk/strips.rkt`); on Windows it is the bitmap that Windows copies from (`host/win32/surface.rkt`). What the window shows meanwhile may have no part of a frame that is half drawn. It has none: Skia
draws a frame in one call, and both systems ask for the picture on the thread that dispatches, never during that call. When the size changes, the old picture stays until the new frame is presented: Windows has another bitmap for the
new one, and on Linux Cairo makes a copy for the nodes that GTK still has as their surface goes. When a window or a popup closes, its memory stays until the next turn of the driver, which may be drawing just then. A frame on other memory is copied, as before.

On macOS the kind is `metal` (#374). Skia draws on a texture, and `host/cocoa/present.rkt` has the GPU copy the damage into the
memory of the IOSurface that Core Animation shows, so nothing is read back and the rest of the presenter is the same for both kinds.
The interface thread waits until that copy is scheduled, not until it is done (#432): from then on the system holds back whoever reads the surface.
So a copy that failed is known at the next one, and the driver goes over to memory then.
The backend and the host share a device and a command queue (`drawing/metal.rkt`), which keeps the copy after the drawing. The
first frame for a window decides whether the process uses the GPU, and the log says which (#375): it does not with `RALLY_GPU=off`,
without a Metal device, or when Skia cannot use the one there is. A GPU that is lost is not tried again. Pictures, PDF, the
headless host and a frame larger than 16,384 pixels a side are always drawn on the processor.

**A window that nobody can see** (#430) is minimized, covered or in another space. AppKit says so (`windowDidChangeOcclusionState:`), and the host tells the driver by `host-seen`. The driver lets the frame go, and the host the surface that isn't shown.
The surface on the layer stays, so that Mission Control and the first moment after the return show the window as it was. The tree has its frames as before, without the painting, and is painted whole once the window is seen. The other hosts don't send this.

**Planned** (13.3): a few kept layers.

**A table that sorts and is edited** (#678) is three hooks of `grid-view` and a control over them. `#:sorted` and `#:on-sort` are `list-view`'s (`elements/sorting.rkt` has what the two share). `#:check-edit` is asked before an edit is told;
a wrong text stays as the draft, with what is wrong, through a press elsewhere and a loss of the focus. `#:choices` opens a menu in place of the editor. `controls/record-table.rkt` puts `base/record.rkt`'s declaration under them, one way as `record-form` does.
Its order is a list of keys: an edit never moves its row, since a person who types down a column would lose the next cell; a heading orders the rows anew, and so do records that come or go.

**Text layout** (`text-layout.rkt`, #149). A paragraph is laid out into lines of grapheme clusters, each with its
place, width and direction, as immutable data. The caret, a click, a selection's rectangles and a step of the arrow
keys are pure functions over that data, so they are right in any script and agree with one another.

- What needs a font engine is the drawing backend's `shape`: it gives the glyph clusters of each line, and a handle that only
  that backend draws. Skia's is `drawing/skia/text.rkt`.
- In a display list a text is one operation: the shaped text, a line's number or `#f`, a place and an ink. Shaped text
  (`drawing/shaped-text.rkt`) is equal to another made from the same runs, width, direction and indent, so lists are
  compared as data. It holds no colour that all its runs share; the operation does, so a new colour shapes nothing again.
- A layout is drawn by the backend that measured it. In a PDF the text is text and its fonts are embedded, and a search finds
  a word with a ligature, as the ffi of "office" (#202). Skia
  has no first-line indent, so its library lays out such a paragraph as two, its first line and the rest (#377).
- A flow asks a decoration source that is a procedure about blocks of 1,024 characters, once each, and answers the
  smaller ranges it needs from them: a source may read a whole line to answer, and a long line is asked about often.
- Grapheme boundaries come from `rally-text` everywhere, not from the drawing backend, whose rules may differ, as Pango's did in Indic scripts: the
  pure models and the drawn caret stop at the same places. A ligature's width is shared among its characters.
- A position where two directions meet, or where a line wraps, has two places. The view holds which, its *affinity*;
  the text model does not.
- The arrow keys follow what is drawn on macOS and GNOME and the reading order on Windows
  (`current-caret-order`).
- Every control draws its text with it (#164): labels, buttons, list rows, menus, menu titles, tabs, grid cells and
  tooltips as well as the text field, through `look.rkt` (`text-size`, `fit-text`, `draw-label!`). `gfx.rkt` has no
  text calls. Text too wide is cut between two characters as the reader sees them, at the end as it is read. All
  labels in a font sit on the baseline of a plain line, whatever script they hold, so a row has one height.
- A layout cost about 15 µs for a short label with Pango (#173); Skia's takes 17 µs as a paragraph and 5 as one line of plain ASCII, which the library shapes without one (#748). A
  line has its width from the backend, and its clusters are read when a caret, a click or a cut first asks for them, which a
  label seldom does. Those asked for lately are held, some 20,000 letters, since each key asks for the rows in sight again; others only while something uses them. The library lets go of Skia's paragraph once its glyphs are cut (#651): a store
  that counts layouts cannot see that one holds 20 KB. A layout does not hold the ink its runs share: it is given when it is drawn, so one layout
  serves a label in every colour. `look.rkt` keeps layouts by text and font, and the places a text may be cut at, in a
  bounded store. A label is laid out once, when it is measured; a list drawn again, a theme switch and a column
  dragged wider lay nothing out again but what changed. The first frame of 2,000 new labels takes 73 ms (128 before #173,
  26 with the text calls before #164), and painting a window of controls 100 times 300 ms (939 before #164).
  `rally-tools/engine-bench.rkt` has the scenarios.
- Text that is over its box by less than a pixel is drawn whole: a box is placed on whole device pixels, which at a
  scale of 1.5 can take a third of a pixel from the width its text asked for.

### Whose fault an error was (#667)

An error is of use when it says where, and whose. Both are kept cheaply enough to be there in every program, and not only in one that is loaded for development.

- **Where.** A constructor is a macro already, to check its options (`base/option-names.rkt`), so it marks the call with the module and the line (`base/site.rkt`), and nothing is looked up until an error wants it. Rally's own calls are not
  marked: the nearest mark is then the program's, also for a control made of ten elements. `make-element` keeps the mark, 8 bytes and a pair; an element without one answers with that of what it is in.
- **Whose** (`fault-owner`, `tree/invoker.rkt`) is not whose code was called. Three rules, in this order: a contract between the program and an owner says it (`tree/owned-value.rkt`, whose two parties are the owner itself and `program`); a value that a
  control refuses is the fault of who set the signal, which the invocation knows, since observers run in the setter's call; anything else is the fault of the code that ran.
- **What it cannot tell.** What another thread posted has lost its owner and counts as the program's. A procedure that the program gave an owner without such a contract, and that raises, counts as the owner's. An ordinary contract's
  blame names a module, and Rally does not know which modules are an owner's.

### Motion

Built (#32). A style says which properties take time, as data (`motion.rkt`): `transition (transition 'motion-fast #:of
'(background) #:easing 'linear)` in a rule, like any other property. The default theme has three
named durations (fast, normal and, for what goes round, loop) and one easing, and uses them where motion says something: a switch,
what opens, progress. Hover and press answer at once. Other frameworks' motion is advice, not a target (Marc, 2026-12-21).

- **Where the values in between live.** A resolved look is shared by every element in one state and says where the look is
  going. What an element shows on the way is in its own `element-data` (`moving.rkt`), so the shared maps and their cache do not know of time.
  A style with no transition costs one hash lookup per look read.
- **One time per frame.** The root reads its clock at the start of a frame, and all that is laid out or painted in it has that time
  (`element-frame-time`). Animation starts in the painter or layout that finds a new target, not in the event that
  caused it, so any cause animates: the pointer, a signal, a theme's rule.
- **Frames only while something moves.** A painter that shows a value that is not there yet calls `element-animate!`; the root marks that
  element at the start of the next frame, and asks the host for one through the same `request-frame` as any change. An element that is not
  painted, being hidden or scrolled away, does not ask, so nothing runs for it. Hosts know nothing of motion; how evenly frames come is their pacing (#74, #101).
- **At once** are: the first showing, a new theme, a theme with `reduced-motion?` (every duration is 0), and a root whose
  clock is `#f`, which is the headless host's default. A test that looks at motion gives a clock and sets it.
- **A turn on the way** starts from what is on the screen and takes the whole time.
- **What moves.** Numbers, colours, gradients that run the same way, and shadows (`interpolate`), colours by their alpha so that one that fades keeps its hue. What cannot be mixed, such as
  a font, changes at once. For a value that no style property says, `motion-value` (a switch's knob) and `motion-phase` (a busy
  progress bar). A value that changes sizes marks `measure`, so `reveal` lays out its surroundings each
  frame; its content keeps its size and only changes place.

- **Place, coming and going** (#359). A transition covers `place`, `arrive` and `leave` only by name, since they are no looks.
  The root does them, in its effects table. *place*: the element's drawing is offset from its new place, in whole pixels of
  the display; its bounds, hits and accessibility are at the new place at once. It is the place in its container, so what moves with
  its container does not move by itself. A window that changes its size moves nothing slowly, nor does another container. *arrive*: an element that
  shows for the first time in a container that was painted already fades in; what comes with its window or its panel does not. An
  overlay arrives too. *leave*: the element is out of the tree at once. The root keeps a picture made of the lists it last drew
  and no painter runs; it fades in the container, below what is there now, and goes with the container.
- **Easing** may be a function. `spring` is one, in a struct so that two styles with it are equal. A transition's duration is
  about when the spring is first there; it takes `easing-span` durations to settle. A turn on the way starts from the place on
  screen at rest: the speed is not carried over.
- **A package's own values** mix by `prop:interpolate`; the root's own `place` is one.

- **Lists** (#275). A list draws its rows, so it has two motions of its own. The mark of the selected row goes between rows, by the part
  `indicator`'s transition of `place`; it moves when another row is selected, not when the data moves the row. A notch of a wheel is gone
  over a while, by the list's transition of `scroll`: each frame's layout moves the list on by what `motion-value` says has been gone
  since. More notches add up, one the other way turns at once, and any other move of the list ends it. A trackpad's events have a phase
  and are followed as they come. Scroll areas, grids and text views still jump by the notch.

Not built: an overlay that closes, or an element that is hidden, fading out.

### Containing a change

Two rules bound how far one change spreads. Marc approved both on 2026-12-21, before C1. They are contracts that
element types and applications can rely on now. The engine work that makes them cheap comes later.

**Skipping unchanged subtrees** (#146). When Rally rebuilds or reconciles an element whose inputs have not
changed, it does no work for that element or its subtree. This is the counterpart of Compose's skipping, with
`define-element` doing the job of Compose's compiler. Rebuilds happen in the swap and keyed forms of
`signal-view`, in row views (#137) and in the views-as-data renderer (C3).

- An element's inputs must be comparable with `equal?`. Inputs are its property arguments, its content, its key
  and its children's descriptions. Comparable values are immutable structs (transparent or prefab), immutable
  hashes and lists, numbers, strings and symbols. Signals compare by identity.
- `define-element` generates the skip check from its property table. Given new inputs for an existing element, it
  compares each one with the old. When all are equal, the element and its subtree stay untouched.
- Closures compare by `eq?`, so a view that makes a fresh `lambda` on each call defeats the skip. Actions (C1) are
  the comparable form, because an action compares equal by its id and its procedure.
- The table marks a property whose values cannot be compared, such as a painter procedure. It always counts as
  changed.

Built (#146) in `tree/element.rkt`:

- `(inputs type #:prop v ... child ...)` is what an element would be made from, as a value. It takes and checks
  what the type's constructor takes, and makes nothing. A child is inputs, or an element already made.
- `same-inputs?` is the skip check. A property marked `#:incomparable` in the table never compares the same: a
  canvas's `draw` and the `backdrop` every element has.
- `inputs->element` makes the element, and `update-element!` gives an element new inputs. It keeps the element when
  its type and key are the same, sets the arguments that differ, clears those no longer given, and continues each
  child by key, or by order for a child without one.
- `signal-view` and `keyed-view` take inputs from `make` in place of an element. The child is then updated in
  place, and in a keyed view so is a kept child whose item changed. A `make` that gives an element works as it did:
  a constructor has already done the work, so there is nothing left to skip.
- An argument the element changed itself, such as the text typed into a field nobody bound, stays until the
  argument given changes.
- `rally-tools/skip-bench.rkt`, 10,000 rows of two texts (macOS, 2026-12-21): making them takes about 30 ms (700 ms
  before #131); the check on equal inputs takes 3 ms, after 30 ms to make the inputs; a keyed view given an equal
  list takes 1 ms.

This fits one-way state. Signals update properties in place, and most changes never rebuild anything. The skip
check covers the rebuilds that remain, and it gives views as data a cheap re-render.

**Relayout and repaint boundaries** (#147). The layout contract says which elements stop a change from
spreading:

- **Relayout boundary.** An element laid out under tight constraints, or with a fixed width and height. A size
  change below it is laid out again from the boundary, and the climb stops there when the boundary's own size does
  not change. Built (#133): `layout-child!` records whether an element was laid out tight; `invalidate!` stops
  its climb at the first such ancestor and tells the root (`'layout boundary`); the frame lays out the marked
  boundaries, shallowest first, with `relayout!`. The climb goes on past a boundary whose natural size was
  asked for since it last changed (a grid's auto column holds its child tight at a size that came from the
  child), past an element its parent measured loose before holding it tight (a grid's auto row), past a declared boundary whose size did change, and to the top of a tree that no root holds.
- **Repaint boundary.** An element that clips its children to its bounds (scroll areas, split-pane panes, the text
  view, dock panes), or one in the overlay layer (popups, menus, tooltips). A paint change inside it damages only
  its bounds. Built (#147): damage is an element's bounds cut by every clipping ancestor
  (`element-damage-bounds`), so what is scrolled out of view damages nothing; a split pane clips each pane to
  its own bounds (`#:child-boundaries?`). Ancestors that lie under the damage still run their painters until
  display lists replay them (#134, built: a keystroke in a field inside a fixed-size pane runs no painter outside
  the pane). An element that clips may show its children through a part of its bounds only (`element-clip-rect`,
  set by its layout; #177): a scroll area's view is what its bars leave. Children are drawn, damaged and found by the
  pointer only inside it, so content scrolled under a bar is not there. A scroll area that scrolls places its
  child again and does not lay the child out again, while the view and the content stay as they were.
- A boundary whose own size stays may ask to be laid out again alone: `(invalidate! el '(arrange))`, or a property
  that affects `arrange`. A text view does when it scrolls or its text changes, since elements in the text move
  (#174). In an element that is no boundary it is the same as `measure`.
- **What is in sight** (#615). `element-sight` is what the ancestors that clip leave of an element, by the last layout. A kept list of what an element drew
  moves with a scroll and its painter does not run, so a painter that draws only what is in sight asks to be told (`element-watch-sight!`): its procedure runs
  in each frame once everything is in its place, and may mark the element for one more layout and for paint. A text view as high as its text, in a scroll area
  or in another text, does so: it paints, tells assistive technology of, and lays out the elements of the rows in a band that is the part in sight and half
  as much again above and below, and takes another band when the sight leaves that one. While an animation or an effect draws it, or what it is in,
  elsewhere than there, all of it counts as in sight. What a place in the text is asked for, as by a click, still looks at all rows. The height of a
  table still needs all its cells, whose layouts are therefore all kept (`cache-for!`).
- An element type may declare itself a boundary in `define-element` (`#:relayout-boundary?`,
  `#:repaint-boundary?`, `#:child-boundaries?`). One that is a repaint boundary by its type has what it draws itself
  clipped too, since damage is reckoned from its bounds: a list, a grid and a text view show a last row in part (#199).
  Otherwise the rules above decide. Applications do not set
  boundaries. `#:relayout-boundary?` may be a procedure of the element: a text view is one, but not while it is as high as its text (`#:lines 'all`, #582).
- Display lists (#134) stay internal. They are how the engine replays a clean subtree, and they are not public
  API. Tests read them through a test-only module.

## 7. Accessibility

`accessibility.rkt` builds an AccessKit-shaped tree: each visible element is a node with its id, role, name,
value, states, bounds, actions and extra properties; plain unnamed containers flatten into their parent; a
virtualised view gives the rows in view as virtual nodes whose ids stay stable per row key.
`accessibility-bridge.rkt` sends what changed after each frame that may have changed the tree, in AccessKit's
`TreeUpdate` shape; actions come back as host events and run as input would. Bridges: AccessKit on GTK and Win32
through `native/rally-accesskit` and `host/native/accesskit.rkt`; on Cocoa Rally's own, `host/cocoa/accessibility.rkt`,
one NSAccessibilityElement per node.

**The kept tree** (`runtime/kept-tree.rkt`, #399). A window that somebody reads keeps what each element gave. The root marks an element when it is
invalidated, for whatever reason; a reading takes the marked elements and those they are in, and leaves the rest as it was. An element is read with
all that is under it when it moved, was hidden, or its context (enabled, live, direction) or a filter on it changed, since bounds are the window's. One with relations is
read each time. So a small change in a window of thousands costs little, but scrolling a scroll area of thousands reads all of them. Sessions and the door read the one tree of
the window, and it goes with its last reader. A type whose semantics follow something that is neither its own, below it nor a relation invalidates its element with
`accessibility`. `rally-tests/rally-kept-tree-test.rkt` compares the kept tree with one made anew after each kind of change.

**When it is told** (#735). A window of the driver tells assistive technology of a frame in the turn after that frame, not within it: reading a long text's changes and handing them over takes some 5 ms, and the letter would wait
for it. After the turn's pump, since GTK draws there what it was given, and before the turn's events, so what is read is as laid out. When another frame has been asked for by then, that frame tells both. A frame that moves the focus or
opens or closes a menu tells at once: VoiceOver looks at a new window by itself, and said the chosen row twice when it had not been told. A root without the driver, as a headless test's,
tells within the frame (`#:later?` of `attach-accessibility!`). Whoever reads the kept tree itself, as the door does, always gets it as it is now.

**What a screen reader says** (#13) is tried with real ones: `rally-tests/screen-readers` has two windows, the keys to press in them, and a script each for Orca, VoiceOver and NVDA that keeps what is said. The workflow "screen readers" runs them
on GitHub's machines, by hand only. It shows what no test of the tree can: VoiceOver takes an attribute that an element answers at all for one that it has, so an element refuses those that aren't its own (`isAccessibilitySelectorAllowed:`); it
asks while the program waits for events, so `queue-event!` ends that wait; and AccessKit counts places from 0 and takes a set's size from what holds it (`accesskit-sets.rkt`).

**The words** (`base/accessibility-words.rkt`, #462). Roles, states and actions are three closed lists, and semantics are held to them. One policy
(`base/accessibility-policy.rkt`) says, for each state and action, whether a bridge tells it and why it is passed over. Cocoa and AccessKit stay two
bridges: each spells that policy in its OS (`host/cocoa/ax-words.rkt`, `host/native/accesskit-words.rkt`), with its own role names. A test fails for a
word that is in neither the told list nor the passed-over list. Cocoa tells `multiselectable`, reports the chosen rows, and lets a
client add a row or take it away (#299); both bridges tell a heading's sort direction (#287); Cocoa answers a table's rows, columns,
those in view, their ranges and the chosen cells (#108); a closable tab shows its close button as a child, and both bridges can ask to
close it (#158). Beside its role a node says
which control the program made (`control`): `define-control` stamps what it builds, so `tabs?` and the door ask that and not the style.

The first reading walks every element of the window, so nothing is read for nobody (#399): a session that is attached with
`#:start? #f` waits until the backend calls `start!`. Cocoa does when a client first asks the view for its children, its focus or
what is at a point, and the answer waits for the tree. On GTK and Win32 AccessKit says when it is first asked (#403): that activation names no node.
The library has no tree then and answers with none, so AccessKit gives an empty window and takes the first update, which is the whole tree, as soon as it comes. On
Win32 that is after the window procedure, in a `host-call`. A window that was asked once keeps its tree up to date from then on, also when the screen reader has ended.

A text's runs are the rows in view, so an update stays small. macOS's clients also ask about the rest: how long the text
is, any range of it, any line, where a range is on the screen (#180). For those an update carries `live`, which gives a
node as it was built, with its whole text and its `text-bounds` to be read when asked. `host/cocoa/ax-text.rkt` turns
characters into the UTF-16 units clients count, and numbers the lines: rows where they are known, the text's own lines
elsewhere.

AccessKit answers its clients from the tree it holds, so `host/native/accesskit-text.rkt` sends it more while somebody listens
(#307): the text around the rows in view, a paragraph a node, up to 200,000 characters, and where each character in view is.
Without it a screen reader could not read past the screen, and places in the text would move when it scrolls. The nodes keep
their ids through an edit, and only those that changed are sent. A longer text is told as far as it is in view.

A type says what it means with one hook, `#:semantics`, which returns a `semantics` struct (section 11), and
`#:merge-children?` or `#:exclude-children?`. A virtualised view adds `#:rows`, the rows in view as `vnode`s, and
`#:active-row`, the key of the row that has the focus. `element-semantics` is the one reading of it, with the
element's own `#:name`, `#:role`, `#:presents`, `#:live`, `#:labelled-by` and `#:described-by` applied. A test
fails for an element type that shows text or rows and gives no semantics.

A view that shows some of its rows gives the texts of all with `#:row-texts` (#466, `tree/row-texts.rkt`): how many there are, and for each its key and its cells, read one at a time. Copy in a list and a grid (#409)
and a window read as one text (#446, `runtime/root-text.rkt`) both go by it. That text is made from the accessibility tree, so what a screen reader is told and what the text says are the same, and a
password is in neither. It is made when it is asked for and nothing is kept.

What opens a menu says so with the state `'has-popup`, and with `'expanded` or `'collapsed` whether that menu is
open (#196): a submenu's row (the item source's `#:popup`), a button (`#:has-popup?` with `#:expanded?`, which a
toolbar's menu button sets) and a menu bar's title. On Cocoa a button with it is an `AXMenuButton`, every proxy
answers `isAccessibilityExpanded`, and `accessibilityPerformShowMenu` runs the node's `'show-menu`, `'expand` or
press. AccessKit's side is `host/native/accesskit.rkt`'s to add.

## 8. Primitives and controls

The primitives are the element types in `elements/` and `layout.rkt`; everything in `controls/` is a function over
them. Names follow the glossary adopted 2026-12-20.

**A large primitive is a folder of functions** (#459). `list-view.rkt`, `grid-view.rkt` and `text-view.rkt` (#468) have the element type, its properties and its public
names, and `elements/list/`, `elements/grid/` and `elements/text/` the rest, a module for each part: the rows or the table, where they are (`geometry.rkt`), what
moves the view, the selection, the keys, the pointer, dragging, painting and what assistive technology is told. A module takes the element and
requires only modules before it; `pointer.rkt`, `paint.rkt` and `semantics.rkt` are the last. What the element keeps is in `state.rkt`: `kept`, an immutable
struct with what is the person's (the place, an edit), which `#:keeps` hands to an element made in its place, and a mutable struct with
the rest, made when it is first asked for. A menu, a tab list and a list box are list views with another role. What differs in where their rows
are is in `list/measured.rkt`, and all kinds draw their rows in `list/paint.rkt`. The text view's geometry is in three: `column.rkt`
has the column of text, `sheets.rkt` the pages and the place of the view among them, and `geometry.rkt` where rows stand in either; `edges.rkt` has headers, footers and the foot of a page, and `margin.rkt` edits one in its place. `rally-tests/view-contract.rkt` is one set of checks that
the list, the tree, the grid and the text view all pass.

| Primitive | Module | What it owns |
| --- | --- | --- |
| `text` | `elements/text.rkt` | measuring and drawing a run of text |
| `image`, `canvas` | `elements/image.rkt` | a bitmap or icon; a draw procedure |
| `text-field` | `elements/text-field.rkt` | caret, selection, clipboard, composition, over `mechanisms/line-editing.rkt`, drawn by `line-input.rkt` |
| `text-view` | `elements/text-view.rkt` | a text of any size: rows in view, caret, selection, clipboard, undo, composition, decorations, gutter, marks on the scroll bar (#549; section 11, C2) |
| `row`, `column` (`stack`), `grid` | `layout.rkt` | panels |
| `scroll-area` | `elements/scroll-area.rkt` | a viewport, up and down or both ways, with paging keys and scroll bars that are dragged and page (`paint-kit/scroll-bar.rkt`) |
| `split-pane` | `elements/split-pane.rkt` | two panes and a divider |
| `slider` | `elements/slider.rkt` | a value along a track, by steps (`base/range.rkt`); drag, press and keys |
| `progress` | `elements/progress.rkt` | how far work has come, or that it goes on |
| `reveal` | `elements/reveal.rkt` | content that opens and closes, and slides (section 6, "Motion") |
| `popup` | `elements/popup.rkt` | an anchored overlay with placement, dismissal and focus return |
| `button` | `elements/button.rkt` | any content; hover, pressed, focused; activation by click, Space or Enter |
| `list-view` | `elements/list-view.rkt` | a virtualised list or tree over an item source, its rows of one height or each its own (`elements/row-viewport.rkt`), or its items as tiles: selection, keys, type-ahead |
| `grid-view` | `elements/grid-view.rkt` | a virtualised grid over a grid source: active cell, ranges, editing, rows of different heights (`elements/row-viewport.rkt`), styled and merged cells, scroll bars |
| `diagram` | `elements/diagram.rkt` | a program's things laid out as a graph (#642): choosing and moving a part, zoom |
| `signal-view`, `keyed-view` | `elements/signal-view.rkt` | structure that follows a signal (section 5) |
| `menu-strip`, `menu-bar-frame` | `elements/menu-strip.rkt` | the drawn menu bar on hosts other than Cocoa |
| `dock`, `dock-tab` | `elements/dock.rkt` | panes in splits, tab groups and side panels, from a layout value (section 11, C2) |
| `tooltip` | `tooltip.rkt` | the root's tooltip box (layer 2, so the root can make one) |

Not built, each with an issue: a dialog inside the window (#215), a wrapping panel (#216),
choosing several rows and sorting by a heading in a list (#218, #219), and a link (#220).
Controls: checkbox, switch and radio group
(`controls/simple.rkt`), number field, combo box, text area, record form, icon button, choice, menu and context menu, toolbar, tabs, tree, data grid, and the views of a description
(`description/description-view.rkt`, `description/place-view.rkt`; section 11, C3). A tree with `#:columns` is still that tree: the first column is the item's label after the chevron, and `#:cells` gives the later columns (#587).

Data views read protocols that hold no view state. The data is `items.rkt`'s `gen:items` (#137), a `racket/generic`
interface of two methods, a count and a read by position, which a vector, a treelist and a list follow as they are.
Items that change add two: `items-revision`, a signal of a number that goes up, and `items-changes-since`, the inserts,
removes, moves and updates after a revision, or `#f` for "read it all again". A view pulls: it observes the signal
while it is in a root, which asks for a frame, and the frame asks what changed, once, however many changes there
were. So no change is lost or seen half-made, a source keeps no view alive, and a source filled from another thread
has only to post to the signal. Methods have fallbacks, so more can be added (a count not yet known and cancelling,
#153). `mutable-items` is the one Rally provides, with a log of its last changes. It holds a `base/chunked.rkt`, vectors of at
most 512 one after another, and not Racket's treelist, whose `drop` can give back a broken one (#680). `items-filter`, `items-sort` and
`items-map` (#255) are items made from other items: each keeps what it needs to read a row in O(1) (the kept
positions, the order and the keys), translates its source's changes into its own when asked (an insert the filter
drops is no change, a changed sort key is a move), and takes its predicate or order as a signal, so a search field
or a column heading changes a list without resetting it. The source tells several changes at once and can only be
read as it is at last, so a translator asks `items-index-after` where a changed item ended up. `item-source.rkt`
(`list-source`, `tree-source`) says what a row tells of an item, as closures; its data is any items, read where it
is. The list view brings its rows up to date by what changed: the row at the top stays there and the selected row
is found where it went, at the cost of a page of rows. A tree's rows are kept with the open branch each is in, so a
change of one branch's items is a stretch of rows put in, taken out, moved or made again (#221), and the rows of the
other branches are not read. Opening or closing a branch by hand is such a change too (#449): only its own rows are
put in or taken out, and the rest keep their keys, up to 16 branches at once; more, and the rows are made again. When the data
says "read it all again" the list finds the reader's place from the rows that were in view: the first that is
still there stays where it was when they kept their order (a search, a tree), and when they did not (a sort) the
selected row stays where it was if it was in view, and otherwise the list stays as far down as it was.

Rows of different heights (#138): nothing is estimated. The place a list is scrolled to is a row and how much of it
is above the view, and every other place is found by walking from there (`base/row-scroll.rkt`, pure functions over
"how high is this row"), so only rows in view or passed on the way are ever asked, and a height that changes elsewhere
moves nothing. `#:row-height` is a number, a function of the item, or `'content`: as high as the row's element at the
row's width. There the walk needs the elements laid out, so moves wait for the list's layout, which carries them out in
order. What an element needs around those functions is `elements/row-viewport.rkt` (#470), which the list and the grid share: a move as data, carried out at once
or by the next layout, a wheel's notch gone over a while, the rows in view and the scroll bar's place. Each says what its rows and its room are (`viewport-of`): the
grid's are the rows under the frozen ones, and its bar takes room, while the list's lies in the margin of its rows. A page is each one's own too: a
list keeps a usual row's height of what was in view, a grid a whole row, since its keys go by rows.
There is no total height, by choice, so the scroll bar (#312) goes by rows, as the text view's goes by its text:
the point a fraction f of the way through the rows is f of the way down the view, which is exact at both ends and needs
only the rows in view. The bar is drawn in the margin of the rows, so it takes no room and lays nothing out again. A row of its own height, the separator, is one more case of it, so lists with separators scroll too.

Tiles (#640) are the list and no element of their own: `#:tile-size` puts several items in a line, and the viewport is given the lines. Everything else in the list goes by the item, so
selection, changes of the data, drags and the accessibility tree needed no second version, and a list can turn into tiles and back. How many are in a line is found by the layout, `across` in the list's state,
as only it knows the width to come. The place kept is an item, not a line, so that another width shows the same one. All tiles have one size: with heights of their own the
line of an item would not be known without those before it.

Choosing several rows (#218): `#:selection 'many` adds a set of keys (`#:selected-keys`, `#:on-select-keys`)
beside `#:selected`, which stays the current row's key in both modes, so nothing written for one row changes.
The set is by key, so it needs no upkeep as rows move; a range is read from the rows between the anchor and the
row. "Selected", for a row's look, its `#:row` element and assistive technology, means in the set.

Sorting by a heading (#219) is the same division: `#:on-sort` tells a click on a heading with the direction it
asks for, `#:sorted` says what the rows are sorted by and draws the mark, and the sorting is `items-sort` under
the source with its order a signal. The list holds no order of its own. The keyboard reaches a
heading by Up from the first row (#292), and the heading is then the list's active node for assistive technology.

Dragging rows (#247) is the application's to decide and the list's to locate. `#:drag-row` is asked what the
row a press began on drags; `#:drop-row` is a `row-drop` whose `over` is asked whether a drop may go before, on
or after a row, the list trying the likeliest place first and the others when that is refused, so one question
serves a list that is put in order (no drop on a row) and a tree of folders (only on a row). The list draws the
line or the frame and opens a closed branch a drag rests on. It moves no data itself: the drop handler changes
the items, and the list follows as for any change.

A grid (#278) has the same division with two properties of its own, since its rows are positions and not items: `row-drop` is
not reused. `#:drag-cells` is asked what a drag takes with it, `#:drop-cells` (a `grid-drop`) where one may go. A press
that moves in a grid selects, so a drag begins on the selected range's edge, or on the heading of rows or columns that are
selected whole. Such a press is held until it moves; let go, it is the click it would have been. A place is `(cell r c)`,
`(before-row r)` or `(before-column c)`; one number for each gap, up to one past the last. `grid-source` has no part in it.

Frozen columns (#478) are to the columns what frozen rows are to the rows: `grid/geometry.rkt` counts how far the grid is scrolled from the first column that scrolls, and a cell is drawn
in the one of four parts that its row and column are in, each cut at its edges. A merged cell over an edge is placed in each part as that part is. The columns run from
the left also where the window is read from the right, and so the frozen ones are at the left there.

Rows of different heights, styles and merged cells (#105). The grid's place is a row and how much of it is scrolled out, settled by
`base/row-scroll.rkt` as the list's is, for rows of one height too: no height is added up but of rows in view or passed on the way,
and a row that changes its height above the view moves nothing. A `'content` row is measured when it is in view and kept until the data's revision or a
column's width is another. The grid keeps no height that was dragged: `#:on-row-resize` tells the application.
A `cell-style` is the source's. A grid in a view described as data (#407) carries it as a hash (`mechanisms/cell-look.rkt`); to the left, the middle or the right stays
`#:align`, so there is one place for it. A style with `#:overflow?` lets text that does not wrap run over empty neighbours, in the direction of `#:align`, up to the next cell with content (#485); the cell stays one cell for selection and editing. `overflow.rkt` finds a row's such texts from its cells in view, and from the next one out of view on each side, 100 columns away at most.
What it found is kept until the data's revision is another. They are drawn after the row's cells, in each frozen part, and the grid lines they cross are left out. Merged, wrapped, loading and edited cells take no part. A style with `#:border` gives a `cell-border` of `cell-line`s (#484): width and colour come from the theme when the line names none (`border-width` and `text`). Two neighbours that name their shared edge: the wider line, and if they are as wide the double one, or else the one above or to the left. `borders.rkt` draws each edge once, after all the cells, in the grid line's place. Between the two of a double line (#623) it paints the cell's ground again, and where such lines meet it leaves each other's gap open. Both modules load for the first grid that needs them.
`#:indent` and `#:whole?` (#515) change only what `styled.rkt` draws and measures: the text stays what the source gives, for copying, editing and a screen reader. A `cell-mark` (#500) is drawn after the row's texts; its words are the
tooltip of a part of the element, which the element's data gives under `'tooltip-at` as a procedure of a place, and the cell's description in the accessibility tree. Copy (#540) adds an HTML table to the text, up to 20,000 cells: `html.rkt`,
loaded at the first such copy, writes roles as colours of the theme in use, and not the ink where it is the theme's, since a page that it is pasted into may be dark. A merged cell takes the border of its range. A merged range is its top left cell. `merged` finds the range a cell is in and `merges-shown` those in view, once a paint; while that paint runs, `merged` answers from the rows in view;
what works on a selection takes `selected-range`, which has grown until it cuts none, because a `grid-selection` is an active cell and the opposite corner, and with
merged cells the active one may be at no corner. An edit stays one range and one text, for one step of an application's undo, and `grid-source-edit-cells` says which
cells take the text, so that no value is left under a merged cell. Where a row far out of view begins, which only a merged range or a drop's mark asks, is
exact for 200 rows beyond the view and reckoned in usual rows past that.

What a program draws in a cell (#639) is a `cell-drawing`, which the source gives beside the style and not in it: a style is data that is sent, kept and
compared, and a drawing is a procedure. So a described grid has none. The painter records it on a surface of its own, through the invoker and as its owner, and lays it
between the cell's ground and its text, clipped to the cell; one that fails is left out whole and the text shows. The text stays the cell's in every other use:
`shown-text-at` is the text as drawn, which heights, fitted columns and running text ask, and `grid-view-text-at` the text itself.

A table's columns (#107) are moved by the same drag: `#:on-column-move` is all an application gives, and where `#:drag-cells` has no
drag for the columns the grid has its own, which only it takes. The grid's widths and selection follow the columns, being the grid's.
`#:column-menu` gives a heading's menu. `#:on-row-add` puts a line under the last row for a new one: to the grid it is a row like the
others, to the source it is none, so what reads the source goes through `grid-view-text-at` and its like. What is typed there
remembers that it is for a new row and not a row's number, so rows that come meanwhile do not take the text.

`grid-source.rkt` gives cells, labels, kinds and editability, and immutable
`grid-selection` and `cell-edit` values the view reports. A source says when its data changed as items do: its
`#:revision` is a signal a grid follows while it is in a window, and `items-grid-source` puts any items under a
grid. A grid stays positional (a cell is a row and a column, the selection stays at its indexes), so a source has no
keys and no finer change than a revision; a record's identity is the list view's (#110). A list's `#:row (item selected?)` gives a row's element (#137): the
list makes the rows in view its children in its layout, keeps each under its row's key while the row shows, the item
is `equal?` and the selection is as it was, and asks again otherwise. A new element takes over the person's state from the one
before by `carry-state!`, as in live redefinition, and the focus (#308): so a row is written with ordinary controls, and
ticking its checkbox leaves the keyboard there. A value the new element is given wins over the person's when it is not the one
the old element was given. `inputs` update the element in place, which saves making it. The list draws the row's background, selection and chevron; events climb from the
row's element to the list, so a press on plain content selects. A row is one node for assistive technology, named by
the source, with what can be acted on in its element under it (`vnode`'s `#:element`). Decided with #137: the row's
node stays the virtual one. Its id comes from the row's key, so it is the same node when the row scrolls away and
back or its element is made again, which an element's id would not be; its name, position and selection come from the
source and the list, the same for a row the list draws and one an element shows, so type-ahead, Find and a screen
reader agree. The element's plain texts are left out, since the name already says them; a button or a field in the
row is a real node under the row, focused and pressed as anywhere. Planned: choosing several rows
(#218); rows that arrive over time (#153).

### Forms without two-way binding (#139)

A `text-field` holds a value of any kind: `#:format` gives a value's text, `#:parse` a text's value or `(invalid message)`,
and `#:validate` says what is wrong with a value, or `#f`. The value goes one way, from the application to the field, and
`on-change` reports only values that parse and pass, so an application's state is never half typed.

- The field remembers which value its text stands for. The text stays as typed for as long as that is its value; another
  value from outside replaces it, and leaving the field turns it into the value's own text without reporting anything.
- A wrong text is not called wrong while it is first typed. The problem shows when the field is left or Enter is pressed, or by
  `text-field-check!`, and goes at the keystroke that puts it right. Showing means the state `'invalid` for the theme,
  `on-problem`, and AccessKit's `invalid` and `description` (`accessibilityHelp` on macOS).
- `record-form` (`controls/record-form.rkt`) is a list of fields over an immutable record: a label, a getter, a functional
  setter and an entry that makes the control. `record-field` writes getter and setter with `struct-copy`. It reports a whole new
  record. A new kind of entry is a `form-entry`, a function, so the form knows no list of control types.

### Behaviours (#143)

Element types do not inherit. What several of them do with an event is a function in `behavior.rkt` (layer 3) that an
`#:on-event` composes: `press-behavior`, `hold-behavior`, `roving-behavior`, `type-ahead-behavior`, `zoom-behavior`. A behaviour answers whether it
used the event, keeps what it needs between events in the element's data, and draws nothing. The button, the lists, the dock's
tabs and the stepper use them, so a type of an application's own acts as they do. A number field (`controls/number-field.rkt`,
#212) is a text field with `#:on-step` and a `stepper` beside it.

### Suggestions (#214)

The list under a field that is typed in is a popup of the kind `'suggestions` (the table of kinds is in `root/state.rkt`), and the
field is told of it: `#:suggestions` is the `list-view` that the popup shows. (It may as well be a list beside the field, in the
same window, as in the kit's command palette, #362.) That one property gives the rest. While the list is
open the field hands it Up, Down, the paging keys and, when a row is chosen, Return, so what a key does in a list is written
once; the field is `expanded` and `controls` the list; and its `#:active-row` is `(focus-in list)`, so assistive technology is
told the focus is on the list's row while the keys are, and on the field while it is typed in. `controls/combo-box.rkt` puts the
two together: what is typed, whether the list was asked for, and the choices are signals, and what the list shows and whether it
is open follow from them, so choices that arrive late open it by themselves.

## 9. Hosts

`windows/window.rkt` is the facade every application uses. `RALLY_HOST` picks `cocoa`, `gtk`, `win32` or `headless`;
the default is the native host of the OS. Only the chosen host's modules are instantiated.

- `open-window tree #:title #:edited? #:file #:width #:height #:theme #:follow-appearance #:can-close? #:on-close #:on-activate #:menu-bar?`,
  `window-root`, `window-content`, `window-close!`, `window-request-close!`, `window-run-frame!`, `set-window-title!`, `set-app-name!`.
- What a window says of its document (`#:title`, `#:edited?`, `#:file`) is a value or a signal, which the driver follows until it
  closes (#281). Closing has one entry, `window-request-close!`, which the close box and a program's own Close command share; a
  `#:can-close?` that has to ask the person is given what closes the window, and calls it with the answer (#282).
- `window-resize!` gives a window another size, or its content's natural one (`root-natural-size`). The driver keeps a size asked for
  while the window is maximized or full screen until it goes back, so no host has to (#300).
- The loop: `wait-for-windows`, `run-host-step!`, `call-soon`, `call-now`, `call-after` (returns a cancel thunk),
  `current-event-wrapper` (an application wraps every event, timer and tick: Rackmac runs them as commands).
- Foreign resources (#465): what C gives is let go of in one place, by whoever asked for it, also when something raises. What a Racket value holds goes by a
  will or a finalizer, and a picture tells the collector its weight, so that pictures do not pile up between collections. The pixels of a large one are with Skia alone once it has been drawn, and are read back for who asks (#675). Nothing C keeps after a call returns is in memory that the collector moves. `rally-tools/foreign-calls.rkt` lists every foreign function, message and callback, for a review.
- Events wait in `native/event-queue.rkt`, one for all three systems (#465).
- What another program gives has a limit that is looked at before anything is copied (`native/clip-parts.rkt`, #440): `current-text-limit`, `current-picture-limit`.
- The clipboard (`clipboard.rkt`, #43): what is copied is a `clip`, one immutable value with the same content in several forms
  (`'text 'html 'rtf 'picture 'files`, or a program's own type), and a reader asks for the forms it understands, best first
  (`set-clipboard!`, `request-clipboard`, `request-clipboard-forms`). A part's value may be a procedure, called only when the
  form is wanted. A `clipboard` is three procedures that never wait (#61) and is a host service: `current-clipboard` is the
  backend's once the driver has started it, and in memory in a tree with no window; one a program sets itself wins. macOS
  has every form; so have GTK (`host/gtk/clip.rkt`, whose drags
  carry the same) and Win32 (`host/win32/clip.rkt`, whose drags read and write the same formats, `host/win32/drag.rkt`, #311). `host/native/clip-parts.rkt` is what they share:
  a clip's values are made before the system is touched, since a program that quits would lose what is made only when
  asked for. A drop on GTK is finished once the forms its target asked for have been read, as the other program stops
  answering then.
- Services: `set-menu-bar!` (native on macOS, drawn elsewhere), `request-clipboard-text`, `set-clipboard-text!`,
  `choose-file`, `ask-choice`, `wait-for-answer`, `system-appearance`. Headless answers come from parameters such
  as `current-file-choice` and `current-choice-answer`.
- What the desktop says of looks (#39, #41, #274) is one immutable value, `system-look`: light or dark, high contrast, the
  accent, the interface font, the text's size and reduced motion. A backend answers it whole and sends it whole when any of
  it changes; the driver keeps it in a signal and gives it to `#:follow-appearance`. `system-theme` (`theme/default.rkt`, with the colours in `theme/colors.rkt` and a definition for each control in `theme/controls.rkt`, #606) is
  the one place where it becomes a theme, and what a window has that is given none. A person may choose any accent, so
  `system-theme` moves it until text on it has a contrast of 4.5:1; the contrast tests run over the accents systems offer.
  A new thing to follow is a field there, not another event. macOS's own font, San Francisco, can be
  drawn with Skia, whose fonts are CoreText's (#305).
  Windows' contrast themes have no scheme: the window colour says it (#306, `host/win32/look.rkt`).

Underneath, `host/native/driver.rkt` does everything that is the same on every OS (the root, the frame at
the window's scale, frame pacing, input routing, the accessibility session), over a backend from
`host/native/backend.rkt`: a struct of procedures, one per OS, that only translates and queues, made with keywords
(`make-backend`). Beside the procedures it has `capabilities`: the system, the key conventions, and whether the host has a
native menu bar. The OS calls a backend from its own loop, often in atomic mode; the driver's thread syncs on the backend's event and pumps it. Its
fields are windows and the loop, and no more procedures are added (#38). The driver is in `host/native/driver/`, a module for each part (#458), from what
waits for the interface thread (`work.rkt`) and the windows (`window.rkt`) up to the events (`dispatch.rkt`) and the loop
(`loop.rkt`); `driver.rkt` lists them. The GTK and Cocoa backends are made the same way (#602, #609): `backend.rkt` puts one together from the modules beside it,
one for each part of the work (windows, displays, the pointer, text input, the clipboard and drops, popups, dialogs, looks). What it keeps is kept for each backend and goes with it, as a test makes many.

**Host services** (`tree/service.rkt`): whatever else a system offers (a formatted clipboard, notifications, a print
dialog, glass behind a window) is a value a host has or lacks. A service is a struct of procedures with
`prop:host-service`, in a module of its own with its contract, a headless stand-in and the functions a program calls.
A backend's last field lists the ones it has, and the test backend takes stand-ins (`#:services`). `(host-service pred)`
gives the running host's, or `#f` when it lacks it or no host has started; asking starts none unless `#:start? #t`.
What the system says unasked comes back as a `(host-call thunk)` event, which the driver runs on the interface thread
knowing nothing of the service, and a program's procedure goes through `host-callback` so it runs as its event. So a
new service changes no file of the interface, the driver or another service: it is one new module and one line in each
host that has it. The older fields that are services (plain clipboard, dialogs, popups, drag) move as each is next
changed. `host/native/test-backend.rkt` is the headless
OS. `host/headless.rkt`, the headless host of `rally/test`, is a window of the driver's over a test backend of its own (#458), so a
test drives what a program's window is. It differs in what the test does itself (`#:by-hand?`): each input is followed by one frame, the
root is told the time by the test and not by the loop, no thread becomes the interface thread, and callbacks run in the test's own
parameters. The test kit posts its events to the test backend and turns the loop, whichever of the two hosts a window is on. Host checks that need a real desktop run
in child processes from `rally-tests/macos/`, `rally-tests/linux/`, `rally-tests/windows/` and `rally-tests/headless/`.

On a Mac whatever opens a window (the Cocoa checks, the packaged program, the benches) is skipped, and says so, unless a setting
asks for it (`rally-tests/on-screen.rkt`), so `raco test rally-tests` opens none (#309). `RALLY_ON_SCREEN=1` runs it all as it is.
`RALLY_HIDDEN=1` runs it, or a demo, with nothing to see: windows, popups, sheets and alerts are on their display with all that
gives them (a display link, a scale, a work area), but transparent and open to the pointer beneath. It includes
`RALLY_NO_ACTIVATE=1`, which only leaves the keyboard alone. What may show all the same is in
`rally-tests/macos/visible-checks.rkt`, which needs `RALLY_ON_SCREEN=1`: a native menu, and one real open panel, on a folder of its own.
Everywhere else a stand-in answers for the file panels, and what is asked of them is a value (`host/cocoa/file-panel.rkt`), tested
on every OS. A window made full screen would show too; no check makes one.

`backend.rkt` is a contract: it states each procedure, event and value a host gives, and that a frame is
the drawing backend's `frame` (section 6, "Drawing"). `rally-tests/host-contract.rkt` checks any backend's behaviour against it;
the test backend is checked everywhere and each OS's backend in its own checks. Every procedure given to the OS is
made by `host/native/callback.rkt` (Cocoa's classes and blocks by `host/cocoa/ffi.rkt`, over it): it catches every
raise, logs it and answers a default, because a raise there would unwind through the OS's own frames. Memory the OS
writes an answer to does not move (`atomic-interior`): the call may call back, and a callback may collect (#207).

**A window is a value** (#365). `window?` is the driver's struct, opaque, printed with its title. The contract of every operation asks
for an open one (`open/c`), but for closing and `window-closed?`, so a call on a closed window is an error of whoever calls. A window is an
event, ready once it has closed. It is registered with the custodian it was opened under, whose shutdown closes it; Racket says so in atomic mode on
any thread, so that only queues the close.

Its size (`window-width`, `window-height`), its `window-placement` and `window-active?` are read-only signals, asked as `system-appearance` is: a
function reads the signal, so a `computed` that calls it follows it. The first three answer what the system says at that moment, so they
are right directly after `window-resize!`; the signal is set when the backend tells of a change, by `host-resize`, `host-move` or `host-focus`.

**Several documents in one window** (#392, `windows/document-set.rkt`). A document set makes documents, each with an id that a dock can have for a pane, and gives the File menu and the window's title, marks and questions for the one in front. The program keeps the layout: it shows an id and removes it when the set says so.

**Documents** (#347, `windows/documents.rkt`). A program gives a signal of its content, an immutable value, and how that is read and written.
What the document is to the outside is one more immutable value in a signal, its `standing`: the file, the content that file has, what the file was
when it was read or written, and when a copy was last kept. Unsaved is a comparison of two contents, so undo undoes it.

- A copy of unsaved work is written on a thread from the content as it was, a few seconds after a change. It is in a folder of its own whose
  `lock` file the process holds a lock on (`rally/platform/recovery`, which needs no window, #415). The system lets go of that however the process ends, so a copy whose lock is free was
  left behind, and no process id is compared.
- A document, a copy and the settings are written under another name, flushed to the disk, and then renamed (#442, `rally/platform/disk`): a name that
  reaches the disk before its content leaves an empty file when the power fails. The copy goes only when the disk has the saved file. A copy
  whose folder does not say whose it is, is offered as one of an untitled document.
- The person's own file is written only by Save, or by itself with `#:autosave?`, and never over what another program wrote without a question.
- Every question goes through `ask!`, one at a time for each document.
- `#:on-saved` is told after the document's own file was written, however that came about, and never of a copy (#404).

**Printing** (#283). A page is a value, `print-page`: its size in points and a procedure that draws on a `gfx`. `paginate` (`pages.rkt`) makes pages of
a tree: a root of its own lays the tree out as wide as the paper leaves and as high as it gets, and the display list it draws is cut into pages. So
no element knows of paper. A page ends where nothing small is cut: a paragraph's lines, pictures, and shapes up to a quarter of a page keep whole, and only
what is higher than a page is cut through. What is outside a page is left out of its list, so the text of a PDF is in it once. An element with `#:page-break-before?` starts a page (#637). `page-setup-dialog` is where a person chooses the paper and the margins.

- `print-pages!` (`windows/print.rkt`) shows the system's dialog over a window, through the host service of `tree/print-service.rkt`. macOS and GTK get the pages as
  a PDF (PDFKit's print operation, `GtkPrintDialog` from GTK 4.14) and draw the preview and the paper themselves. Windows prints no PDF. What it
  prints is XPS, so after `PrintDlgW` the pages go as such a document, whose text is text (#557): `native/rally-skia/src/xps.rs` writes it from the display lists a page at a time, so that no more than a page is held, and
  `host/win32/xps-print.rkt` sends it with the person's settings as a print ticket. Microsoft calls that call (`StartXpsPrintJob`) unsupported, though every Windows since 7 has it; where it does not
  start, each page goes as a picture of at most 300 dots to the inch.
- The PDF is written a page at a time too (#661, `native/rally-skia/src/pdf.rs`): Skia hands out a page's bytes with the page, its pictures among them, and holds none of them for
  the next. `pages->pdf` does so in one call. `pages->pdf-soon`, and the macOS and GTK hosts through `pdf-file-soon`, do a page a turn, so the windows go on, and the dialog comes once the file is whole. 200 pages
  with a picture of 1275 x 1650 each take 490 MB at most, as 10 do; before it was 1010 MB for 40.
- What is on a page is told to screen readers in a PDF (#766). `drawing/page-structure.rkt` has the parts: a heading, a paragraph, a cell, each in another. A gfx made with a marking keeps which part a drawing belongs to, as groups
  in its list, and any other gfx has no marking and pays nothing. An element is the part that its semantics say (`runtime/root/parts.rkt`); lists, grids and text views, which draw many things themselves, mark their rows, cells and paragraphs
  (`elements/text/parts.rkt`). Whatever no part takes is decoration: grounds, lines, headers and footers, and the rows of a table that stand again on its next page. A part goes by its place in the text, so a paragraph on two pages is one part. Skia wants the
  whole structure before the first page, and each page says its parts without being drawn (`marked-page`), so pages are still written one at a time.
  A grid tells of all its cells before it draws one, so that its headings are read first and a row has a cell for each column. Skia leaves out what has nothing drawn in it unless an attribute names it,
  so a row names its empty cells (`Empty`, of the owner `Rally`). PDF/UA also asks for XMP metadata and a description of each link, which Skia has no way to write (#773).
- A picture that was read from a JPEG keeps its file's bytes, and a PDF is given those (#763). One that `current-picture-decoder` read, since a stranger may have made it, is not read again in this program: its pixels become a new JPEG.
- On Windows a page is drawn on the interface thread, one a turn, and sent on an OS thread of its own; a program that ends meanwhile sends the rest from a plumber's flush.
- The dialog starts with the paper of the first page. For other paper `#:for-paper` lays the pages out again (#558): on Windows the printer tells the paper once the person has chosen it, and on GTK the dialog is
  asked for its print setup first and prints without showing again. PDFKit's panel shows a finished document and offers no paper. Without `#:for-paper` the pages are made smaller.

**The application** (#344, `windows/application.rkt`). `run-application` takes one procedure, called with the files to open: at the start, perhaps with none, and
again when the desktop or a second start has some. It is called on the interface thread and never before the start has been handled.

- macOS tells the application's delegate, which queues for `windows/application.rkt` and not for the driver, since no window is concerned. `run-application` waits for
  its word that launching is over, at most 0.3 s, so a file that was double-clicked is in the first call.
- One running copy is a lock on a file, and what a second start was given is a file in a folder that the first one watches (`base/one-copy.rkt`). It is the same on every
  system, in place of GApplication and a named mutex, and needs no port. The first deletes it, which tells the second that it arrived.
- On Linux the second start hands over its activation token too, without which a Wayland desktop does not let the running copy
  come to the front.
- Links of the program's own (#641) are given with `#:link-schemes`, whose rules are in `base/links.rkt`. A web page can send one, so what is no proper address, or no scheme of the program's, stops there and
  is noted in the log. The command line goes in as it is: a link is told from a file by its scheme, and Linux's `file:` addresses, which `%U` brings, become paths. A sign-in that waits for a link is asked before the program is.
- Recent files are a setting, and each is told to the system's own list too (`host/gtk/shell.rkt`, `host/win32/shell.rkt`).
- Settings and About are actions. `menu-bar-with-application` places them: in the application menu on macOS, else where the program's bar has them, else at the end of
  the first menu and in a Help menu.
- An entry of a menu may be a signal of entries, which is how Open Recent follows the list.

**Signing in through the browser** (#672, `windows/sign-in.rkt`). RFC 8252 with PKCE: the person's own browser, and the answer back by a port on 127.0.0.1 that the system picks, or by a link of the program's own. Each
sign-in has a state and a verifier of 256 bits. A request with another state, path, method or `Host`, or one that says a thing twice, gets a 404 and changes nothing, so a page that tries all ports can't end a sign-in. Eight
connections at once, 16 kB and ten seconds for each. What a sign-in opened is under one custodian, which its only outcome shuts down. Exchanging the code is left to the program, since services differ there and Rally then never
has a token. An owner may not start one.

**A web page** (#673, `windows/web-page.rkt`, `platform/web-page.rkt`, `native/rally-webpage`). The system's web view through the Rust library wry, in a window and a process of its own. On Linux it can't be otherwise, since wry needs GTK 3 and a process
can't have GTK 4 beside it. It is better on the others too: no code of a page or a web view is in the program, a crash doesn't end it, and who shows no page loads nothing. A view inside a Rally window is another matter (#550).
- The two speak in lines over the program's standard input and output. What comes is taken as a stranger's: a line has a greatest length, an address is checked, and the next line is read when the last was dealt with. No line makes the
  program do more than set a state or call `#:on-refused`. What goes is sent over the input and not on the command line, where other users of the computer could read an address.
- The page has no message handler, nothing kept, no permission, no download, no second window, and goes to named sites only. An address with a user's name in it or in any other odd form has no site. The site is worked out in both places by one rule, each with tests.
- Every page is held by the web view's own sandbox, or not shown. macOS and Windows see to that. WebKitGTK does only when asked, and ends the program when it can't, or in some containers goes on without. So the helper tries what WebKitGTK
  will ask of bubblewrap first. Rally's own sandbox can't hold the helper, as it allows no network and no window.
- WebView2 asks about going somewhere beside sending the request, not before it, and wry doesn't hear what it asks about frames. So on Windows every request for a page or a frame is also asked about as it leaves, and one to a site that isn't named gets an empty answer from the helper (`src/asked.rs`). What redirects there is the exception: that request has left.
- The page's processes inherit from the helper on Linux and Windows. They get neither its pipes to Rally (`src/apart.rs`) nor the program's environment, but for what a program with windows needs (`src/environment.rs`). So the switches of WebKitGTK and WebView2 for debugging, for another browser and for leaving out the sandbox don't reach them either. The addresses of proxies stay, with a password if one is in them.
- Nothing of a page's comes in the system's look without the window's title bar around it: no full screen, no question for a password (HTTP's own), and no dialog for printing where the web view lets us refuse it.
- A page that never stops: refusals are told by a thread of their own, ten a second at most, so the window waits for nobody and the interface thread has one short call at a time. Asked to close, the helper has five seconds and is then ended.
- Ubuntu since 23.10 allows what bubblewrap needs only by a rule of AppArmor. The `.deb` has one for the helper's file alone (`rally-bundle/web-page-rule.rkt`), put in as the package is installed and taken away with it.
- Where a page can't be shown, the person's browser gets its address. A text of the program's has none and fails.
- The macOS helper has no icon in the Dock, and a small menu, since the keys for copying and closing are a menu's there. On Windows the web view's folder is a new one each time and goes with the window: windows that shared one would share what
  they know while they are open.
- wry changes its interface about every other version. On Linux it uses WebKitGTK's GTK 3 form, which has no announced end; when it ends, this has to change.

**Services with no window** (#361). Each is a host service with a module of its own, and `(host-offers? 'global-keys)` says whether the desktop has it, which on
Linux is found out by asking. What it needs to know of the program, its id and name, `run-application` gives to `tree/service.rkt`. With `#:stay? #t` a program goes
on without a window until `quit-application!` or the person's Quit.

- Global shortcuts (`tree/global-keys.rkt`) run an action. macOS: Carbon's hot keys, which need no permission, as an event tap would. Windows: `RegisterHotKey`, to a
  hidden window the services share (`host/win32/service-window.rkt`). Linux: the GlobalShortcuts portal (`host/gtk/global-keys.rkt`, over `host/gtk/dbus.rkt`), where
  the person may choose other keys; it binds a session's shortcuts once, so a change opens a new session.
- A key that types text is refused: it would be taken from every program.
- Notifications (`mechanisms/notifications.rkt`): a click or a button comes back as one procedure with a choice, whatever the system. macOS: UNUserNotificationCenter,
  which raises in a process without a bundle identifier, so a program started by `racket` has none. Linux: `org.freedesktop.Notifications`, or in a sandbox
  (Flatpak, Snap) the Notification portal, which needs no permission of its own there (#570); each stands in where the other is missing. Not
  GNotification, which wants a GApplication. Windows: what an icon of the notification area says, which needs no installed shortcut as a toast does, but shows no buttons.
- The tray icon (`mechanisms/tray.rkt`): its menu is a menu bar's data, and follows the signals in it. macOS: NSStatusItem, with an NSMenu updated in place as the bar's
  are. Windows: the notification area's icon, which notifications share (`host/win32/notify-icon.rkt`). Linux: a StatusNotifierItem and a `com.canonical.dbusmenu`,
  two objects on the session bus; GNOME shows it only with an extension, which `host-offers?` finds out.
- Progress on the icon (`tree/app-progress.rkt`) is the program's and not a window's, as macOS and Linux have it. macOS: a view in the Dock tile. Windows:
  ITaskbarList3, for each open window. Linux: the signal of Unity's launcher, which KDE and Ubuntu's dock hear.
- Staying awake (`tree/keep-awake.rkt`, #494) is a value that is held, and ends with its custodian. macOS: an activity of NSProcessInfo's. Windows: a power
  request, one for each hold, where `SetThreadExecutionState` would have one for the thread. Linux: the Inhibit portal, or `org.freedesktop.ScreenSaver` and
  `org.freedesktop.PowerManagement`; GTK's own way wants a GtkApplication.

**Settings** (#347, `settings.rkt`) are signals that `keep-settings!` ties to a file. Until a program calls it, nothing is read or written, so a test
that requires a module with settings touches no file.

**One interface thread** (#365). `base/interface-thread.rkt` names it. There is none until a window opens or a loop turns; until then a
program builds what it likes on any thread. From then on what changes what shows checks it and raises on another thread, naming
`call-soon`, `call-now` and `signal-post!`: `signal-set!`, a property or the children of an element that is in a root, and the operations on windows. Looking is
free. Opening, closing and dialogs work on any thread, through `call-now`: the thunk is queued, and the caller waits for its result or its raise.

- Who turns the loop is `current-host-loop`. On a native host it is a thread of Rally's own (`'own`), which the first window starts, so a window lives
  beside a REPL's prompt or in a server. On the headless host the test turns it (`'stepped`), and the thread that does is the interface thread, so the
  check holds there too. The native hosts' own checks and the benches are `'stepped`: they look at the screen's state between turns.
- On a thread of its own the loop has nobody to raise to. Each event runs in a prompt, so what the invoker lets through is reported as
  an error in a thread is, and the loop goes on. In a loop that a program turns it is that program's.
- That thread, the pumps, the frame clocks and the watchdog are under one custodian made at the root (`host-custodian`), which no program can
  shut down.
- `wait-for-answer` nests the loop on the interface thread and waits on another.

**Whose parameters** (#365). A callback runs in the parameterization of the code that gave it: a window's own of its `open-window`, a queued thunk,
a timer or an answer of that call. A parameterization names thread cells, whose contents are each thread's own, and the loop is another thread than the
giver. So the settings kept are the parameterization and what the giver's preserved cells held, and both are in place while the callback runs. What a callback sets
by calling a parameter stays for the callbacks with the same settings, as if they had a thread of their own.

**Loops the OS runs itself.** While a window's edge is dragged or a native menu is open, the OS loops inside the call that
dispatched the mouse press, on the OS thread all Racket threads share. `host/native/turns.rkt` keeps them running: a backend's
pump is a Racket thread that does nothing but dispatch, the OS is asked to call back every few milliseconds (a run-loop timer
on Cocoa, a window timer on Windows), and that callback leaves atomic mode and lets the other threads run. Only the pump waits on top of native
frames, so they unwind in order. A resize callback queues the new size and gives turns until the driver has presented a
frame of it, at most 100 ms. No callback runs a frame or application code (#155).

AppKit runs a drag of this process from inside its wait for the next event, for as long as the button is held. A wait of the
scheduler's can give no turns, so while there is such a drag the pump does the waiting itself (`call-on-pump!`, #16).

This depends on Racket CS beyond its documentation, which says that a callback runs in atomic mode and that `start-atomic` and
`end-atomic` nest, not that a callback may end the atomic mode it was entered in. `rally-tests/rally-turns-test.rkt` holds each Racket
to it on every OS, with no window: 600 turns from callbacks under a C function and 600 under the OS's own loop, while other
threads sleep, collect, raise and are called back. Tried: Racket CS 9.3 on macOS (arm64) and Linux (x86_64), which pass;
not yet on Windows, nor on another version. Run it before moving to a new Racket. If it fails, `RALLY_NO_TURNS=1` is the fallback: turns never open, and Rally then needs only
what Racket documents. The price is what #155 was about. While an edge is dragged or a native menu is open, timers and threads stand still and
the content keeps its last frame; they go on when it is over. It is no parameter, since it is for a whole process (#155 describes
another way, that keeps them running).

**Loading on first use** (#441). What a plain window does without is loaded when it is first asked for, on whichever thread asks. Racket
does not keep two threads from instantiating one module at the same moment, and one that loads without the lock of the module registry spoils
it for the one that has it. So everything here loads through `racket/lazy-require` or `load-late` (`base/late.rkt`), which hold it, and
`rally-tests/rally-layering-test.rkt` looks for what doesn't. `rally/live`, whose door may be asked while the program is still loading, holds it for
all but the bodies of the application's own modules, which may wait for a window to close.
What is loaded late has a plain name, with no contract and no keywords: either is a macro, and to look one up Racket loads the compile-time part of
every module there is, 31 MB that stay (#612; `rally-tests/rally-late-names-test.rkt`).

Two threads therefore make AppKit calls, though never at the same moment. What must be seen whole by the other
(an autorelease pool, a present, an accessibility update) is atomic: `with-autorelease`.

**Where windows are, and whose** (#252). `open-window` gives a backend one immutable `window-options`. A window's place is
a `placement` (`host/native/placement.rkt`): its corner in its display, in that display's points, since displays of different
scales share no desktop measured in points; its content's size; and its state. A window given a place is brought wholly
into the display's work area by one pure function, `fit-window`, to which a backend tells what its frame adds. On Windows a
window that names no place is brought in the same way after the system has chosen one (#509). Wayland
tells no position, so x and y are `#f` on GTK. An owned window closes with its owner. A modal one is a rule in the driver
(`blocker`): the owner's input is dropped, and a press, a key or the close box there brings the modal window forward. The
OS is told too (`EnableWindow`, GTK's `modal` in a window group of the two), but no host runs a loop for it, so nothing
else stops.

**Popups past the window's edge** (#253). A menu, a list or a tooltip is an overlay of its window's root wherever it shows, and its
place is in the window's points, which may lie outside the window. So hits, focus, themes, accessibility and dismissal have one
rule each. Only two things differ: who places it, and where it is painted. When it does not fit in the window on its own side of its
anchor, or is above another that did not, the root asks its `popup-host` (`root.rkt`), which the driver makes from the backend's
`popup-surfaces`: a borderless panel on macOS, a `GtkPopover` without its look on GTK, a layered window that never takes the focus on Windows
(#295, `host/win32/popups.rkt`). The system places it, since on Wayland only
the compositor can, and the root takes the answer. It gets a frame of its own, transparent at the round corners, and the
pointer over it is posted as the window's, shifted by its place. One that has a surface keeps it until it closes, so it does not
jump. The rest stay in the window, which is cheaper and is all there is in a headless window.
A person who turns to the title bar or to another window, or a modal window that opens, closes them (`root-dismiss-overlays!`).

An overlay is as wide as its content's natural width, at most the room there is: content that takes all it is offered would be as
wide as the display. A menu that fits its window stays in it even where the window itself hangs off the display.

**Frame pacing.** `host/native/frame-clock.rkt` decides when a window that asked for a frame gets it: the first after a pause at
once, the next at the display's tick, or after 100 ms when the display does not tick. On Windows an OS thread waits for the compositor
(`DwmFlush`) and posts the tick as a message. On macOS each window has a clock, and a display link of its view, which follows the
display the window is on and is paused while no frame is wanted (macOS 14 and later; before, the clock goes by time) (#74). GTK has a
frame clock of its own, which rests too: a window without a frame for 16 ms gets one at once, and GTK shows it at once; one in motion gets
its frame at GTK's tick (`host/gtk/gwin.rkt`). Waiting for the tick first put what was drawn into the turn after it (#677).

**Dialogs on Windows** are calls that return when the person has answered, so each runs on an OS thread of its own, which makes
only foreign calls and posts a message at its end (`host/win32/dialogs.rkt`). Its COM calls, for the folder dialog, go through
`host/win32/com.rkt`: `ffi/unsafe/com` keeps objects with custodians, which such a thread has not. Objects that
Racket makes itself, such as a window's `IDropTarget`, come from `host/win32/com-object.rkt`, and live on the thread that has the windows.

Known gap: the Windows loops, dialogs and pacing above run in the checks on GitHub's Windows machines. A person has not used
them at a real Windows PC, and Rackmac's own windows have not run on this host (#54).

**Planned** (13.5 for services): each optional service of a host is a value the host has or lacks
(#38) in place of new fields on the positional struct.

**Packaged programs.** A program that uses Rally is packaged with `raco exe` and `raco distribute`
(`rally-tests/rally-packaging-test.rkt`). What Rally loads from its own folders is a runtime path, so it is copied in: the
fonts, and the AccessKit library when it is installed or has been built. On Linux and Windows see to that first, or the packaged program
runs without a screen reader's support and `accesskit-available?` says why.

### The sandbox (#414, built)

`launch-sandboxed-worker` (`rally/platform/processes`) starts a program that the system holds from its first instruction. It has the files it was given, no
network and one process. The interface has no switches to loosen that, and no start without protection: where the system lacks a part, it raises.

| System | How | Why so |
| --- | --- | --- |
| Linux | `rally_sandbox` sets no-new-privileges, a Landlock rule set and a seccomp filter on itself, gives up all capabilities, tries what must fail, and becomes the program | Needs no root, no user namespace, which Ubuntu restricts, and no installed `bwrap`. Landlock counts from its third version (Linux 6.2), the first that holds truncating a file |
| Windows | `rally_sandbox` makes an AppContainer with no capabilities, names it in the access lists of the files, starts the program in it and in a job of one process, and stays beside it | The one sandbox of Windows' that a program can set up without rights. Windows refuses a program with a fixed address there, which Racket.exe is, so the helper starts itself in the container and does Racket.exe's work (`racket.rs`) |
| macOS | `/usr/bin/sandbox-exec` with a profile, whose paths are parameters | Deprecated by Apple, yet the only way for a program that is not signed for the App Sandbox; browsers rest on the same part of the system |

- What is meant for the worker must not act on the helper, which nothing holds: its environment goes there under names of its own.
- The Linux filter leaves out what it does not know: control calls of devices go by a list, and calls that come as a structure in memory, which a filter cannot
  look into, answer that the system has none, so that programs fall back to those it can check.
- What is not held is in the manual. Names and sizes of files can be seen; the processor and the disk are not limited; what comes back is as untrusted as what went in.
- The helper is a program in a file named as a library, since `raco pkg` and `raco exe` find libraries and no programs.

### Extensions in a program of their own (#503)

An owner (section 5) keeps honest code to its part of a window. Code that nobody vouches for needs a wall: a process of its own, held by the sandbox above.
`rally/extensions` is the application's side (`windows/extension.rkt`), `rally/extension-program` the extension's, which loads nothing that draws.

**What there is already is used, and nothing is there twice.** The process is a sandboxed worker. What it shows is a view as data (`rally/description`), drawn by
`description-view`. What it asks for is a request as at a door: the same `door-operation`, in the same three levels (read, ask, act), answered by the same table. So a
program declares a request once for a model and for an extension, and a person meets one question.

| | |
| --- | --- |
| What it shows | Views as data, by name. The application places each with `extension-view`, or does not. No pixels, no elements, no code |
| What it hears | What the person does in its views, commands of its own that the person chose, answers to what it asked, and that it is to end |
| What it may ask for | The operations that the application gave it, up to the level that the person allowed. Files, the clipboard, notifications, windows and the network are none of these: it has them only as an operation that the application writes |
| Commands on linked things (#647) | It may add a command for a *shared kind*: a name, a test and a procedure that makes data of a thing, all the application's. The command is in the menu of each such thing. When the person chooses it, the extension gets that thing's data and no other. It cannot list the things there are, nor ask the person to point at one |

**Granting and withdrawing.** Nothing starts by itself. `rally-kit/extension-control` has a row for each extension with a switch; turned on, it asks with the system's alert, which says in words what
the extension may do, and offers all, read and ask, or no. The application keeps the answer, by `extension-digest` (a hash of the extension's files) and never by its name, so one that was changed is asked about again.
Off ends the process at once. There is no withdrawal of a part: the level is given when it starts.

**The person is not to take an extension for the application.** `extension-frame` puts its name and a way to stop it over what it shows, outside the view and beyond its reach. The view gets no key that the program keeps (`#:kept-keys`).

**What is refused in a view** (`description/extension-views.rkt`), beyond what a description can't say: more than 1,000 parts, 5,000 choices, actions and columns, or 50,000 letters outside of rows, cells and editors, since all of that is laid out
at once; a drag that names files, since the person would hand the target a file that the extension itself may not read; and a value for `presents`, with which
a row would pass for one of the application's things. A view with one of these is reported and changes nothing. What a view drags has a tag, and an application's target knows its own things by one. So the tags of an extension's drags and
drops are replaced by symbols of its own (`sealed-view`): its drops take its drags, and nothing else does.

**A question follows the person.** An alert after each refusal would stand in front of the switch that turns the extension off, and Rally can't tell a refusal from another answer. So a request of the kind `'ask` has to follow something that the
person did with the extension, one for each time and within a minute: an action, an activated row, Enter, a key of the view's, or a command. Events that come without a person, such as a grid's `#:on-need`, don't count. Without that an
extension may ask once, and then after a pause that starts at a minute and doubles up to an hour. Else the answer is `too-soon`.

**Names.** The extension's name and its commands' titles are what tells a person whose something is, so both have to be `extension-title?`: one line of at most 60 letters, with no parentheses, in which the name stands after a title, no
row of spaces, and nothing that shows as nothing or turns the order of letters round.

**Stopping.** The process is killed; it has no say. It is told first, and has half a second to end by itself, only when the application asks for that (`#:gently? #t`).

**When it hangs, the window does not.** Nothing here waits for an extension. Each event has a number, and the extension's side says when its handler is through with it. When one is out for longer than `#:patience` (10 seconds)
the extension's state is `'slow`: the frame says so and the person decides. It is not killed for that, since long work may be what it is for.

**Limits**, each of which ends the extension with a reason that the person can read, unless it says otherwise:

- Memory, 500 MB unless the program says otherwise, held by the system as for any worker.
- One message, 8 MB. In it at most 500,000 values, 100 deep. A view keeps to `description-limits` besides, and one that does not is reported and passed over.
- *The time that the application spends on it.* All of Racket's threads share one processor core, so a stream of messages could slow the windows although no message is large. After each message its reader rests for three
  times as long as the message took, which leaves an extension at most a quarter of the core. It does not end: the pipe fills and the extension waits. Most of what a view costs comes later, on the interface thread. So a view or a list
  of commands also waits until the last one was taken there, and until the interface thread has been free for three quarters of the time since then, by its own clock (`current-process-milliseconds`). What the application does itself
  counts too: a busy application slows its extensions, 2 seconds a view at most.
- Views that come faster than they are drawn are joined (`description/view-queue.rkt`), as from a place.
- Eight requests at a time, one question to the person at a time. More are answered `busy`.
- What it has not read: 1,000 messages, or 32 MB.
- What it writes for the log: 4,000 bytes at a time, 100 times a second; more waits in the pipe.
- 30 seconds to start.
- The processor is not limited by the system, as the sandbox's section says. A busy extension takes a core of the computer and none of the application's time.

**The wire** (`base/extension-wire.rkt`) is the process's standard input and output. A message is a length and then plain data in a small binary form of its own. Racket's reader and `fasl` were looked at first: both
turn a few bytes into a number of any size (`#e1e1000000000`), and both make structures of any kind. This one knows the values that a view and a request are made of, exact numbers of 64 bits, and only
the structures of `rally/description`. The extension's own output port is its error port, so that a `printf` harms nothing; what it writes there goes to the log, so much of it.

**What is not covered.** What the sandbox leaves open on each system: names and sizes of files can be seen, and on macOS the sandbox is one that Apple calls deprecated. What an operation gives away is the application's to judge, since
Rally can't know. The extension's code runs with the person's Racket, so a fault in that or in the system's sandbox is a way out. What an extension was told it can keep, and show again, but not send anywhere, as long as no operation sends for it.

**Costs.** A program without extensions loads none of this. Each extension is a Racket of its own: see `docs/BENCHMARKS.md`. Several in one process would share that, and could then harm each other, so there is no such switch.

**In a packaged application (#668).** An application of `raco rally-bundle` whose description says `(extensions #t)` carries a second Racket, with no module in it. It reads the application's own modules, which are files (#652), and
the bundle adds what an extension may require: `racket/base`, a few libraries of Racket's, `rally/extension-program` and `rally/describe`, with everything that those need, also while an extension compiles. The extension is started there with the same
arguments as from source. Starting the application itself once more, as pictures do, was tried twice and left. It would make a signed application one that runs any file given to it, with whatever the person had allowed the application.
The sandbox lets the extension read its own folder, this Racket, the collections and Rally. So it can read the compiled modules of packages that the application uses, and not the application's own files.
The rule that the description has to say so is the one of doors: nobody should ship this unnoticed. `rally/extensions` gives the names of operations too, so that a program with extensions needs no `rally/door`, and carries no door.

**Left out.** Finding, installing and updating extensions,
their folders' format and where answers are kept are the application's. Things of the application shown in an extension's view, still linked, wait for a program that needs it.

### Pictures decoded apart (#445, built)

`rally/pictures` decodes pictures in such a worker (`windows/picture-worker.rkt`; the program is `drawing/picture-worker-program.rkt`, which loads the Skia library and nothing else of Rally's).

- **It is the program's choice.** It takes a second Racket: about 0.4 s for the first picture on a cloud machine with Linux, and memory. An application of `raco rally-bundle`
  has no Racket, so it starts its own executable once more, with an argument that `rally-bundle/start.rkt` looks for before anything of the program is loaded (`base/own-program.rkt`); one of `raco exe` alone needs a second
  executable beside it. On Windows the access lists of Racket's folders are written to. A default would do all that in programs that show their own icons only.
- **No quiet way back.** Where there is no sandbox a picture can't be read. `picture-worker-problem` says so beforehand, and the program decides.
- **One worker for many pictures**, ended after 30 idle seconds. A new one for each would hold a bad picture apart from the next, and cost 0.4 s each time. With the kept one a photograph of 12 megapixels took 126 ms, against 62 in the program.
- What it answers is untrusted: the count of pixels has to be the width times the height and within the limit before room is made for them. All else ends the worker.
- One hook, `current-picture-decoder` (`drawing/gfx.rkt`), which only what comes from outside asks: `picture-from` in `native/clip-parts.rkt`, for all three hosts. A clip's picture is then answered later (`tree/answer-later.rkt`); a drop
  waits, since the system wants its answer during the drop. `read-picture` stays in the process.
- The Mac's TIFFs are still converted by the system in the program. Pasted HTML and RTF bring no pictures.

## 10. Tests and budgets

- An element keeps its properties in an immutable table, and has a table for its own state (`element-data`) only once
  something is kept there; engine code that looks at every element reads it with `element-datum`, which makes none
  (#162). An element takes about 180 bytes when it is made and 530 once shown (`rally-tools/engine-bench.rkt --only memory`;
  680 and 950 before, macOS, 2026-12-21).
- Racket's collector works differently in a program with windows (`base/start-collector.rkt`, `base/memory.rkt`, #431, #450, #681; Chez Scheme's own parameters). While a
  program starts nearly all it allocates stays in use, and Racket's collector copies it again and again: a third of the time until the first window of a small program, and nearly half
  in Rackmac, with 1,300 modules. So until then only what is new is collected, every 32 MB, and nothing is copied twice. `rally/startup` has that begin before a program's modules
  are read, which no module of Rally's can do by itself, since Racket reads all before it runs any. A process has one start, however many places and namespaces load Rally: the first instance's handler serves all (#685). To collect nothing for long is worse than Racket's own way: its table of hash codes for `eq?`
  grows by one step at each collection, and a start of 4 s took 21. A second after the first window opened, once nobody has typed or used the pointer for a second, the driver
  collects everything and has Racket keep a quarter of what is in use as empty memory, where it kept as much again. What is left at rest is live: of
  about 150 MB in Racket (Linux, 2026-12-28), 55 are Racket itself, 23 the libraries that Rally uses, and the rest is spread over some 180 modules of Rally's with no large one. A program that
  turns the loop itself gets no such collection.
  In the next pause the driver does it a second time (#702). Racket gives back to the system only blocks that are wholly empty, and after a start the first collection leaves many
  that are nearly so: a small window at rest on a Mac held 215 to 221 MB for the 147 in use, and 198 to 202 after a second one.
  On Linux the gallery holds 277 for 310, with 219 in use.
  Both of these leave in place what is in use, where it fills its blocks (Chez Scheme's `in-place-minimum-generation`, #753), so that it is not there twice meanwhile. The most that a small
  window holds is then what its start took: 225 MB on a Mac, 264 before. Later ones copy, as Racket does, for in what has changed for long, leaving in place takes longer.
  The driver does it again when half as much has been allocated since as is in use, 64 MB at least, and the program has been left alone for a second, or longer
  where the collection would take long (below); never while a file is read or an animation runs (#676). Racket would wait until twice as much is
  in use. A document that is closed allocates nothing, so what it held goes with the next such collection.
- Racket's own full collection does not come while somebody types (`base/put-off.rkt`, #712, #733). Racket collects everything when what is in use, or what is held with the empty memory in it, has
  grown since the last time by 8192 times its square root (`rumble/memory.ss`, the same in 9.0 to 9.4), and typing is what makes it grow: with a long document open, some letters took half a
  second. From the first input on, once the start is over, a collect request handler of Rally's reckons the same, and after each input it collects only the newer things. The driver takes the
  full collection in the next pause. That is the longer, the longer the collection is going to take: a second for 50 ms, 2 for 100, 8 for 200, and 30 at most. Whoever goes on typing at just that moment waits for it, and the longer somebody has been
  away, the less likely that is. **The bound:** when what is in use has grown by three times what Racket lets it, or what is held by four times, Racket collects everything, whoever is typing. With 350 MB in use that is some 460 MB more.
  - What is held must not grow for good meanwhile. A large thing takes a block of just its size from the system, and once that is empty Chez Scheme puts only smaller things into it (`S_find_segments` in its `segment.c`), so the next large thing takes a new block.
    It gives back only blocks that are wholly empty, only in a collection of a generation that it is told to do so for (`release-minimum-generation`), and only what is more than its reserve (`heap-reserve-ratio`). So from the first input on the reserve is a quarter of what is in use, each collection of older things gives back at once what it empties, beyond the reserve, and when what is held has grown by twice what Racket lets it each of them
    takes all but the oldest generation. What survives the third generation stays in it while that is under 32 MB: moved to the oldest, which nothing collects meanwhile, one small thing would hold the 16 MB of a block, and whether it does goes by the address the system happened to give, in one run of eight on Linux and in all on Windows. In the test of that pattern Rally held up to 546 MB more, and holds 60 to 300, by where the system puts the blocks, which stays level.
  - `collect-garbage` can ask for what is new or for everything, and not for what lies between. What is new alone let 1 MB a letter pile up in a large program. So for the
    next three generations, every 4th, 16th and 64th time as Racket does it, the handler calls Chez Scheme's own `collect`, with the arguments that Racket's handler gives it: `(collect g 1 g+1)`, but for the third as said above: `(collect 3 1 3)`, as Racket has it for its incremental mode.
  - Not a generation that has a lot in it, though (#745). What opening a long document leaves may all be in the third, and going over 350 MB takes 0.4 s, a freeze like the one that is put off. So while somebody is at
    the program, with an input in the last 2 s, only generations are collected that together hold less than 32 MB, and one that is smaller than 8 MB below a large one stays what it is, `(collect g 1 g)`, since garbage moved into the large one would lie there. While the
    program works, as when it opens the document, they are all collected, whatever they hold, which moves the document out of the way. After something large was opened (in use grew by half and by 64 MB between two inputs) the bound is counted from there, once until the next full collection.
  - Racket's log shows none of these collections, so the test times each letter instead of counting what is logged.
  - What the opening leaves is as much again as the document. It is collected once the program has rested for a second, without the longer pause, unless somebody has typed since: whoever waited for a document looks at it first. The same goes for what the start leaves.
  - This is sound since a collect request handler is where Chez Scheme's manual has a program call `collect`: every other thread is stopped then, and interrupts are off. What Racket does
    around its own collections it does in the collection of new things that follows in the same request: the size of the table of hash codes, finalizers of foreign things, the log, and the callbacks of
    `unsafe-add-collect-callbacks`. These callbacks are not called for the collection of the older ones; they are there to show that memory is collected. What only a full collection does, the memory of each custodian and the count
    toward the next, does not go by the generations between. Racket 9.0 to 9.4 have the same handler but for a message's wording.
  - Where Chez Scheme lacks `collect`, `collect-request-handler`, `bytes-allocated` or `current-memory-bytes`, or Racket is not on Chez Scheme, nothing is changed and Racket collects as it does by itself. With another rule in a later Racket the full collection
    comes sooner than is reckoned, as it would without this, or is put off a little early; the tests in `rally-tests/rally-put-off-test.rkt` would tell.
- On Linux GTK shows the finished picture of a window with Cairo (`GSK_RENDERER=cairo`, unless the variable is set). OpenGL does no more here, takes 59 MB when it draws in
  software, and is no faster (#612).
- A window's last frame is there as strips across it, 64 pixels high or a little more, each a node of Cairo's kind in what GTK draws (`host/gtk/strips.rkt`, #709). GTK draws again what differs from what it drew before, and a drawing area's own drawing
  counts as one thing, so it drew the whole window again for a letter: 10 ms in a large one. Now a frame changes the nodes of the strips that its damage touches; their pixels are the frame's own (#765). Textures would do too, but GTK's Cairo renderer copies every one of them for each frame. For that the area is of a class
  of Rally's own, a `GtkDrawingArea` in all but its snapshot function. A strip's edge lies on a whole point and a whole pixel at every scale of 120ths, so that two meet without a seam.
- `rally-tests/rally-manual-test.rkt` resolves both manuals together and fails when one names a binding of Rally's that
  neither documents, so a new public name used in the prose gets its entry in the same commit.
- The manual's tutorial (`rally/scribblings/tutorial.scrbl`, #256) shows the programs in `rally-demo/tutorial/` from their files
  (`rally/scribblings/program.rkt`), and `rally-tests/rally-tutorial-test.rkt` uses each as a person would. The recipes are examples that run when
  the manual is made. The programs name modules by relative path, and the one function `shown-path` writes them as a reader requires
  them, so moving a module (#29) changes its path in the programs and nothing in the prose.
- Everything runs headless; CI and agents never need a window. `raco test rally-tests` (Linux: `xvfb-run -a raco test
  tests`). The full suite runs on the owner's laptop against `develop`, or on GitHub's machines.
  GitHub's build service is used for two things only (Marc, 2026-12-23): release builds, and tests on macOS, Linux and
  Windows when Marc asks for them, real windows and all, since nobody sits at those screens. How to start them, and chosen test files while a change
  is made (Marc, 2026-12-25), is in `docs/RELEASING.md`. Since 2026-12-24 also
  for measuring how fast typing is, when Marc asks for it: `bench-all-N`, `bench-linux-N` and `bench-windows-N` (`bench.yml`).
- Pixels are asserted with probes and contrast checks, never golden images. `rally-tests/rally-states-differ-test.rkt` draws a control in two
  states and fails when the two look too alike; no picture is kept (Marc, 2026-12-23). Structure is asserted on layout, the
  accessibility tree and display lists, which are text (`runtime/display-list.rkt`).
- Time is the test's: the headless host has no clock unless a test gives one, so a change shows in the next frame, and a test of
  motion sets the time and looks (`rally-tests/rally-motion-test.rkt`). Nothing sleeps.
- A change that is to change nothing is compared with the code before it: `racket rally-tools/behaviour.rkt OTHER-CHECKOUT` (#454) runs the same
  script of input on each page of the gallery in both, at the root and through the driver, and compares as text what is painted, the
  accessibility tree, the focus, the pointer's shape, the caret, who heard each event and how many frames were made. `--only` takes a
  few pages. It says which step of which page differs first. No result is stored, so it can't be out of date.
- Property tests (rackcheck) for layout invariants, item-source changes and, from C2, `dock-apply`.
- Budgets: the owner's typing gate is about 16 ms from keystroke to screen for small and normal documents; huge
  files are best effort. A 100,000-row list scrolls within 8 ms a frame with memory proportional to the viewport.
  `rally-tools/editor-bench.rkt` checks the typing gate on any host, in the demo editor and in a rich text of 100,000 words with a table of
  500 rows (#406).
  `rally-tools/host-bench.rkt` and `rally-tools/host-frame-bench.rkt` measure frames per host, `rally-tools/avalonia-bench` has the first one's
  window in Avalonia, `docs/BENCHMARKS.md` has what was measured, and `rally-tools/engine-bench.rkt`
  counts the engine's work headless (layout hooks run, elements painted) and times it. Each performance change in
  #131 to #134 lands with a benchmark before and after.
  `rally-tools/start-bench.rkt` measures start allocation and rest memory; `rally-tools/component-bench.rkt` measures each control
  and each gallery page. `rally-tools/speed-suite.rkt` runs those the same way every time, writes the figures with the date,
  commit, machine and Racket version to `rally-tools/speed-suite.rktd`, and fails a check only against a saved budget.
- Tests by role and name over semantics, so a test, a screen reader and a recording name the same thing (#141):
  `rally/test` (`test.rkt`), for Rally's tests and an application's. It reads the tree the accessibility bridge sends, and
  clicks through the pointer's own hit test, so a test cannot press what is scrolled away or covered. It acts alike on the
  offscreen host and on a window of the headless window host. New tests of controls use it, not coordinates.
  Its `wait-until` blocks on what can change the tree (posted signals, deadlines, the host's events), so no test sleeps or
  polls to see something come; `test-theme` has the bundled Inter and one system's measures, for tests of sizes (#45).

## 11. The core redesign's changes

Rally's part of the redesign is three milestones: **C1** semantics, actions and one invoker; **C2** the text view,
the text package and the dock; **C3** views as data. Names below are the intended API; an issue may refine a
name, and this section then changes with it.

C1, C2 and C3 are built, checked on macOS; what is still to be run on GTK and Windows is said where it is. The sections
say what was built where that differs from what was planned. So is live redefinition (#151).

### C1. One semantic declaration per element (#120, as amended)

Each element type may give one hook:

```racket
(define-element list-row
  ...
  #:semantics (λ (el) (semantics #:role 'list-item
                                 #:name (property el 'label)
                                 #:states (if (has-state? el 'selected) '(selected) '())
                                 #:actions (list open-action)     ; or a hash, name to procedure
                                 #:presents (property el 'item)
                                 #:text (λ () (property el 'label))))
  #:merge-children? #t)
```

- `semantics` is an immutable, contracted struct: `role`, `name`, `value`, `states`, `actions`, `presents`, `text`,
  and from #150 `relations` (labelled by, described by, ...), `live` (announce a change) and `text-runs` (text to
  move through, with its selection), and from #180 `text-bounds` (where a range of it is drawn).
- What a live node now says is computed once (`accessibility-bridge.rkt`) and every host speaks it (#168): Cocoa posts
  an announcement, the AccessKit bridge gives it to a node of the window's own. An element without a description of its
  own gets what its describing elements say (#167).
- `presents` is **opaque to Rally**: any value, carried and never inspected. `text` is a string, a thunk giving
  one, or `#f`. Rally defines no generic over the presented value and never requires the kernel's
  `gen:presentable`; Rackmac fills both fields from it when it builds an element.
- The hook is per element, called with the element. The descriptor holds the hook, never per-element data.
- `#:merge-children?` (children's text and actions fold into this node, as a button's label and icon do) and
  `#:exclude-children?` (children are not nodes) are descriptor options and replace `'presentational-children?`.
  `#:out-of-flow?` (a popup) becomes its own descriptor option, so layout no longer reads an accessibility table.
- One reading of `element-semantics` feeds the accessibility tree, the text projection (Copy, Select All, "open
  this list as a document"), Find, the test handle (#141) and command arguments. An element that shows text or
  rows and gives no semantics fails a Rally test.
- `text` is read lazily: never on a frame or a keystroke, only when accessibility, Copy, Find or a test asks.
- Virtualised views (list, tree, grid, menu) keep a hook for the rows in view, as `'children` and `'active` are
  today, and each row's virtual node carries `presents` and `text` as an element's do. A context menu, a command
  argument and Copy of selected rows all need the row's value, not only its element's.
- Selection is read from semantics: a selected row's virtual node has the `selected` state.
- List, tree and grid elements accept a `select` action whose argument is a row key, so Find over the value (not
  only the visible rows) can reveal and select a hit in a row that is not on screen.

These four points are what Rackmac's presentation spec (`PRESENTATIONS.md`) needs from Rally. Rackmac fills
`presents` with its own presented value and `text` with a thunk over its `present-text`.

### What is shown, linked to its object (#647)

Rally's half of what CLIM calls presentations. The program's half is its types, its commands and how it finds a thing again;
Rackmac's `PRESENTATIONS.md` has both for Rackmac, whose type check is given to Rally as a predicate.

- **Rally carries a value and asks a predicate.** It has no types of its own, so there is one system of them, the program's. A contract
  can test a value but can't say what one kind is a kind of, nor what parts it has.
- **One thin layer, read from what is there.** `presents` is in the accessibility tree already. `#:objects` adds what a text and a
  canvas show, as `object-mark`s, and `runtime/root/objects.rkt` finds things by reading that tree when something asks. No table of
  things on screen is kept, so nothing is held for a window in which nobody asks.
- **A text's marks are not nodes** for a screen reader, which hears the names in the text itself. A canvas's are.
- **`#:object-menu` is looked up outwards** from the element that shows the thing, as `#:context-menu` is.
- **Asking** (`controls/ask-object.rkt`, `elements/object-question.rkt`) is a modal overlay with a hole for each candidate. It looks again only
  in a frame after something in the window's own tree changed (`watch-contents!`): not when the pointer moves, and it leaves the flag that the
  accessibility session reads alone. The ring round the current one is an element of its own, so that moving it repaints one place.
- **Owners** (section 5) may not list or look. They may ask, with a predicate the program allowed that owner (`allow-asking-for!`): one of their own
  would be called with every value in sight. The person's choice is what grants the value.
- **Staleness is the program's.** The value is that of the frame it was drawn in; the program looks it up again before it acts.
- **A kind is what Rally has to know of a kind of thing** (#706, `tree/kind.rkt`): a name, a test, a label, and a way to a key and back. It is no type system: kinds are not related to each other, and a thing may be of several. The key is plain data, since it is
  what a script, a recording and a client of the door can hold. `find` is told where it is asked from, because one key may name a thing in each open document. Its procedures run as the code that made it.
- **A command is declared once** (#653): `command` says what it takes, as `need`s, each a predicate with a prompt. `#:commands`, on any element, has a list of them. `runtime/root/offers.rkt` reads it where a menu, a key or a click
  asks, and nothing is kept. The struct (`tree/command.rkt`) has a procedure that starts it, given by `controls/commands.rkt`, so the root needs nothing of the layer that asks questions. The commands of all elements around a thing
  count, the nearest first, while of `#:object-menu` only the nearest does. A key alone is only taken for a thing that has the focus; a shortcut asks.
- **A command is an action** (#706): the struct is a subtype, so whatever takes an action takes a command, and `controls/commands.rkt` gives the action's procedure. There is no second way to run one: a menu, a key, a script, a door and `command-run-on` end in `run-command`
  (`tree/command.rkt`). It is also the one place that writes down what was done.
- **A command gets things as they are now** (#706). A need with a kind that has keys looks its thing up again before `#:enabled?` and `run`. Where it is run from is known meanwhile (`current-place`, `tree/request.rkt`), a parameter, as nothing that is declared once could be given it.
- **By keys and values** (#706, `tree/command-data.rkt`): what a command takes, as names. The needs say it already, a kind by its key and a record by its parts, so nothing is declared twice. A command that takes a thing by a predicate alone is refused when the program starts, and not when a client asks.
  What the program raises goes to whoever asked, and not to the invoker: a script and a client are told, and nobody may be at the window.
- **Who asked** (#700) is `current-author`, beside the place. Both hold only while the call runs that they were given for: what it starts for later has its parameters, and finds there a request that is over (#751). A text edit keeps the source `'person` and gets the author as an annotation of its own (`rally-text/state.rkt`). The source decides which Undo takes a step back, and people expect theirs to undo what an assistant did in their text. A program that wants
  otherwise gives such edits a source of their own.
- **A command is off for a thing** (#697): its `#:enabled?` may be a procedure of the first thing. It is called when a menu, a hint or a key asks, and nothing is kept.
- **A click for a command** is taken before the element hears it, and only the click: the press went to the element before. It needs the pointer to be where it was pressed, so that selecting a text that has a name in it runs nothing.
- **One thing for another** (#654): a `conversion` belongs to the program. It is part of a `need` and not of the window, so a command says from what it can be reached. Rally tries it when it looks for what lights up and again when
  one is chosen, since the thing may lead elsewhere by then. Several results are the person's to choose from. An owner's code is refused `conversion`, and may use one that `allow-asking-for!` names.
- **What a click will do** (#655) is one string, made by `mechanisms/command-hints.rkt`: `hint-line` shows it, and the accessibility node of what has the focus has it as its description. The line looks once a frame, after the pointer
  moved or something changed; a window without one does nothing for it.
- **A record is declared once** (#595): `base/record.rkt` has `define-record`, whose declaration is plain data (a key, a label, a kind, a default and a help for each part) and loads nothing that draws, so a program's requests can use it too.
  The kind says what is right and which control shows it. A contract is not read for this: it can test a value, but does not say what parts it has. The struct's guard checks, so its predicate is all the contract a program needs.
- **What is being filled in is not a record yet.** The dialog (`controls/ask-record.rkt`) keeps a hash in which a part may be `unset`, and makes the record when all of it is right. A form over a record that exists reports only records.
- **A command's need is a thing or a record**: `asked-need` carries the procedure that asks, so `controls/commands.rkt` does not load the form's controls for a program that has none. A command that begins with a record works on nothing that is shown.
  `command-run-on` runs a command with nobody choosing, and checks what the menu would have. An owner's code may not open such a dialog: it would look like a question of the program's.
- **Dragging and copying need nothing new**: `drag-data #:value` stays in the program, and `as-own` carries a reference.

### Text that recognizes things (#698)

A name that is typed or pasted into a text becomes the thing it stands for. `#:recognizers`, on any element, serves all texts in it; a `recognizer` says where names are and what one stands for, and both are the program's.

What others did: Acme and Plan 9's plumber decide what a text means only when it is clicked, so nothing is marked and nobody knows what would work. Apple's Data Detectors (1997) waited for a selection, and their menus grew long. Office's smart tags underlined whatever
looked like a name, which people switched off; Office 2010 kept only the menu. Potluck (Ink & Switch, 2022) found that writing patterns for free text is laborious. CLIM links only what the program printed. So here the names that a program already knows come
first and patterns second, the mark is quiet, and refusing one is in its menu.

- **It is a view's, not a document's.** What is found is a decoration set of the view's own (`recognition` in `elements/text/state.rkt`). It is in no property, transaction, history or copy, so a document can't tell others what somebody's program knew. What a person
  refuses is kept in the same place, and so ends with the view; a property would have marked the document as changed, and stayed in the file as a trace.
- **A key costs only moving the marks** through the edit. Three tenths of a second after the last one, `elements/text/recognition.rkt` looks at the paragraphs in sight, a paragraph over 8,000 characters in pieces. The program's procedures run on a thread, one search at a time, and an
  edit ends it. What was found is remembered by the text of its piece, so scrolling back shows it at once. `mechanisms/recognizing.rkt` is the matching itself, a function of a string: names are looked up by their first word, so 20,000 cost no more than ten.
- **A mark whose letters change goes at once**, since it would say something that isn't so. One that something is typed beside stays until it was looked at, so that nothing blinks.
- **A kind is enough** (#714): `(recognizer where kind #:key f)` takes the look-up and the label from a `kind` (`tree/kind.rkt`), and `f` goes from letters to a key, by itself where the letters are the key. The search gives keys, on its thread, and those are what is remembered. `found-things`
  asks the kinds as the names are taken, on the interface thread, with the text's element as the place. So overlaps are settled only then: a name whose thing is gone leaves its room to a shorter one. `#:name` with a kind is refused, since two places would say what a thing is called.
- **New data means a new list** of recognizers, as from `signal-map`. Rally can't see that what a procedure answers has changed.
- **Clicks and keys alone stay the text's** where it can be edited (`written-object` in `runtime/root/objects.rkt`), or a double click on a name would open a client in place of selecting a word. The menu, shortcuts and a click with a modifier reach the thing.
- **A screen reader** hears "X, linked", politely, when the caret comes onto one. There are no nodes for the marks, as for those of `#:objects`.
- **Owners** (section 5): recognizers count only for texts of the same owner, and the way outwards ends at the edge of an owned view. An extension's text isn't searched for the program's clients, nor the program's text by an extension.
- **It loads when the first view has recognizers**, so other programs pay nothing at the start.
- **Pasted text gets no trust by it.** It can only name what the program has already, and nothing runs by itself.
- **Cost of a key**, headless in the cloud, 30 December 2026, 20,000 lines with 96 names in sight, of 20,000 known: 5 ms, as for the same marks made by a program's own decorations, and 2.5 ms with no marks at all. In one paragraph of 110,000 characters: 8 ms, 8 and 4.
- Left out: fields of one line and cells of a grid, which know what they hold; and picking a thing by typing @, which is the way to be sure which of two is meant (#708).

### Diagrams (#642)

A diagram shows a program's things as parts, and lines between those that are joined. What it stands for, such as an org chart, the parts of a contract or
a workflow, is the program's; Rally has no kinds of diagram.

What others do: CLIM's `format-graph-from-roots` takes the roots, a procedure that gives a thing's successors and one that draws a thing. It draws once, and
nobody can move anything. CAPI's `graph-pane` takes the same two, keeps a pane that shows choice and lets a person move nodes, and calls
`graph-pane-update-moved-objects` afterwards. React Flow leaves finding places to the program, and tells a screen reader of parts but not of how they hang together.

- **The program gives things and what each leads to** (`mechanisms/diagram-source.rkt`): `(diagram-source things joined #:label #:key ...)`. The parts are the things given and all that is reached from them, so the roots alone will do,
  and so will the whole list. `joined` gives things, or `diagram-link`s where a line has a label or is dashed. A key that comes twice is one part (CLIM's `merge-duplicates`).
- **Finding places is a function of sizes and lines** (`mechanisms/diagram-layout.rkt`), with no element in it: layers along the way the diagram flows, few crossings, each part near the middle of what it is joined to. The same
  graph gives the same places, on every system. Lines that run in a circle are turned round for this and drawn as they are. Graphs that are not joined stand beside each other.
- **The window doesn't wait for a large one** (#665). Up to 500 parts and lines the places are found in the layout. Over that the texts are measured a few at a time, 8 ms between two
  turns of the window's loop, as only its thread may ask Skia, and the places are found on another core (`base/parallel-work.rkt`). The graph before it stays meanwhile, or nothing at first, and the element says that it is
  busy. A source that comes while another is being arranged waits for that one, which is shown first: dropped, a source that changes all the time would never be seen. A small one is shown at once. A part chosen by the
  program meanwhile is brought into view when it has a place. On paper, and where there is no clock, all of it is done at once.
- **A part that a person moved stays where it was put.** `#:places` has the places of those parts only, a hash from a key to `(cons x y)`, and `#:on-move` is given the new hash: data to be written and read, as a dock's layout is.
  The others stand where they are found, whatever was moved, so moving one part moves no other. An empty hash puts all back. Undo is the program's, whose data this is.
- **One element that draws its parts** (`elements/diagram.rkt`), as the list and the grid do, and draws only those in sight. Its nodes say what a part stands for (`#:presents`), so menus, commands, asking by pointing
  and scripts work on a part with nothing more (#647). Joining two parts by hand is such a command, one that needs another part. A part is a label with a line under it, an icon, a shape and a color. Controls inside a part, and a
  program's own drawing of one, can come later without a change to this.
- **The keys go by where parts are**: an arrow chooses the nearest part that way, and Shift with an arrow moves the chosen part. Return is `#:on-activate`.
- **A screen reader hears what joins a part** after its name: what it leads to and what leads to it, with the lines' labels.
- **`#:zoom`** is a number, or `'fit` to show all of it, never larger than its own size. On paper `'fit` makes a diagram as wide as the page (`paginate`).
- **Not in it**: opening and closing what is under a part (the program's `joined` gives nothing for a closed one), choosing several parts, and layouts that follow no direction.

### C1. Actions (#121, as amended)

```racket
(define save (action 'save "Save" #:keys '((meta #\s)) #:enabled? dirty? #:run save!))
(button "Save" #:action save)          ; an action is also a thunk
(menu "File" (list save close))        ; menus, toolbars and context menus take lists of actions
(column #:keys (hash '(meta #\s) save) ...)
```

- `action` is an immutable struct with a contract: `id` (a symbol), `title`, `keys`, `enabled?` (a boolean or a
  signal), and the procedure to run. It has `prop:procedure`, so applying it runs it through the invoker, and it
  fits every `#:action` that takes a thunk today. The five callback shapes (thunks, `#:on-change`, hashes of
  `(el arg)`, `#:keys` thunks, context-menu thunks) become actions and value callbacks.
- **Why a command is off** (#697) is a value in the place of `#f`: `(off-because why #:offer action)`, a prefab struct. There is no second option beside `enabled?`, so that a reason and the state it is a reason for can't
  disagree, and every source of `enabled?` carries it: an action, a command, an element, a submenu, a row, a description. Its cost is that a reason is true to `if`, so Rally asks `enabled-value?` everywhere, and the manual warns.
  `runtime/root/off.rkt` is the one place that decides what is said where: a tooltip while resting, at once when asked, with a panel only where there is a step to offer. The panel comes from `controls/menu.rkt` through the menu service, since the root knows no controls.
  An element with a reason of its own is a stop for Tab, as ARIA lets a disabled menu item keep the focus; what is only in something that is off is not, or a form that is off would be a row of stops that all say the same. A shortcut
  explains without taking the focus, since the person is typing. Lists skip such rows with the keys, because there the highlight is the choice. Crystal (Myers and others, 2006) asked why of everything and kept a record of each command for it;
  here the program says the reason, which is cheaper and in its own words. What changed a value is what stepping back shows (`rally/dev`).
- A key is written with its modifiers in any order, and `'meta` is the system's shortcut key; `keys.rkt` turns a
  key as written and a key as pressed into one chord, for `#:keys`, the menu bar and described views alike (#163).
  What the keys do in a text is one table per system there (`default-text-keymap`, #40), which the text field, the
  grid's cell editor and the text view share. `current-key-os` is the one place that says whose conventions hold.
- Keys in sequence and key profiles (#691). A sequence is `'(sequence key key ...)` wherever a shortcut goes. The root holds what was pressed so far
  (`keys-held`), with a sign at the window's foot, and nothing else has a state for it: whoever knows a sequence that goes on calls `await-more-keys!`
  and takes the key, and a lookup of the next one reads the keys before it from `current-keys-before`. A later key is an event of its own type,
  `'key-sequence`, so an element that has never heard of sequences can't type it or take it for a shortcut. `tree/key-profile.rkt` has the profile in use, one signal for the
  program: the text's keymap, shortcuts by a command's id (`action-keys-now`), and keys that stand for others, which the root translates for elements but not for
  shortcuts. An owner's commands get none by their id, and an owner can't set a profile, because it says which key is the person's Paste (`paste-check.rkt`).
  What an Emacs key leaves for the next one, a mark or a cut that goes on, is the field `doing` of a view's state; earlier cuts are in `cut-history.rkt`,
  only while the profile in use has keys for them. A Mac's own menu bar can't hear a sequence, so `windows/window.rkt` does, as with a command's further shortcuts; and
  Option with a key goes past the input method only where the profile uses it (`host/cocoa/text-input.rkt`), or dead keys would swallow it.
- A submenu (#79) is data too: `(submenu label item ...)`, to any depth, an item wherever an action is one. In a drawn menu its row shows a menu of its own, an overlay beside the row, while it is
  highlighted; Right, Return or a click goes in, Left or Escape comes out one level, and a command at any depth
  closes the chain, each menu telling its opener. The macOS menu bar keeps a nested `NSMenu` per submenu and
  updates it in place; a toolbar shows a button that opens the menu. On Windows and Linux the bar is drawn, so its
  submenus are the drawn ones; a tray icon's menu there has the system's own (#194).
  A pointer heading for an open submenu (inside the triangle from its last place to the submenu's near corners)
  leaves the highlight alone, and the row it stops on is taken after 300 ms (#197): the menu answers the list
  view at each pointer move and waits with `element-wake!`.
- `#:keys` maps keys to actions; a context menu is a list of actions; the menu bar data in `menu-bar.rkt` is
  built from actions. Done when the menu bar, a toolbar and a context menu in one test come from one list of
  actions on every host.
- A text field and a text view have a context menu of their own (#254, `edit-menu.rkt`): the standard editing commands,
  which the element it opens at runs. The same list is an application's Edit menu (#286): its actions have an `#:edit` and no
  `#:run`, so the element with the focus does them and where none does they are grey, or go to the menu's `#:run`: an application's one text. While it is open that element has the state `menu`, so its selection goes on showing.
- Every word Rally itself shows or tells a screen reader is in `words.rkt`, and `current-words` replaces any of them
  (#254). A test holds that no element or control has a name or a label in words of its own.
- An action's procedure is called only by the one invoker.
- Built with thunks still accepted wherever an action is, so an application can change over one command at a time.
- Two actions are `equal?` when their fields are, the procedure and an `enabled?` signal by identity. That is the
  skip rule of #146 for an action: one made again with a new closure counts as changed.
- An action may be a check item (`#:checked?`, a boolean or a signal; `'none` is a plain command) and may have an
  icon (#156). A menu bar, a context menu and a toolbar made from one list agree: a check item in the menus,
  off or on (an unchecked toggle is a check item too, #85), a toggle in the toolbar whose state is the action's
  signal and never the button's own, and the icon in every menu and on the toolbar's button. The native menu bar
  shows it as macOS does (#189), a template image.

### C1. One callback invoker (#117)

Every call Rally makes into application code (actions, value callbacks, observers, timers, deferred calls,
dialog completions) goes through one invoker, held in a parameter. The default catches every raise, not only
`exn:fail`, logs it to Rally's logger and returns a default, so one failing callback never stops a frame or
another observer. Since 0.16 the invoker is also given an `invocation`: the kind of call, the property's or hook's name, the element and
the owner (section 5, "Views from other code"), so a program can report by owner and apply limits of its own. Inside the hosts, one callback-defining form wraps every foreign callback the same
way, and `rally-tests/rally-host-callbacks-test.rkt` forbids a raw `function-ptr` or Objective-C block outside it.
Procedures that compute a value for Rally (a computed signal, an item source) are not callbacks: they raise to
whoever asked for the value.

### C1. The host interface and the public element module (#118), lazy signals (#119)

`element.rkt` splits into a public module with `contract-out` and `tree/element.rkt`, and `main.rkt` stops
re-exporting internals. The native backend interface becomes a contract that states what a host must provide;
the test backend proves it sufficient, and a later host has a specification to meet. That contract also names the
drawing seam (#134). Signals become lazy and ordered as in section 5, with a diamond test that counts
recomputations.

### C2. The text package (#122)

Built. The rope and edit model, once `rackmac-text` in Rackmac's repository, is `rally-text/` here (its name for good:
Marc, 2026-12-22). It keeps `contract-out` and its rackunit tests. It is layer 0 for Rally, requires
nothing of Rally, and the layering test holds it to `racket/base`'s libraries. Its Scribble manual is part of #122.

### C2. Rich text: the model (#363; built in the text package)

Paragraphs with attributes, and tables, in one text with its properties. `rally-text/rich-text.rkt` has the names,
and `rally/text` and `rally/editor` give them. The choices and their reasons are in the headers of `breaks.rkt`, `paragraphs.rkt`, `tables.rkt`
and `table-changes.rkt`; the main ones:

- What is said of a paragraph, a cell, a row or a table is on the line break that ends it, each thing a property of its own. A
  row and the table have a break of their own, an empty line, so putting in or taking out a row or column never changes another.
- The cells that a merged cell covers stay in the text, empty. A span is cut to the empty cells there are, so every text reads as
  some table and no text is hidden.
- All of it is functions of a text with its properties, for a program without an editor state. `keep-tables-whole` is what an
  edit that knows nothing of tables goes through; undo does not. A filter and `rich-text-transaction` carry this to a state.
- A size (a span, the column widths) is one value. Where two sources each changed it and the earlier is undone, the later value
  stands until it is undone too, and is read as far as it fits.

### C2. The multi-line text view (#123, as amended)

Built, with the decorations of #148. A rebuild, not a file move: Rackmac's `text-engine/view-core.rkt` is a
`racket/class` mixin that reads racket/gui-style events, which would break rule 7.

**Changed from the approved plan**, which said that Rackmac's `text-engine/layout.rkt` moves as it is. It does not
move. It measures one character at a time, so it cannot join Arabic letters, order Hebrew or place an emoji made of
several characters, and #149 has given every text in Rally a layout that can. `text-flow.rkt` replaces it.

| Module | What |
| --- | --- |
| `text-style.rkt` | a named text style: partial attributes, merged by priority. A theme names them (`make-theme #:text-styles`) |
| `text-decoration.rkt` | what the text package's decorations carry: a style, a hidden or replaced range, virtual text, an image or an element in the place of either, a line's prefixes, gutter marks, background, alignment and the space around it |
| `text-flow.rkt`, `text-flow/` | a text with its decorations, its tables and a width, as rows; pure questions about places. Only the rows asked for are laid out. A module for each part (#600): what a flow is, its tables, what a line shows, its pieces, rows, cells, the caret, and blocks |
| `paint-kit/text-flow.rkt` | draws those rows, their boxes and a table's cells (#600) |
| `block-index.rkt` | the blocks of a text with their heights, as a balanced tree; a value, so an edit gives another and shares what it left alone (#467) |
| `flow-heights.rkt` | that index for a flow, and what of it holds for the next flow |
| `text-flow/beside.rkt` | what stands beside the text and takes room from its rows, from piece to piece (#537) |
| `text-flow/carried.rkt` | the pieces that a flow takes over from the one before it, moved by what the edit added (#735) |
| `text-floats.rkt` | what stands beside, over or under a text, and where each is among placed rows (#537) |
| `placed-text.rkt` | rows of a flow at places on a surface, and the questions about points there (#468) |
| `page-layout.rkt` | a page's paper and margins, and where the pages of a flow start (#436) |
| `page-foot.rkt` | how much of what is tied to a page's lines fits at its foot, and what goes on at the next (#520); numbers only |
| `text-editing.rkt` | the editing core (#469): one view's state (selection, preedit), the commands as pure functions, the keymap value and what is composed. The text view, the text field and a grid's cell editor all edit by it |
| `text-geometry.rkt` | what the core asks of a text that is laid out: a struct property, which a `text-flow` has, and `line-geometry` for one line |
| `text-view-state.rkt` | the same for the text view, with where it is scrolled to, and completions |
| `line-editing.rkt` | the same for one line: a field's state and its commands, over the core |
| `elements/text-view.rkt`, `elements/text/` | the element, a module for each part: it paints placed rows, applies what a command returns, and tells the application |

- **One editing core** (#469). A command is a function of a document, a view's state and a geometry. The geometry answers what turns on the
  layout: one step as drawn or in reading order, the place some rows away at an x, the ends of a row, what is hidden, a table's cells. A `text-flow`
  answers for a wrapped text; one line answers with itself, so `Up` there goes nowhere. So a field and a cell have the undo, words, bidirectional
  caret and composition of the text view, and a password's dots are a line whose places are the letters behind them. What a word is, `base/text-words.rkt` says for all.
  The composition itself is a preedit on `text-view-state` (`view-compose` in `text-editing.rkt`) for the text view, the text field and a grid's cell.
- **Rows.** A line is laid out in pieces of about 1,000 characters, each starting where a row starts, so typing in a
  long paragraph lays out one piece again. A line over 10,000 characters is cut there as if it ended, so nothing walks a
  line of megabytes. Layouts are kept by content from one state to the next.
- **Aligned lines and the space around them** (#405). A line's decoration may say `#:align`, `#:space-before` and
  `#:space-after`. The start of a line is asked about for each of its pieces, so all of a long paragraph has its look.
  `'center` and `'end` move each row by a part of the width it leaves free, after the text is laid out, so they
  cost no shaping and are no part of a layout's key. The start is the side the line is read from, which the backend sets it
  against. `row-shift` in `text-flow/` is the one sum of indent and alignment, and every place on a row goes through it.
  Text that does not wrap has no width to be aligned in. `'justify` is part of the layout and of its key, since the
  letters stand elsewhere. `rally-skia` lets Skia lay the text out as at its start, so it wraps at the same places, and then shares what a
  row leaves free among its spaces; the letters drawn, the clusters the caret goes by and the lines under the text all take that from one
  table. Skia's own justifying is not used: it drops the spaces a row starts with, takes a tab for a space, and tells one of the two ways
  its glyphs can be read, and not the other, where they went. A row's leading spaces, all up to its last tab, and the last row stay; in Chinese and Japanese the
  places between characters are widened.
  A row's height is all it takes, with the space in it, so scrolling adds up rows as before; the row tells the space apart
  (`flow-row-space-before`, `-after`, `-line-height`) for the caret, a selection and a background, which are as high as the
  line, and for a paged view, which leaves it out at the top of a page.
- **Paragraphs' attributes** (#363) are shown as the look of a line: `paragraph-source` in `text-decoration.rkt` is the one place
  that says how. Their numbers are logical pixels, as a font's size is. Indents and prefixes are on the side the line starts
  on, which in wrapped text read from the right is the right (#418). With a view's `#:zoom` the lengths grow as the letters do (#477).
- **Lists** (#435). An item is a paragraph with a level, a marker and a format, and no list is kept as a thing of its own: `rally-text/lists.rkt` counts, in one pass over the breaks
  that say something, and keeps the result for the last texts, with the counts that each item was given. After an edit it counts again only from there to the first item
  that is given the counts it had (#728). So a number can't be wrong after an edit, an undo or a merge of two people's edits, and needs no step of its own.
  Other text ends a list, so its first item needs no mark that would go with it; an item that goes on after other text says so. `flow-heights.rkt` asks which items show something
  else after an edit, for only their lines are laid out again. The marker is a line's prefix, so it is in no text and no selection. On a cloud machine a key and its frame
  took 2.6 ms (median) in 100,000 words without items, 4.1 with every tenth of 2,000 paragraphs an item and 11 with all of them. Since #728, with 2,400
  items in 180,000 words on pages, Enter and its frame take 5 ms, 13 before.
- **Tab stops, borders and line spacing** (#477). The library lays a tab out to stops that are all as far apart, so a tab with a stop of its own is a box in the line, as wide as takes the
  text there (`tab-stops.rkt`); it is reckoned before the line is laid out, from the widths of what is between the tabs. A row knows whether its paragraph's box goes on above
  and below it, so boxes are drawn row by row, also where a page ends; when an edit changes what a paragraph says of its box, its neighbours are laid out again.
- **HTML and RTF of lists.** HTML has nested `ol` and `ul`, with `data-` attributes for what these can't say; Word's `mso-list` paragraphs are read by the number they show. RTF counts by itself, by
  a table of lists, so a list there begins wherever the numbers here don't follow. A reader gives each item the number the other program showed, and then takes off
  those that counting gives anyway (`without-needless-starts`), so that what was pasted counts on.
- **Tables** (#363). A row of the flow is what stands below another; a line is where letters, the caret and a selection
  are. In a text without tables they are the same. A table's row holds lines at places of their own (`flow-place`: the row, the
  line, x and y in the row), so what is about letters asks for places and what scrolls asks for rows.
  - A cell is a flow by itself over the same text, limited to the cell's characters, with the same cache. So wrapping, folds,
    direction and hits in a cell are those of any text, and a key lays out a piece of one cell.
  - Only rows in view are laid out, but a row lays out its cells whole, to know its height. A cell merged over rows gives what
    it needs beyond the others to its last row, and is drawn a part in each row. So a row can be drawn, or cut between two lines
    for a page, wherever the next one is.
  - Which rows a table has is read once, a step for each of its breaks, and taken over from one text to the next (#439, `tables-follow` in
    `rally-text/tables.rkt`). A row is kept with its places counted from its own start, so an edit reads its own row again and moves where the
    later ones start. What the edit was is found by what the two texts and the two property sets share. The whole table is read again when a line
    break of it comes, goes or says something else, when a merged cell might cover others than before, and when the table has no break of its own.
  - The caret stands only in a cell that is seen (`flow-stop`). `view-settle` applies that to every new state, and turns one range from
    a cell into another into a range for each cell of the rectangle; `corners` in the state keeps where it went from and to, which
    Shift goes on from. Typing and pasting then empty the cells and go into the first, as in Word. A selection with an end
    outside the table is a range of text, and an edit of it goes through `keep-tables-whole`.
  - Copying and pasting: `rally-text/table-text.rkt` has what the readers and writers of HTML and RTF share, and what is a table when it is
    pasted. A reader gives rows of cells with their spans, which are placed as HTML places them; RTF's edges and flags are turned
    into such spans. Cells, columns and ranges are counted while they are read, and past a limit the reader starts again and
    reads tables as lines, so whatever comes gives some text. The clipboard has no form of Rally's own: a copy inside a
    program goes through HTML too, so a program's own properties stay behind, while what is dragged within a view keeps them.
  - Which of a program's own properties typed text goes on with, the program says (`#:typed-properties`); a paragraph's go on to
    the next one by themselves. There is no rule that would fit all: a colour goes on, and a comment's range does not.
  - A document that cannot have merged cells says so in its extension, with a reason in the program's words. The filter keeps
    to it for whatever is typed, pasted or dispatched; the view asks, to turn the command off and to paste cells apart. Only
    `rich-text-transaction` passes the filter, so a program that merges cells with it itself has to ask `state-merged-cells` first.
  - Columns go from left to right in every text. A screen reader is told of a grid with rows and cells beside the text itself. What a
    merged cell covers is in its description, in words, since no bridge passes on the numbers (#419).
- **Heights** (#467). A flow lays out the rows it is asked for, a block at a time: a piece of a line, or a table's row.
  `flow-heights.rkt` keeps how high each came out in an index, a balanced tree whose nodes have the sums of characters, lines and
  heights below them, so the total, the block at a height and the height of a place each take a walk down the tree. What was not laid out is a
  gap, with a height guessed from its lines and characters.
  - From one flow to the next the index keeps what still holds. An edit makes a gap of the lines it touched, and of the blocks beside them
    that look at their neighbours (a table's rows, a fold's ends). Two sets of decorations or properties are compared, and gaps are made where
    they differ. Another width, font or theme makes all of it a guess: the old heights stand in until each block is measured again.
  - A source of decorations that is a procedure can't be asked what it says now about lines far away. While a program gives the
    same procedure, its answers for lines that did not change are taken to be the same; another procedure makes every height a guess. Rally's own sources say
    what they go by (`decoration-source-key`), so one made again of the same values is the same.
  - What is known is what laying the whole text out afresh would give. `rally-tests/rally-text-heights-test.rkt` compares the two after random edits.
  - The view measures the gaps in slices of 4 ms, with pauses, once nothing has changed for 300 ms, only while its scroll bar shows, and
    not in a text of more than 1,000,000 characters, whose bar goes on by what was laid out and guesses. A text of up to 5,000 characters is measured at once.
- **Placed text** (#468). A placement is a list of a flow's rows, each at a place on a surface and showing between two heights. It answers
  what is at a point, where a position is, which rectangles a range has. The text view's scroll makes one, each row below the one before it, and
  painting, the pointer, the drag, the caret and the semantics go by it alone, never by the scroll. Nothing in it takes the next row to be below the last: a row may be cut
  between two lines, stand apart from the one before it or stand in two places. That is what a paged view needs (#436): its pages are placements over one flow, painted and
  hit by the same functions.
- **Scrolling** is kept as a position in the text and a distance below its row, never as a height from the top, which
  an edit further up would change. The scroll bar goes by the heights above, all that a row takes with the space around it. The thumb
  is drawn in half pixels, so that not every block that is measured moves it. While it is dragged the thumb stays under the pointer. `view-rows` and
  `view-scroll-fraction` still reckon in rows, for a program that has a flow and no view. A
  press beside it goes a page, again while it is held. The bar's behaviour is one module, `paint-kit/scroll-bar.rkt`
  (#176): an element says where its thumb is and how to scroll to a fraction and by a page, and hands the bar the
  pointer events on it, measured along the bar from its track's start. A bar has an axis, so an element may have one
  each way and holds one at a time. The scroll area (#176, #177), the data grid (#106) and the list (#312) use the same one. Under
  direction `'rtl` all four put the bar for up and down on the left, and a scroll area counts its sideways offset, and
  the bottom bar's track, from the right (#182); the grid's columns run from the left either way. A held
  page stops when a page moves nothing, so no clock runs at an end.
- **Springy scrolling** (#384) is the scroll area's, under a theme with `'springy-scrolling?` (macOS) and without reduced
  motion. Two fingers pull the content past its end, less the further it goes, and it springs back; a flick that arrives at
  the end runs past it at its own speed. The offset stays at the end, and what shows past it is a number of its own
  (`paint-kit/overscroll.rkt`), so nothing that reads the offset sees it. It needs a scroll's phases, which only macOS tells.
  The root sends all of one scroll, with its momentum, to the element that heard it begin.
- **Zooming a text** (#384). `#:on-zoom` hears by how much to multiply, from a pinch or the wheel with Command or Control
  (`zoom-behavior`). The size is the program's, in its `#:font`; the view keeps what is under the pointer where it is. A
  pinch is followed as it comes, with no motion between, which would only trail the fingers.
- **An overlay** is a tree of its own under the window, so it would read as the window does, not as the part of
  the window it belongs to. `root-open-overlay!` takes `#:from`, the element it opens for, and gives the overlay that
  element's theme and direction unless it was given its own (#195): a context menu, a popup, a toolbar's menu, a
  submenu and a tooltip all pass it. Right to left, a submenu opens to the left, the arrows that go in and out
  swap, as do the bar's arrows between menus, and a text wider than its string starts at the right (#200).
- **What an overlay does with the focus and the pointer** is its kind (#214). A `'menu` takes both, and a press outside closes it
  and goes no further. `'suggestions` can be pressed but leave the focus where it is, and a press outside closes them and
  still reaches what it hit. A `'tooltip` has neither. There is no flag beside the kind. The element that suggestions opened for is not
  outside them, or the button that closes a list would close it at the press and open it again at the click. An overlay is
  given what it is beside, a rectangle or a thunk that is asked in each frame, and never a place of its own, so where it goes
  is for the root (and, with #253, the host) to say. Whoever closes one but the program goes through `root-dismiss-overlay!`'s
  procedure, which tells its opener.
- **Held past the edge**, a selection goes on every 50 ms, faster further out. The clock is the root's
  (`element-wake!`), so nothing runs unless an element asked for it.
- **Shown and written.** A piece keeps which characters shown stand for which in the text. The caret passes a replaced
  range in one step and hidden text in none; Copy and the semantics read the text. A place beside a hint may be drawn
  on its far side where two directions meet, so a step of the arrow keys counts only when it is on the way as drawn.
- **Decorations** come in sets, which move with every edit, or from a source, a procedure asked only about the lines
  laid out. A view takes its own beside those the document's extensions provide. When an application has not made new
  ones after an edit, the view moves the old ones, so a fold does not slip off its text.
- **Two views of one text** share a signal of the document. Each has its own caret; one given a document it did not make
  maps its places through the difference between the two (`changes-between` in `rally-text`). That is one replacement, so
  an application that keeps the text itself may say what it did with `#:change`, a transaction (#391): the view uses it
  when it leads from the text held to the text given, and takes its selection. The two properties arrive one after the
  other, so the view looks after each is set and takes the change once they fit.
- **Undo is the person's.** The view and the text fields sign what the person types, pastes and deletes with the source
  `'person`. The Undo key takes back the latest of those, also when a program or someone else has edited since, leaves
  the others' changes, and scrolls to the place ("Undo by source", below).
- **Repainting.** The view is a relayout and a repaint boundary. Its painter reads its own properties and state only
  (#147).
- Finding and replacing (#285): a search is a value of the text package (`rally-text/search.rkt`), asked of any text, with a
  bad pattern a search that finds nothing and says why; `search-source` marks its matches in view, and Replace All is one
  transaction. The find bar is the application's.
- Zoom (#284) is `#:font` given a `text-style`, a value or a signal: laid over the theme's font where any control's look is
  resolved, so it is no feature of this view. Styles in decorations are factors of the element's font and follow it.
- What it does not know: grammar, document structure, Markdown styles and link opening. Those reach it as decorations
  and commands.
- **Cost** of a keystroke with its frame, headless, 900 by 800 at scale 2 on the owner's Mac: 2 ms in a text of 60,000
  lines, 3 ms in a line of 100,000 characters, 6 ms with 1,000 styled ranges in view (medians; the slowest 9 ms).
- **Images and elements** in a range's place or as virtual content (#174) are a run of the paragraph that is only room
  (`make-box-run`), so wrapping, direction and the caret treat them as one character. The flow
  draws the images. An element is given as inputs with a key. The flow asks how large it is and never makes one; the
  view makes, lays out and places those in view in its own layout, and lays the rows out again when one is another size
  than they were laid out with. They are children of a layer that clips at the text's edges. Out of view they leave the
  tree and are kept with their state, 500 of them; the one with the focus stays.
- **What assistive technology is told** (#150, #179). The runs, the caret and the selection are of the document alone, so a
  position means the same to a reader and to the text. What is shown and is not in it, a hint, a replacement or an image,
  is a node under the view, as an element in the text is, and each has the extra property `text-range`, the range it
  stands for. An image is named by its `#:description`; `""` leaves out one that only decorates. A node keeps its id
  while edits move it. Line prefixes and the gutter are not told.
- `rally-demo/editor.rkt` (#125) is an application on Rally alone: a dock of text views, actions, a menu bar, folding and
  search. `rally-tools/editor-bench.rkt` types into its whole window and fails when a median key is over 16 ms. It also sends keys through
  the host's loop, and tells the program's work from the wait for the frame (#406). On the owner's
  Mac, in a Cocoa window of 1000 by 700 at scale 2, from the key to the frame handed to the window system: 3 ms in a
  page of prose and in 60,000 lines, 6 ms with the text shown twice, 7 ms with 1,000 styled ranges in view, 9 ms in one
  line of 100,000 characters (medians, 2026-12-21). GTK and Windows were run on GitHub's shared machines only: `docs/BENCHMARKS.md`.
- **Where a position is, and drawing over the text** (#351). `text-view-position-rect`, `text-view-range-rects` and
  `text-view-position-at` answer from the rows in view, in the view's coordinates, with document positions even while an
  input method composes; a position in a fold or out of view has no rectangle. `#:overlay` is a painter the view runs as
  its type's `#:paint-over`, so it is recorded with the view's own painting and is drawn again whenever that is.
- **Styled text** (#380). Seven text properties have agreed names (`rally-text/styled-text.rkt`): bold, italic, underline,
  strike, code, link and heading. They say what a word is; there is none for a colour, a font or a size. The view shows its
  document's with `styled-text-source`. Copy and a drag give HTML and RTF beside the text when something has a style;
  `#:styled? #t` lets a paste and a drop take them, and without it pasted text takes the style around it, which suits a
  program's source. `rally-text/html.rkt` and `rtf.rkt` convert, in Racket alone, each with a writer and a reader in a folder of its name (#603, #604). What they read is not trusted: nothing is
  loaded, hidden text is dropped, links are of four kinds, and past the limits in `text-runs.rkt` the answer is `#f` and the
  plain text is pasted.
  Under `#:styled? #t` the person styles too (#343): the commands `'bold` and `'italic` switch what is selected, or what is
  typed next (`switched` in the view's state, until the caret moves), and `'paste-plain` leaves the styles behind. Properties
  still do not grow at their ends. An edit by the person brings the style of the character before it as properties of its own
  (`in-style` in `text-view-state.rkt`), so a program's edits and views that are not styled are as they were.
- **A list of choices at the caret** (#352). `#:completions` is a function of the document and the caret, run on a thread
  and under a custodian of its own, as `task-view` runs its work; a new question or a caret that moves cancels the one
  that is out, and an answer for another text or caret is dropped. The list is an overlay of the kind `'suggestions`,
  so the focus and the input method stay with the text; the view passes it Up, Down, Page Up and Page Down, takes Return
  and Tab as accepting, and the root's Escape dismisses it. Accepting is one transaction with the event `'complete`.
  The chosen entry is the view's active row, which is what a screen reader follows.
- **Several selections** (#355). A view's state holds the text package's selection value: sorted ranges that never overlap,
  one of them the main one. `text-view-state-anchor` and `-caret` are the main range's, so code that knows one caret goes
  on working. A movement is written for one caret and made one for all by `at-each-caret`; an edit goes through
  `multi-transaction`, one change set and so one step of undo. Where each other caret is drawn and which x it keeps to
  is in the state's `others`. A screen reader has the main range as the text's selection and a polite live node with the
  number of them. macOS is told each of them besides (`text-content-ranges`, `AXSelectedTextRanges`, #563); AccessKit, on Windows and Linux, takes one. Alt-click, Alt-drag, Alt-Shift-drag and
  Alt-Mod-Up and -Down are bound by default; the two commands that select matches are not, since applications
  use Mod-D and Mod-Shift-L for other things.

### C2. Documents in pages (#436, 0.21)

`#:pages` of a text view, a `page-setup`, shows its document on sheets of paper, edited there as anywhere else. `paginate-text` prints the same
sheets, and `paginate-text-soon` a few milliseconds at a time while the host's loop goes on (#630). What a program needs of this first came from Rackmac (#363, "Room for pages").

- **One view, not a second one.** Pages are a property of the text view. The document, the commands, the selection, undo, input methods, dragging and what a
  screen reader is told are those there are; only where rows stand differs, which `placed-text.rkt` was made for. So switching pages on and off
  keeps the caret and the undo history.
- **Pages are never in the text.** What is in the text is what a person sets, on a paragraph's break as its other attributes are: `'page-break-before`,
  `'keep-with-next` and `'keep-together`. A view without pages keeps them and shows nothing. A page break is said of the paragraph it comes before,
  so there is no character for it that a search or a copy would meet. It belongs to where the paragraph starts: Enter leaves it with the first of the
  two, and joining two paragraphs keeps the first one's (`rally-text/table-changes.rkt`).
- **A page is a mark** (`mechanisms/page-layout.rkt`): a row and how far down it the page starts. A page shows from its mark to the next one's. That says it all:
  the space above a paragraph is left out at the top of a page by a mark below that space, and a table's row that is cut is a mark inside it.
- **Where a page ends** depends on its mark and the text after it, and on nothing before. It is the last place that the room allows, moved up for: a break
  that the person set; a single line of a paragraph left alone at the bottom or the top; a paragraph kept together; one kept with the next, as every heading
  is. Rules that would leave a page empty give way. A table's row goes to the next page whole, unless it is higher than a page. Where a row is cut, and where a
  merged cell goes on below the row that a page ends with, each line goes whole to the one page or the other: the lines of two cells do not end at one height,
  so the next page starts at the top of the first line that does not fit, and leaves out those beside it that did.
- **What an edit costs.** Each page is kept with the stretch of text that was looked at to end it. After an edit, `flow-heights.rkt` already knows which
  blocks may be another height; a page whose stretch has none of them still holds, and pages are chained by their marks, so once one mark falls
  where it was, all the rest are found again. A key works out the pages up to those in view. The others are worked out in the slices in which heights are
  measured, and until then the number of pages is reckoned from the height. The place where a page ends is looked up in the index of heights, so a page costs
  a few rows laid out and not all of its own.
- **Scrolling** still keeps a position and a distance from its row, so an edit further up moves nothing on the screen. The distance may be below 0: above the
  first row of a page there is its margin; and 0 at that row is the page's upper edge. `elements/text/sheets.rkt` turns a place on the desk into that and back. A view with pages goes to its place by the height of the sheets, which is known, and the bar too. A jump
  to a page that is not worked out yet works out those before it at once.
- **The size.** A unit is a point of paper, as in `paginate`, and one pixel on the screen, unless the setup's `#:scale` says how many pixels a point is: 4/3 for a text whose
  sizes are 96 to the inch (#524). A sheet wider than the view scrolls sideways. The text's width is the
  paper's, so resizing the window lays nothing out again. `#:wrap?` and `#:measure` have no say then.
- **Side by side** (#521). `#:pages-across` puts the sheets in rows, so many in each or as many as there is room for, and nothing else knows of it: which rows a page has, what an edit costs and what is
  printed are as before. `sheets.rkt` says where sheet n is, by its number, so whoever asks for a place on a sheet asks with the page and not only its paper. A row is as high as its highest sheet. The view's place
  is still that of one row of the text: of the first page at the view's top that has text there.
- **A table's row higher than a page** (#521) starts and ends pages in its middle. In the margins between two of them the distance from its top fits a place on the one page and one on the other, so the state
  says which page it is too, counted from the first that the row is on (`text-view-state-part`), and only there. An edit elsewhere then leaves the view where it is.
- **Zoom** (#521) draws the sheets with all that is on them larger or smaller, and lays nothing out again, so each line and page ends where it does at 1. Everything in
  `elements/text/` goes on in the text's own units: what comes from outside is divided by the zoom at the edge (`unzoomed`), and what goes out multiplied (`zoomed-rect`). The scroll
  bar and elements in the text keep their size of letters; the elements get that much more room. A line of a table or a box is a whole number of pixels as it is seen.
- **Headers and footers** are the setup's, a function of the page's number and the count that gives a string, centred, a rich text, an editor state, which is shown as its own extensions
  decorate it, or a `page-line` of up to three of those, at the left, in the middle and at the right (#521). They are shown and printed, and
  edited in the page when they are answered as a `margin-text`. Another function with the same paper and margins moves no page.
- **A page break** is Command-Return, or Control-Enter. The same key at the start of the page takes it out: there is no character to delete, and Backspace joins two
  paragraphs as it always does. In an empty paragraph it makes another page, since that is a blank page wanted.
- **A break inside a paragraph** (#611) is the one that is in the text: a character with the property `'page-break`, since it belongs to a place between two letters. Its line is
  laid out in pieces that end behind such a character, and the row that a piece starts goes to the next page. The character takes no room.
- **A table's heading rows** (#521), those from the first with `'heading-row`, stand again at the top of each page that the table goes on to, unless they take half a page. The room for them is
  taken before the page is filled. They are drawn there and nothing else: a place in the text is in one row, so the caret, a selection and a screen reader are in the first ones.
- **A table's lines** (#532, `rally-text/table-look.rkt`) are properties on the breaks, as its widths are, and each place of the grid has its line: the wider of what the two cells beside it say, or
  the table's. Where a page ends in a table, a line closes it. A line may be double, dashed or dotted (#628). Of a double one its two parts are drawn and the gap is left out of whatever crosses it (`draw-between-gaps!`),
  since what is under it may be a fill, a selection or the page. The faint lines of a table without any are a part of the view's style of its own, `table-guide`, drawn only where the text is edited.
- **How high a row is** (#628) is what its cells need, or with `'row-height` at least that much, or exactly. Where the words of a cell stand (`'vertical-align`) moves its lines and never makes a row higher: heights are found from what
  the cells need (`room-above`, `room-below`), and places from the heights (`first-y`), so neither asks the other in a circle. An exact row is cut at its edge, as every row of a table is when it is drawn.
- **Where a table is** (`'table-indent`, `'table-align`) is in its edges: the first is not 0. RTF from word processors has every table start before the text by its cells' margin; that is read as no indent.
- **The line below a table.** The break that ends a table begins one more line, which a person needs to write on below it. A view that is only a table leaves it out with `#:line-after-table? #f` (#583): the flow then
  ends with the table's last row, and no caret stands behind it. That is the view's to say too.
- **Sections** (#621). What is in the text is only that a section starts and its name, `'section` on a paragraph's break, which stays where the paragraph starts as a page break does. What the name
  means is the view's `page-setup`: `#:sections` has a setup for each, so the same text can be shown with other paper, and a view without pages needs nothing of it. A section always
  starts a page. A table is in one section, or its columns would have two widths.
  - *The flow* has a width for each stretch of the text (`flow-width-at`) and not one. Another width measures again only what lies in the stretches where it differs.
  - *The pages* go by a plan: the sections, and how high headers are. Each page keeps where it stands: its section, its number, how far down the desk it is and how much room it has. What
    ends a page is as before, its mark, the text after it and its room, so an edit in one section leaves the pages of the others.
  - *The desk* is as wide as the widest sheet, with the others in the middle. Where a sheet starts is the sum of those before it, so the sheet at a place is looked up and not divided out.
- **A header higher than its margin** (#629) takes the room from its own page, when the setup says how far from the paper's edge it stands. Without that distance it is in the
  middle of the margin and cut, as before. How high it is has to be known before the number of pages is, so it is asked with a count of a thousand more than the page's number, on the screen and on
  paper alike: another count can then not move a line. A header takes three quarters of the room at the most.
- **The foot of a page** (#520). A character with the property `'foot` ties a name to its place, as `'page-break` is a character's. What stands at the foot for a name is the setup's to answer (`#:foot`), as
  what a section's name means is. What a footnote is, its number and its order are the program's; Rally keeps the room, and moves the text with its line.
  - *How much fits* (`mechanisms/page-foot.rkt`) is numbers only. A line's name is on a page when the first row of its text finds room there; what is left goes on first at the next foot. The foot takes three quarters of the room at
    the most and leaves the page's first row, so every page moves on in the text or in what is left of its foot, and the pages end. A page past the text's end is a mark whose skip is `'over`.
  - *An edit* costs what it did. A page keeps what its foot holds and what goes on from it, so a page holds again when its stretch of text, what came over to it and the heights at its foot are the same. The setup's functions
    are not watched: another answer is another setup, and only the pages whose foot differs are worked out again.
- **Texts edited in a margin** (#622, `elements/text/margin.rkt`). A `margin-text` is a document with its callbacks. It is edited in a text view, a child that lies exactly over what was drawn, on one sheet without margins,
  so keys, input methods, undo and a screen reader are those there are, and nothing moves when it opens. The document stays the program's: an edit goes to its `#:on-change`, and the next setup answers with the new one on
  every page. The child does not scroll; the page view brings its caret into sight, and moves it to the page that has the caret when the text goes on over two. It closes when its text or its page is gone.
  It ends with a line break that stays, or a place at the very end would have no paragraph to keep its attributes.
- **The space between two paragraphs** is what both ask for, or with `#:paragraph-space 'larger` the larger of the two (#531). That is the view's to say and not the text's.
- **Printing** (`paginate-text`) is the same view on a surface of one sheet, page by page, in a light theme and without a caret or a selection. The rows are whole
  pixels high on every surface, so a page ends at the same line on the screen and on paper.

Breaking lines and pages exactly where another word processor does is not promised.

### C2b. Pictures and boxes beside or over the text (#537)

A picture or an element stands at a place of its own, and the text goes round it, or stops above it and goes on below, or runs under or over it. `#:floating` of a text view says what stands
there for a name, a `floating` value, and the character property `'floating` ties the name to a place in the text, as `'foot` does (#520). What a file format means by an anchor is the program's.

- **It belongs to a character.** So it moves, is copied, deleted and undone with the text, and nothing about it is kept beside the document. An object replacement character (U+FFFC) that has the property takes no
  room in its line, as a page break takes none; any other character that has it shows as it is. A press on a picture selects its character, so that Delete takes it away.
- **Where it stands** is said across (`#:x`, a number or a side, from the text's left edge or the paper's) and down (`#:y`, from its paragraph's first line, from its own line, from the page's text or from the
  paper). In a view without pages there is no paper: what goes by it goes by the paragraph.
- **What the text does** is `#:stands`. `'over` and `'under` take no room and change no line. `'beside` makes the rows next to it shorter, `'between` leaves no row next to it. Rows stand on one side of a box, the
  wider one, and where less than an inch would be left they go on below it.
- **What takes room goes by its paragraph alone.** Its height from the page would make the lines go by where the page starts, and the page by its lines, round and round. By the paragraph all follows from the
  text before it. For the same reason a page is ended above the paragraph that has the box when the rest of the page is too low for it, as for a picture in a line, so that no row stands beside a
  box that is on another page. A box higher than a page's text is taken to be as high as that.
- **How the rows are laid out** (`text-flow/beside.rkt`). The library that shapes text lays out a paragraph at one width. But a long line is laid out in pieces already, each starting where a row starts, so a
  line beside a box is cut into pieces too, where the room changes. What reaches from above into a piece is part of what the piece is made from: a list of boxes, each with how far below the piece's top it begins and
  ends. One piece passes what is left of them to the next. Text that has no box near it asks nothing and passes nothing.
- **What an edit leaves alone is taken over** (`text-flow/carried.rkt`, #735). An edit makes another flow of all of the text, and so do decorations that a program gives anew, though nearly every line in view is what
  it was. The new flow is told the one before it and the change between them. It reads off the pieces that were laid out where the two say something else: the text, the properties, the numbers of list items, the decorations,
  each with a line around it, since a piece also goes by the line before and the one after. A piece that meets none of that is moved and not made again. A piece is laid out anew when it is part of a line, holds an element,
  or a fold goes out of it, when something stands beside the text, or when more than 100 places differ. `rally-tests/rally-carried-lines-test.rkt` compares it with a fresh layout after random edits.
- **Finding what reaches a place** starts at the paragraph of a box that nothing from above reaches. To know that a box ends before the next one's paragraph, the text between them is laid out as it is without
  boxes, no further than the box is high: rows beside a box only ever take more height, so that is a limit. So a place asks about the boxes just before it, and not about all of the text before.
- **Heights** (`flow-heights.rkt`). A measured block keeps the boxes that reached it, and is joined to the next one while a box goes on into that, as a table's rows are under a merged cell. After an edit the blocks
  after it are gone through for as long as another box reaches them than did.
- **A table, a page that the person started and the end of the text come below a box**: the row before them gets the room. In a table's cell a box takes no room.
- **Drawn** under the letters or over them, and cut at the paper's edge. An element is a child of the view like one in a line, always over the text, and is not cut there. What a screen reader is told is the
  same as for a picture in a line. In headers, footers and texts at the foot pictures stand the same way; elements do not show there, as before.

Not there: rows on both sides of one box, text along a picture's outline, moving a box with the pointer, and rows that go by a box's place on the page.

### C2. Undo by source (#203)

Built: any number of undo queues over one record of changes, for any kind of data. The design, with a worked example and
the costs: <https://claude.ai/artifact/LFAMn97AMQoFRNRjSsm2ZU>.

- It is in `rally-text/` (`history.rkt`, `change.rkt`), with nothing of Rally's elements, so it works and is tested
  without a window.
- Each step carries its source, any value compared with `equal?`. A queue is a name and a test on the source, and
  holds no state: a step undone through one queue is undone in all. A history is made with the queues it keeps. A
  change none of them wants is in the background (`history-map`), in every step's value and never undone. It is held with
  its reverse, as a step is, so an undo passes it as exactly (#224). Two of like size become one where that loses nothing,
  so a few wait however many there were (#329); when 200 wait that cannot, the older half become one in any case and is
  then passed by estimate.
- Undoing the last step moves up the tree. Undoing a step with others after it is recorded as a step itself, which
  names the edits it undid; Redo undoes that. Nothing recorded is rewritten.
- **An undo is worked out as one goal**, the value without the edits that are undone, in one pass from the oldest of
  them to the present: those edits, and the undos and redos recorded since, are taken back, and every other change is
  passed (`change-rebase`). Reversing only the one step would not do: two steps that built on each other could then not
  be undone in both orders. So undoing all steps in any order gives exactly the start, and redoing them the end, text and text properties.
  A step that has nothing to do when it is its turn, since another's hides what it did, is passed over. With two queues it may have something to do again
  once the other's is undone, so "all" means until neither queue has a step left (#426).
- **Characters keep their identity in that pass.** Text that an undo puts back and a later step had taken out is the same
  text, so an edit made inside it since keeps its place (`changes-compose-undo`). It is known by name and not by what
  it says, since of two equal letters side by side the wrong one could come back (#258): the reverse of a deletion
  names the characters it puts back, and the operations carry the names along. A change set therefore also
  remembers on which side of deleted text its insertion stands.
- A new edit takes Redo away only from the queues that want it. For the others the undone steps are first put on the
  path as done and undone.
- A step that has nothing left to do is passed over, and undone with the next. Steps with one source and group are
  undone together, also with others' steps between them; typing groups within 500 ms. What a joined step sets on ranges that
  meet is one range, and a long text that it puts in is kept as a rope, as the document is, so a key costs the same however many were typed
  before it in the step (#406, #427).
- A kind of data joins with the `racket/generic` interface `gen:change`: apply (giving the reverse), rebase, compose,
  empty, and how it moves a selection. All but apply may be left out. When a kind cannot tell a step from a later one,
  Undo stops there and `history-obstacle` names the step in the way.
- An editor state records its text together with the text properties (`document-changes.rkt`), so an undone deletion
  comes back with its links. Where two sources set one property on the same text, the later setting stands until it
  is undone too.
- At most 10,000 steps are kept by default; the oldest then becomes part of the start.
- The history remembers what Undo and Redo of each queue would do, once asked, and rebases it past a step of another
  source as that is recorded (#223), so a menu bar can ask after every frame. It is a cache: histories do not differ by it.
- **Cost** (macOS, 2026-12-22, a text of a million characters): recording a typed character takes 0.03 ms, and 0.07 ms in a
  text with 1,000 links. Whether there is something to undo takes less than 0.001 ms with 10,000 later steps of others, and
  the undo itself 3 to 4 ms. After that undo the next is worked out from the start, once, in 2 ms.
  A program's change in the background takes 0.03 to 0.05 ms, also in 3,000 separate places; the undo past those takes 17 ms,
  and 48 ms with 1,000 links.
- **Any older step** can be undone (`history-undo-at`, #204). `history-undo-plan` says first what would go. What takes the
  step back is carried through the later steps, and each is asked whether it builds on that (`change-depends?`): it
  deletes or edits what the step put in, or removes the place where it took something out. One that does is taken back
  too, so one pass finds the indirect ones, and gives the change. Only what a program declares (`#:relies-on`) is
  stored. The dependents go too (`'with`, for a history list), stay (`'only`), or stop it (`'refuse`, the default, for a
  program). A text property builds on a step when it is set only on what that typed, or over the same property it set.
  The time past 10,000 later steps has not been measured (budget 16 ms).
- **Data that is no text** (`data-changes.rkt`, #205): `list-change` for lists, with a text's own arithmetic and an item for
  a character; `keyed-set` and `keyed-remove` for hashes by path, where the later of two settings stands; `value-change` for
  anything as a whole, undone in order; `parts-change` for several of these side by side, such as a table's rows and cells.
  A dock layout is a whole value, and `dock-drag` gives the edits of one drag their group.
- **A program's own value with its steps** (`rally/work`, `tree/work.rkt`, #730). `work` is one immutable value: the program's, and the
  history that led to it. A change is a function from the old value to the new, and what changed is found by comparing the two, so a program names no
  kind of change. Each step has a label, an author (`current-author`) and a time. Every step is kept and listed; `#:undo-wants` says whose Undo takes back.
  A program with a store of its own writes `work-differences` of the two values, which is the same for a change, an Undo and a Redo.
  A text field that edits a part gives its changes with a `#:group`. A formatted text keeps its own history, and Undo there is the text's.
  The steps end with the program unless it writes `work->steps-data` in its file. That is never done unasked: whoever gets the file could read what was deleted.
  The data say what each standing step changed, worked out in one pass as if what was taken back had never been, so nothing of that is in them. They are checked
  against the value when they are read. A program that saves by itself keeps earlier copies of its file (`rally/platform/earlier-copies`).
- **A whole application** (`rally/app`, `windows/app.rkt`, #734). `app` joins `work`, `document`, commands, menus and `run-application`, and an `opened` hands each back, so a program
  can do beside it whatever it could without it. No base class, no layout, no extension points: a framework that owns the program's shape was the common end of those that were given up. What a person
  does is a function (old value, things) -> new value beside a `command` (`change-command`), so it can be asked beforehand, and every way in gives one step with its author. `opened-at` finds
  the window's work from the place that a command runs at. Each window has a menu bar of its own (`open-window`'s `#:menu-bar`): with one for the application, a click in a window that was
  not in front could have reached the other's document before the bar followed.
- **What was done can be done again** (`rally/scripts`, #741; `tree/command-run.rkt`, `tree/script.rkt`, `windows/scripts.rkt`). There is no mode in which a program records. `run-command` writes down what it runs as data, a command's id and the keys
  of its things, and a step of a `work` keeps that. So a script is made afterwards, from steps that turned out right: the way of Topaz (Myers, CHI 98), whose every operation was a command object. Clicks, keys and places are never recorded, as recorders that did that broke with every change of the window.
  - What no command did is in the list and in the script, as done by hand, and such a script does not run. Leaving it out would give a script that does something else than the person saw.
  - Only the outermost command is written down. What it runs in turn it runs again.
  - A thing is one part of a script, however many steps use it, and is either as it was or asked for. What Topaz had as "the current selection" needs nothing: what is asked for becomes the needs of a command, and a command's first need is what the keyboard is on.
  - A thing that a step made is found by comparing keys with what earlier commands gave, so it is joined without being asked about.
  - An assistant's proposal is the same data. One runner does both, as one step or not at all: the work is a value, so putting the old one back is all it takes. A command that acts elsewhere can't be taken back, and the answer names it.
  - What was typed for a command is in the steps and so in a file that has them. `#:recorded? #f` leaves it out, for a password.
- **Looking back**: `change-places` of an `undo-plan-change` says where a step's text is now, so nothing is stored for it.
  `history-past` is a lazy stream of the values on the way to the current one, each worked out from the one after it.
  In `rally-kit`: `history-list` with its Undo button and `history-marks` for the text (#206), and the gallery has a
  slider back over `history-past` as an example to copy (`rally-demo/controls/history-slider.rkt`).

### C2. The dock (#124, as amended)

```racket
(dock #:layout layout-signal                ; a signal holding a dock layout value
      #:pane (λ (pane-id) (pane-view pane-id))
      #:on-edit (λ (e) (signal-update! layout-signal (λ (l) (dock-apply l e)))))
```

- A dock layout is an immutable, contracted value: splits (axis, children, sizes), tab groups (panes, selected)
  and side panels, naming panes by id.
- The dock draws the layout it is given and reports each change the person makes as a `dock-edit` struct: move
  a tab, split, resize, close, select. It never stores the layout.
- `dock-apply` is a pure function from a layout and an edit to a new layout, tested with property tests.
- Rally does not depend on the kernel's transactions. Rackmac wraps each edit in a kernel transaction, which gives
  undo, recording and saved layouts; any other application can `signal-update!` with `dock-apply`, as above.
- Done when a test changes the layout value and the tree follows, and dragging a splitter yields a new layout.

As built (`dock-layout.rkt`, `mechanisms/dock-geometry.rkt`, `elements/dock.rkt`):

- Edits name a node by its path in the layout, such as `'(center 1 0)`. `dock-apply` ignores an edit that names
  what the layout does not have, and tidies after a move, a split or a close: no empty group in a split, no split
  with one child, no split directly inside another of its axis. A move to a side the layout has not got, `'(end)`,
  makes that side with the pane (#160).
- Splits share their room by weight; side panels have a size in pixels, changed by a sixth edit, `dock-resize-side-edit`.
  `#:tab` makes a pane's tab (title, icon, closable).
- Every strip, pane and divider is the dock's own child, placed by the pure `dock-arrange`. A pane therefore keeps
  its element, with its scroll, caret and focus, wherever it moves: no move changes a parent.
- Dragging a divider reports an edit for each step, so the layout value is always what is on the screen. An
  application with undo joins the resize edits of one drag into one step (`dock-drag`).
- The focus is not part of the layout value, so it is no edit (#185): `#:on-focus-pane` gets the id of a pane the
  focus comes into, and `dock-focus-pane!` puts it in one by id.
- A strip too narrow for its tabs at their least width keeps room at its end for a button with a menu of them all (#159). The
  button is the dock's child, over the strip, so that a strip holds nothing but tabs. A strip finds out that it is crowded as it
  is laid out; laid out alone, it asks the dock for another layout in the same frame.

### C2. Delete host/gui (#77)

Done. `host/gui/` and `tests/rally-gui-host-test.rkt` are deleted, with what only they used
(`controls/simple-paint.rkt`, `canvas-gfx`). `main.rkt` no longer re-exports it, `gui-lib` left `info.rkt`, requiring
`rally` opens no display, and the layering test asserts no racket/gui for the whole repository.

### C3. Views as data (#127, #128, #129, as amended)

- Beside views as procedures, a view can be a description: a tree of immutable contracted structs that Rally
  renders and reconciles by key.
- A **closed vocabulary** only: row, column, text, button, field, list, table, form, editor, grid. Not every element type gets
  a data form.
- The data form is generated from `define-element`'s property table, so it cannot drift from the constructors.
- Actions in data are named by id; events come back as data naming the id. No closure crosses the boundary.
- Descriptions and events that cross a place boundary use prefab structs or plain data, so an extension in its
  own place can show a view (#129). Rackmac's panels service draws lists, forms and tables from these
  descriptions (#128).
- Done when a description renders the same element tree as the equivalent procedure view, checked by a test.

Built, on Rally's side; Rackmac's panels service (#128, #129) is Rackmac's to build on it:

- `describe.rkt` has a constructor for each kind: `row/data`, `column/data`, `text/data`, `button/data`,
  `field/data`, `list/data`, `table/data`, `form/data`, `editor/data`, `grid/data`; and the values they hold, `item` (a row of a list or table)
  and `action-data`. All are prefab. The constructors are written while the module compiles, from the property
  tables, so a guest place that requires it loads no element and no drawing library.
- `description/view-kinds.rkt` is the vocabulary: each kind's element type, what it adds and what it leaves out. A
  callback in the table is a symbol in a description. Which properties a description has is said beside each in the element's table (#466): `#:event` on a callback, with what the event carries, and
  `#:undescribed` on what is not data. A callback without `#:event` is in no description, so a new one is never offered before somebody said what it tells. An `#:incomparable` property is not in descriptions, and
  neither are the theme and the look properties: a description says what is shown, and `#:style-class` picks among
  the theme's looks.
- A field's `#:kind` is `'text`, `'number`, `'check` or `'choice`. A form is a grid of labels and fields. A table is
  a `list-view` with columns, not a `grid-view`: its rows are items. Cells that are edited are a grid's.
- `description/description-view.rkt` draws a description, or a signal of them, through inputs (section 6, #146), matching
  children by key and then by order. An equal description touches nothing. What happens comes back as
  `(view-event id key value)`; for a list's actions and keys the value is the selected row's key, or with
  `#:selection 'many` a list of the chosen rows' keys.
- **Sorting and choosing several rows** (#291) divide the work as `list-view` does. A press on a table's heading is an
  event whose value is `(column . direction)`, what `#:sorted` takes; the description's author sorts the items and
  describes the table again. `#:selected-keys` is a list, since a set is not plain data, and is compared as a set.
- **Drag and drop** (#249) is declared, since a drag cannot wait for an answer from another place. `#:drag` is a
  `drag-description`, `#:drop` a `drop-description`: the forms taken, the actions, and the event. A list's or table's
  rows have `#:drag-row` and `#:drop-row`; rows drag `(tag key ...)`, and `(value tag)` in what a drop takes picks out
  such lists. A drop's event has a `dropped`: form, value, action, row and place. What only the author can judge, as a
  folder dropped in itself, is an event the author ignores.
- **A malformed description changes nothing.** The whole of it is checked first; the error names where it is wrong
  and goes to the invoker, and the last good view stays.
- **A late answer does not undo typing.** What a person changes shows at once and is reported. A description that
  gives back a value already reported is an echo and is not set; any other new value is.
- `description/place-view.rkt` shows what another place puts on a place channel, and sends the events back. Neither
  side waits for the other, and of descriptions that arrive together only the last is drawn, but for what an editor or a grid
  needs of the others. A thread reads the channel and checks what comes while the view is in a root; out of one, descriptions wait on
  the channel.
- **An editor and a grid** (#407) are too large to be sent whole for each key, so their descriptions leave things out, and the view keeps them.
  - *Edits have numbers.* The person's edits in an editor go out as the replacements made, with the author's version they were made on and a number of
    their own. The author says with each text which is the last edit that it holds. That one number says exactly which edits are still to be laid
    over the text (`changes-rebase`), so an answer may be late, passed over or come out of order. To compare the texts instead would hide an
    author's mistake. `tree/text-sides.rkt` has both sides, pure; `shared-text` is the author's. What the author changes is no step of the person's undo.
    The author keeps its own changes only until the view has them, which the view says with an edit that changes nothing when it has been silent for
    100 versions, and never more than 1,000.
  - *An author that has stopped* costs no more than the text. 100 edits may be out without an answer. What is typed after that is one change
    that grows, sent as one edit when an answer comes. Edits that are out are never joined, since the author may already hold some of them.
  - *Cells come in blocks* and stay, up to 200,000; the grid asks for what is about the view and not there (`#:on-need`). A new version forgets them
    all. An edit lies over the cells until the author holds it (`description/view-grid.rkt`). Nothing in it waits for the author's word (#434). A new row is an edit of the row after the last, and shows
    until the author holds it. What only the author can judge is said beforehand or afterwards: what can be dropped is data, and columns that are dragged move when a new version says so, since showing it
    before would mean guessing what else moves with them. Copy and a drag's text take only cells that are there, never a range with holes.
  - *A text with properties* (#434) uses the same two sides: a text there is a rich text, and an edit also says the properties it sets and takes off (`rich-text-edited`). Composing and
    rebasing can leave out where a property ends among words both sides touched, so what is sent and what the view changes is compared with the text that must come out, and 400 random runs end alike on both sides.
    Of two values for the same characters the author's stands. The value of a property that a view shows is checked with the description. Any order of table breaks is a table (`rally-text/tables.rkt`).
  - *Undo left to the author* (#434) is a property of `text-view`, `#:on-undo`, since a program with one history for several views needs the same. The event comes after all edits before it, however many are out.
  - *Limits* are for a whole description (`description-limits`): 1,000,000 characters, 20,000 styled ranges and properties, 100,000 cells in 1,000 blocks, 2,000 merged ranges, 1,000
    cell styles. Typing that would make a text longer than an author could send back does nothing.
  - *A flood is bounded.* Between two frames 20 descriptions with an editor or a grid are taken, or 2,500,000 characters, ranges and cells; the rest are joined into one for
    the next frame (`description/view-queue.rkt`). Joining keeps the blocks of a grid, of two for one place the later, and drops the oldest when they
    are more than a description may hold; then the grid asks again. The channel itself has no bound.
- **Keys the program keeps** (`#:kept-keys` of both views, #407) are the container's rule and in no error or event, so an author does not learn of them.
  The root gives such a key to the container as if that had the focus (`element-keep-keys!`), so its own `#:keys`, menus and Tab work as anywhere.
- `rally-tools/skip-bench.rkt`, 10,000 rows of two texts (macOS, 2026-12-21): drawing an equal description takes about
  10 ms, and one with a single row changed 15 ms, both after the description is made.

### Live redefinition (#151 and #152, decided by Marc 2026-12-21; built)

A program that is being written takes a changed file while it runs, and shows the change at the next frame with what the
person typed, chose and scrolled kept. `racket -l- rally/live app.rkt` runs an application so and reloads it at
each save (`live.rkt`); `rally-reload!` (`reload.rkt`) is the entry point for a program that offers it itself, such as
Rackmac's "reload this extension". An application that is started as usual has none of it: dispatch, views and elements
are as sections 4 and 5 say, and `rally-tools/engine-bench.rkt` gives the same times and bytes for each element as before.

- **Modules are redefined in place** (`tree/live-loader.rkt`). The modules under the application's directory are
  compiled from source without constants, so that declaring one again gives its variables new values, which the running
  main module sees too. Racket's `dynamic-rerequire` was planned and does not serve: it loads compiled code, whose
  variables cannot be changed, and it runs the main submodule again.
- **What requires a changed module is loaded again too**, since it may hold a macro's expansion or a table made of the old
  values. So that a running program's data is still good, a module's struct types stay the same types while their name
  and number of fields do, a signal defined at a module's level keeps its value, and so does what is defined with
  `define-once`, as long as the text of the definition is the same. After a change of a struct's fields, start again.
- **Element types.** `define-element` run again links the old type to the new one, and the reload moves every element, on
  screen or not, to it: they restyle, measure and paint again.
- **Views.** `(reloadable id body ...)` is the place of what body makes. It is made again when a changed file is among
  those that the names in body lead to. What is outside it is neither laid out nor painted, unless its size changes. New elements take the state
  of the old ones: matched under matching parents, by key or as the next of their type, and then anywhere in the place,
  since a view may put a field in a new row. An element type says what else it `#:keeps`, such as a field's document and
  caret, and a control names the signals it made for a caller who gave none (`own-signal!`). `rally-tests/rally-kept-state-test.rkt`
  finds what was not said: it asks the modules for every public element and control, uses each at random, makes it again
  and compares the two. A signal defined in a view stays by itself, and `(view-state key make)` keeps anything else.
- **Views as data** need none of this: a description is rendered again and the skip check (#146) keeps what is the same.
- **Where an element was made (#152).** The loader marks each call in the application's code with its place in the file, and
  an element notes the calls going on when it is made: `element-sources`, the innermost first.
- Code that does not load, or a view that raises, goes to the invoker, and the old code or view stays until it is right.
- `rally-tests/rally-reload-test.rkt` holds each of these. The gallery shows its pages so.

### The inspector (#15, built)

`inspector.rkt` opens a second window that shows what a window of the program is made of: the tree of its elements, and for the
chosen one its properties with where each value came from, its layout, what a screen reader gets and the lines of code that
made it; and the window's latest events and frames. In a program run with `rally/live` Mod-Alt-I opens it, and any program can
call `open-inspector`.

- `runtime/inspection.rkt` says these things as data, and has no view.
- The root has a place for one **watcher** (`root-watch!`, `root.rkt`). It hears of each event with the element that took it and
  of each frame's time, layouts, painters and damage, may take the pointer first (Pick), and paints over the finished
  window. The outline is thus no element, and what is looked at stays as it is. Without a watcher each of these costs one test.
- It reads again at most ten times a second, after a frame, and holds the chosen element weakly.

### Stepping back (#643, built)

What a program did, step by step, and the way back, for the person who writes it: the inspector's pages Changes and Why. After re-frame-10x and the Redux tools, but with nothing for the program to follow, since its signals are its state already.

- **What is recorded** (`tree/changes.rkt`). A step is what one call of the program's code changed, or one transaction or change outside of any call, with all that observers changed because of it: each signal with its value
  before and after, and the elements that followed. Signals and elements say so through `tree/change-hooks.rkt`, a test of a variable where something did change; without a record that is all it costs.
- **Going back** gives the signals the values of an earlier step, in one transaction, and twice, as an observer of the program's may set one of them again. Observers run as for any change: Rally can't know which of them reach
  outside, and one left out would leave the program half way. The manual says so.
- **Nothing is lost.** Going is a step itself, and a change after it goes on from the state gone to. So the steps are a tree, as an undo's are, and every state in the record can be shown. A program whose clock ticks while its
  past is looked at would otherwise lose what came after with the next tick.
- **What can't be brought back** is marked: a value that can be changed in place is held as it is now. What an element keeps for itself is not recorded.
- **What the inspector changes in itself** is not recorded: calls for its elements are left out, and what it does while the program's events pass is in `unrecorded`.
- The record holds the signals and values of the last 200 steps, and elements weakly. `rally/live` begins it with the program.
- **A live code change is undone** by the loader (`tree/live-loader.rkt`), which keeps the source that each save replaced and loads that again as a save would. The disk is not touched. The next save brings every file to what
  the disk has, since code of two times in one program would be hard to follow.
- Not in it: replaying events, and stepping through the door, which would let another program change a program's state.

**Themes** follow a reload too: a root asks for its theme again, from the procedure it was given as its theme or from
`set-root-theme-maker!`, which a window does for `#:follow-appearance`. When the new theme is `same-theme?` as the old one
nothing is drawn. Rally's own default theme is loaded before live reload begins, so it is not reloaded.

### Layers of the new modules

They are in section 3's table.

### The first stable release (#29, decided by Marc 2026-12-22; built)

- **What is promised (#699, decided by Marc 2026-12-30).** 130 names, in the part `stable` of `rally-tools/surface.rktd`, each with the options that are promised.
  They were chosen by use: the tutorial, the gallery, the demo programs, programs written from the manual alone, and Rackmac.
  - A program that uses only these, as the manual describes them, keeps working: the name, its module, its arguments, those options, and what it does. A stable name may accept more. Not promised: how a control
    looks, the words of an error, speed, and options that are not listed. A control made of a button takes all of a button's options, and most mean nothing to it, so only the listed ones count.
  - One is taken back only on the owner's word, for that name. The old way then works for at least a year and says while compiling what to write instead. A fault in security is the one exception, and the changelog says so first.
  - One is added after a month in a release, when two programs use it.
  - `rally-tests/stable-names.rktd` records what each takes, and `rally-stable-names-test.rkt` compares. `racket rally-tools/stable.rkt record` writes it again, which is right only when a name accepts more or is new.
    `rally-tests/stable-program.rkt` is a program of stable names alone that is never changed. `rally-manual-test.rkt` holds the notes in the manual to the table.
  - Open on purpose: actions, commands and menus, until a command is declared in one way; documents, forms, records, settings, extensions and the door, until it is decided whether they become a layer of their own; grids, the text editor and new elements, which come next.
  A program requires one or more of the public modules, never a file by path: `rally` (an application), and beside it what not every one needs, `rally/grid`, `rally/dock`, `rally/documents`, `rally/print`, `rally/records` (a record declared once, which loads nothing that draws), `rally/work` (a program's data with undo), `rally/app` (a whole application joined from its parts), `rally/scripts` (what was done, made into a command that does it again), `rally/forms`, `rally/transfer`, `rally/system` and `rally/owners` (#472); `rally/dev` (live reload and the inspector, for a program that is being written: #464), `rally/live` (runs that program and shows each change as it is saved), `rally/text` (the text model for a program with no window), `rally/editor` (the text view
  and the text model, whose rope is `rope-...` there), `rally/draw` (what a canvas paints), `rally/objects` (names on the screen linked to what they stand for: #647), `rally/diagram` (things and what joins them, as a graph: #642), `rally/pictures` (pictures from strangers, decoded apart), `rally/element` (a new kind
  of element), `rally/test`, `rally/description` (an interface as data), `rally/describe` (its constructors alone, which load nothing that draws), `rally/door`, `rally/door-client` and `rally/door-mcp` (a door as a model's tools). They are written by a tool, as re-exports (but `rally/live` and `rally/door-mcp`, programs),
  from a table; Rally's own modules go on requiring each other by path.
  The table is `rally-tools/surface.rktd` (#29): every public name, under the module of Rally's own that exports it, with the public modules
  it goes to, the stable names, and the renames. What it does not list is internal, so a new name is public only when somebody
  writes it there (#460). `racket rally-tools/surface.rkt check` holds the table against what the modules export today, and
  `rally-tests/rally-surface-test.rkt` fails when a listed name is gone or a public name means two things. `list` prints the names,
  `unlisted` what is internal, `facades` writes the public modules as re-exports, and `rewrite FILE ...` puts a program's requires on
  them, also from the paths of before 0.14 (`docs/moved-modules.rktd`).
- **What a program requires.** `rally` for ordinary applications, eight modules for what not every one needs (#472), and fourteen more: pictures from strangers, names linked to what they stand for, a program being written and running it as it is saved, text editors, texts without a window, drawing, making new
  controls, testing, views as data, the two sides of the door, and a model's tools over it. Everything else is internal.
- **Names** stay short, without a prefix for each area. Where a short name meets another library's, the program renames
  one of them where it requires it.
- **The text package** is called `rally-text`.

- **What `rally` holds** (#341). What an application gives, makes or asks for. What only the author of a control reads of an
  action, a key, a transition or a drag is in `rally/element`; what only a host or a menu itself uses is internal. A contract
  is exported where an entry of the manual needs its name.
- **How names are made** (#341). A painter is `draw-<what>!`. A value for one area whose own word is general says the area:
  `dock-split-edit`, `color-over`, `gutter-mark`, `style-rule`, `blur-filter`, `history-moment`. What may get more fields one
  day (`completion`, `undo-plan`) is public without its structure's constructor (#369). A menu bar, a drawn menu, a toolbar and a submenu take the
  same entries: actions, `menu-separator` and `submenu`. The old and new names are listed on #341.

### Applications people can install (#349, built; unsigned)

`rally-bundle/` is a command beside Rally, `raco rally-bundle description.rktd`, that nothing in Rally requires. The
description is data: program, name, identifier, version, icons, file types, what a Flatpak may do, and fields for a `.deb`. On each system it makes
that system's application, as `raco exe` and `raco distribute` do, and then a file to install it from. It calls what `raco exe` calls
(`compiler/embed`), because only so can `start.rkt` start the program and tell in a box what fails before there is a window (#398).

**Its modules are files beside the executable (#652).** `raco exe` packs all modules into the executable. Racket then reads all of them at the start, also those that the program needs late or never, and keeps a wrapper around each:
a small window took about 60 MB more than from source, and opened later. So the executable holds one module, `start-files.rkt`, which says where the others are. `module-files.rkt` finds them and copies them, compiled:

- It follows what each module requires, for any phase, and asks each for what it names at run time: `define-runtime-path`, `lazy-require`, and what the macros of a module need when they run in the program.
- Modules of collections go to `collects/`, and others to a folder for each group that names its members by relative paths, so that those paths still hold. Native libraries go to `libraries/`.
- A module that names another by a complete path has that path of the computer it was made on. `start-files.rkt` turns those into the places in the application.
- Nothing of a Racket on the person's computer is read: the collections, their links and the settings are the application's.
- Packing everything into one file by `raco demod` was tried before and left: it took six minutes, and the program did not start.

What each system adds:

- **Links** (#641): `CFBundleURLTypes` on macOS, `x-scheme-handler/` in the desktop file on Linux, and the registry on Windows. Windows puts the link into a command line, where a quotation mark in it starts new arguments. So
  the command there has `--rally-link` before the link, and `start.rkt` gives the program the one argument after it and drops the rest.
- **macOS:** an `.app` with its Info.plist rewritten, and a disk image made with `hdiutil`.
- **Linux:** a folder laid out as `/usr` is, and two packages of it (Marc, 2026-12-22), each made when its tool is there. The `.deb` is for
  Debian 13, Ubuntu 24.04 and later: it uses the system's GTK 4, and has no sandbox and nothing more to download. It puts the program
  in `/opt`. The Flatpak is for the other distributions, since GNOME's runtime brings the GTK 4 that Rally needs. With both the
  desktop learns the file types and the icon by itself, which it would not from an AppImage. The executable is called by the
  application's identifier, which GTK gives as the window's application id.
- **Windows:** a folder with the `.exe`, which gets a manifest of its own in place of racket.exe's (`exe-manifest.rkt`, #103), and an installer by Inno Setup, for one person and without an administrator. Its script is left
  beside the folder, so that who signs the `.exe` makes the installer again.

Each carries a folder of licence texts (`notices.rkt`, #508): Rally's, Racket's, and for each of Rally's native libraries that it finds in the finished application those of what is
linked into it. They come from the package that brought the library, or from cargo when it was built in the source folder. `rally-tools/native-packages.rkt` fills the packages with the same code.

It signs nothing and takes no identity; the manual says how to. A program that wants to tell of a new version asks
`rally/platform/updates`, which reads a small file on the publisher's site; nothing installs a version by itself.

## 12. Open

- From #120 and #411, proposed and not decided:
  capability-checked host services (clipboard read, key observation outside a view's region, opening files with
  the system), with permission prompts drawn where confined views cannot draw. Rackmac's trust work (its Core 4)
  decides whether Rally needs them.
- gui-easy's operators in a later `rally/compat`, and contacting gui-easy's authors before Rally is announced.

Open from section 13: the shape of the picture value (13.3); whether to
ask Racket's maintainers if a callback may end its atomic mode (13.4, section 9).

## 13. Planned: the next expansion (approved 2026-12-22; not built)

Nothing in this section exists yet, except where it says so. Each design is a document of its own, with the reasons and
the alternatives; this section is what they decide.

- [Implementation plan](https://claude.ai/artifact/XW4SvifbNvXMGbEx2UsF7Q): the releases, the promises, the tracker.
- [Drawing without Cairo](https://claude.ai/artifact/RQj3gcJgpcdzmzuCgB5TGT) (#364).
- [Window handling](https://claude.ai/artifact/XGXAPMZsaZyWWJeHiL84WQ), with its recommended options (#365).
- [Batteries, candy, blur and glass](https://claude.ai/artifact/GLmQEfiCqGWDMVix3R27jt) (#262, #356 to #363).

### 13.1 The releases

Change first what is expensive to change later.

| Release | What it is | Breaks programs? |
| --- | --- | --- |
| 0.2 | The Skia trial; Rally's own drawing values, text as data and the backend interface; the window interface; host services as values; input events that can grow; themes that are checked and may draw a part; promised and provisional names; budgets for start time and memory; a watchdog | Yes, the most of any release |
| 0.3 | The Skia backend and then the default; shipped libraries and fonts; effects, motion, blur and glass; printing and searchable PDF | Pixels change; `racket/draw` leaves the public API |
| 0.4 | Batteries: formatted clipboard, documents, files, notifications, tray, numbers and dates, touch | Little |
| 0.5 | The kit: composed controls, command palette, undo beyond text, console and text view additions | Little; the command palette moves |
| 0.6 | A door for models and scripts, documentation, installers | Little |
| 0.7 | Windows and Linux brought up to the Mac: Skia drawing there, the Windows host's gaps (drag and drop, popups past the window's edge, submenus, high contrast), touch and pens, installers | Little; pixels change on Linux and Windows |
| 0.8 | Speed: frame time, memory and start time measured in a real window, the slow paths fixed, Cairo removed | `RALLY_DRAWING` and the dependency on `draw-lib` go |
| 0.9 | Every native library ships built, so an install needs no compiler; the manual is published; opened files and the disk image work on the Mac; a tag runs the tests on macOS, Linux and Windows | No |
| 0.10 | Rally better developed for someone who builds an application with it: long lists, trees and tables measured on every system, no accessibility tree on Linux and Windows until a client asks, shortcuts on every keyboard, table headings, a menu of a dock's hidden tabs, a menu bar anywhere in a window, small gaps in the public interface | Little |
| 0.11 | What an office program needs before it is usable: rich text with tables, as part of the one text and not as a second view (#363), styled and merged grid cells and rows of different heights (#105), a text editor and a grid in views described as data (#407), paragraphs aligned and spaced (#405), typing measured on Windows and Linux and held to 16 ms (#406), the text model for a program with no window (#413), a limit on the size of an opened picture (#410), selected rows, buttons and tabs that can be told for what they are (#420) | Little; selected rows, buttons and tabs look different |
| 0.12 | Dependable. Tests that can be trusted: the tests that no run starts are run (#451), dependable test rounds (#452), tests for several documents in a window, recovery and settings (#453, #408). No lost work: saving survives a power cut (#442), also for a program with no window (#415), and a value posted before the host starts is set (#473). On macOS no method can be entered while Racket is in a blocking call (#476). Fixes (#421, #423). Three small additions: word completion that no longer copies the whole text (#447), decorations and plain edits in `rally/text` (#475), a grid's cell that opens another text for editing than the one it shows (#481) | Nothing |
| 0.13 | Faster and lighter, where the measurements (#429) found the cost: a keyed list of 10,000 rows that is slow to change (#448), a faster start (#431), a description that compiles without Skia (#428), the memory of a window at rest, mostly Racket's heap (#450) | Nothing |
| 0.14 | New paths: real collections in one package, with internals under `private/` by layer (#455), and the release's own tools (#460) | Module paths, once |
| 0.15 | Code moved inside without a change of behaviour, checked by a comparison of old and new code (#454): `root.rkt` in modules (#456), layer 4 as three (#457), one headless host over the driver (#458), state structs for list and grid (#459) | Nothing |
| 0.16 | A program that takes views from code it did not write. The invoker is told the owner, the element and the kind of call (#461); a view's layout or paint can be ended when it is stuck (#412); such a view cannot reach the rest of its window (#411). Against mistakes, not attackers. Undo by two sources keeps properties (#426), and long undo steps stay quick (#427) | `invoker/c`, `current-invoker`, `element-owner`, once |
| 0.17 | An accessibility tree updated in parts (#399), one closed list of roles, states and actions (#462), the door's operations as a table (#463), developer tools in a module of their own (#464) | About 20 names of the developer tools move |
| 0.18 | Four fixes: a word of more than 32,767 letters ends the program (#504), a text view keeps the wheel when it has nowhere to scroll (#505), `raco make` leaves the Skia backend uncompiled (#506), `set-property!` takes a value that the property's contract refuses (#507) | Nothing |
| 0.19 | Code and files that a program does not trust, with a security review: hardening before it (#465), a child process in the system's sandbox (#414), a review of the foreign calls and the Rust libraries, and size limits for text and files (#440) | Little: contracts on the text model, a limit for text from other programs |
| 0.20, released in 0.21 | Text layout that remembers, structure only, and only what pages need: a persistent index of blocks and heights (#467), the text view split so that painting works on placed lines (#468) | None: no public name changed |
| 0.21 | Documents in pages: a text view shows, edits and prints its document on sheets of paper, with page breaks, headers and footers (#436). Not in it: footnotes (#520), sections and headers edited in place (#521) | Additions |
| 0.22, released in 0.25 | A prompt inside a running program for its developer, under live reload, and tools for Claude Code over the door; for packaged applications, a door that their users can open, and Claude's server connecting to it (#441); a scripting prompt for the users of packaged applications, whose scripts a small interpreter inside the application runs (#443) | Nothing; an application with a scripting prompt says so in its bundle description |
| 0.23, released in 0.25 | Smaller parts that programs now build themselves, on the structure they need (#466): a general picker, of which the command palette is one use (#416), a whole window read as one ordered text (#446), pictures from outside decoded in a process of their own, in 0.19's sandbox (#445), copying the selected rows of a list or grid (#409), what a described grid and editor leave out (#434) | Little |
| 0.24, released in 0.25 | Structure only, what pages did not need: one editing core for the field and the view (#469), one row viewport under list and grid (#470), a table index kept through changes (#439) | Nothing meant |
| 0.25 | What the layout of 0.20 allows: numbered lists and tables read from the right (#435), a paragraph's own line spacing, borders and tab stops (#477), frozen columns in a grid (#478) | Additions |
| 0.26, released in 0.28 | Known faults: the scripting prompt (#525), a canvas context menu (#486), Mac spelling (#528), `door-read-only` (#526), a scroll area smaller than its bar (#499), headless file services that raise when no stand-in is set (#487), `bytes->rope` (#538), a Windows window below the screen (#509), a packaged headless start that hangs (#539), and limits on connections to a program's door (#545) | Nothing |
| 0.27, released in 0.28 | The look and accessibility on each system: structure first, remaining theme metrics, host capabilities, one mapping policy and one composition state (#471, #44); then the Mac's focus ring and control sizes (#437), the rest of the design review (#438), and what screen readers are not told: selection (#299), sorting (#287), tables (#108), closing tabs (#158) | Some controls look different |
| 0.28 | Grid cells: text that does not wrap runs over empty neighbours (#485), and a cell's style can give it borders (#484) | Additions |
| 0.29 | Corrections to 0.28: what its known faults (#525, #526, #528, #545), its look and accessibility (#437, #438, #299, #108) and its grid cells (#484, #485, #512) left wrong; and the additions that were on `develop` by then, among them columns in a tree (#587), printed page setup (#561), fonts (#522) and an overview beside a text (#549) | Little: a grid's border without a colour |
| 0.30 | Speed and memory: late loading without compile-time data and GTK without OpenGL (#612), contracts for a program's calls and not for Rally's own (#490), a key in a text with many decorations (#530), long tables read once (#529). Reading a property (#483) was measured as 3 to 10% of a frame, and two faster ways changed no page | Nothing public |
| 0.31 | Code moved inside, with the same behaviour: `tree/element.rkt` (#599), `text-flow.rkt` (#600), `tree-rows` (#601), the GTK and Cocoa backends (#602, #609), HTML and RTF (#603, #604), described views (#605), the default theme (#606), GTK pointer events (#607), a window read as text (#608), and the foreign calls of `search.rkt` and `disk.rkt` (#543) | Nothing |
| 0.32 | Corrections and pages that Rackmac asked for. Faults: a key after a change near the top of a text on pages (#616), a caret beside a table (#619), the size of a pasted screenshot (#614), long lines that are not ASCII (#618, native set 13). Pages: a break inside a paragraph (#611), a table's own lines and margins (#532), its heading rows again on each page, headers in parts and a zoom (#521 in part), the larger of two spaces (#531), 96 pixels to the inch (#524), and long tables of which only the part in sight is drawn (#615) | Additions |
| 0.33 | Faults that lose something or show it wrong: a settings file that cannot be read (#489), a scroll bar on printed pages (#610), a replaced selection (#516), Alt with an arrow in a grid (#502), a console made smaller (#565), the size of a door's reply (#562), the name in an error (#404) | Nothing |
| 0.34 | What a program ships with: notices of the native libraries (#508), a door that the description names (#527), the rewriting tool (#501), and what the manuals and documents say wrong (#578, #579, #542) | A packaged program with a door |
| 0.35 | Text and drawing in the native library, with one new set: a clip in a turned drawing (#624), a tab at a line's start (#533), signs drawn as emoji (#534), trailing spaces (#510), one font manager (#488), notices for each system's Skia (#574) | Nothing; some signs look different |
| 0.36 | Faults of one system: file endings (#620), titles (#585), taskbar progress (#569) and printing (#559) on Windows; a second copy (#580), hidden dialogs (#560) and the keychain (#114) on macOS; the tray icon (#568) and the locale (#95) on Linux; title bars (#575) and chosen paper (#558) on all | Nothing |
| 0.37 | Smaller faults in controls: a cell editor's drag (#548), several selections told (#563), underlined letters (#555), targets for a finger (#554), a focus ring's box (#576), the line under a table (#583), state for each window (#490), tests of theme parts (#556) | Nothing |
| 0.38 | Four faults: what a worker started goes on without it on Windows (#626), a long document's pages hold the window (#630), a tall menu on Linux closes at once (#631), and fixed columns push a list's names out (#632) | Nothing; on Windows a worker's programs end with it |
| 0.39 | One fault of 0.38: on Windows a worker's exit code could be replaced with 1 (#633) | Nothing |
| 0.40 | A program decides which pastes an element takes (#634, from #503) | Addition |
| 0.41 | Pages that differ (#621, #629), richer tables (#515, #500, #623, #540, #628), and richer drawing and text (#491, #492, #519), with a native set | Additions |
| 0.42 | `rally` narrower: the grid, the dock, documents, printing, forms, the clipboard and drags, services of the system and views from other code in public modules of their own (#472). What goes: a text's overview, two groups of menu entries, eight names that show how a text is stored, four controls of the kit (#635). A time picker by locale (#636), a page break as a property (#637), the guide from `racket/gui` (#638). The owner of `inputs` (#645), saved names without an ending (#646), the sandbox's licence texts (#648). Less memory for windows in use (#651), with a native set | Yes, once: a `require` more for most programs, which a tool adds |
| 0.43 | what a window shows linked to the thing it stands for, `rally/objects` (#647), and commands declared once: in the menu, on a key, on a click and in the palette (#653), with one thing standing in for another (#654) and a line that says what a click does (#655) | Nothing |
| 0.44 | Room at the foot of a page (#520) and texts edited in its margin (#622), small gaps (#582, #588, #625, #518, #650, #581, #482, #571, #584, #566, #586, #517), and office work: real text in Windows printing (#557), promised files (#577), notifications in a Flatpak (#570), shows (#493, #494), with a native set | Additions |
| 0.47 | Three releases of the plan as one: pictures and boxes beside text (#537), a program's drawing in a grid's cell (#639), tiles (#640); a record declared once, with its forms and dialogs (#595); diagrams (#642); a value as a tree (#594), the prompt in a window (#474), errors that a person can recover from (#656), and a program's own requests at its door (#649) | Additions; `door-tools`, which is private, takes other arguments |
| 0.48 | Stepping back through what a program did, and a live code change undone (#643); a worker's memory limit without systemd (#660), PDFs written a page at a time (#661), the caret between overlapping runs (#662), tables that start before the text (#663), with a native set | Additions; an error in a page's drawing no longer comes out of `print-pages!` |
| 0.49 | Errors that say where in the program their cause is and whose code was at fault (#667) | Longer texts of errors |
| 0.50 | Extensions in programs of their own, in the system's sandbox (#503), also from a packaged application (#668) | Additions |
| 0.51 | Learned from the manual alone: `raco rally-new`, a corrected manual and clearer errors (#674) | Additions |
| 0.52 | Heard with real screen readers (#13), tables and text to LibreOffice and back (#433); links that open a packaged program (#641) and signing in through the browser (#672), with a native set | Additions |
| 0.53 | A language for windows, `#lang rally`, also in Rhombus's notation; a field's problem and leaving it (#597) | A string that Rally gives is immutable; `focus!` on a container goes to its first control |
| 0.54 | Large data stays smooth: typing on Linux (#677), grids (#644), diagrams (#665), trees (#449), pictures (#675) and memory (#676); no treelist of Racket's (#680); a faster start, `rally/startup` (#681); six icons | `diagram-part-rect` is `#f` until a part has its place |
| 0.55 | A default look of Rally's own, six more themes and `theme-family` (#684); what screen readers still missed (#679), and typed text that stays through a reload (#659) | Every program looks different; the person's accent only when a program asks for it |
| 0.56 | A web page in a window of its own, `rally/web-page` (#673); the evenodd rule, freer gradients and masks (#658); pages side by side (#521); native set 20 | A web page on Linux needs WebKitGTK |
| 0.57 | An application's modules are files beside it (#652); an unseen window on macOS keeps one copy of its pixels (#430); `record-table`, with sorting, checks and choices in `grid-view` (#678) | A module whose name is computed as the program runs is not in the application |
| 0.58 | One change in a scrolled list lays out and paints the row that changed: `size-under` (#686); a half pixel is rounded down (#688) | A slider can stand one pixel higher |
| 0.59 | Key profiles, with Emacs built in, and keys in sequence (#691); a frame on macOS does not wait for the graphics card (#432) | `text-view-state` has a further field, `doing`; `default-text-keymap` is that of the profile in use |
| 0.60 | Corrections: a caret's table is taken from the layout (#694), the joining of many damaged rectangles (#704), a frame on Linux is copied without keeping its address (#696), Racket's module for Objective-C is loaded from the root folder | None |
| 0.62 | 130 stable names (#699); a command that is off says why, and offers the step that would allow it (#697) | `choice`, `radio-group` and `segmented` take values; `rally-theme` and `window-picture` are new names; `text-view-refusal` answers an `off-because` |
| 0.63 | Names in a text become the things they stand for: `#:recognizers` and `recognizer` (#698) | Nothing |
| 0.64 | A command is declared once for menus, things, scripts and the door, and kinds of things (#706); who asked for a change is known (#700) | `command-run-on` answers an `off-because` where a command is off |
| 0.65 | No full collection of memory while somebody types (#712); GTK draws again only the strips of a window that changed (#709) | Nothing |
| 0.66 | Corrections: what a screen reader hears of a text's lines, of a changed name and of an empty list (#716, #717, #718); who gets the keyboard on macOS when a window closes (#723); larger text (#719); #715, #720, #722 | `image` and `icon` also take `#:size #f`; the theme's metric `'icon-size` |
| 0.67 | Correction: of an item a screen reader hears the prefix that is shown (#727) | A program that announces the numbers of its items itself stops |
| 0.68 | A letter leaves the items of a text's lists as they are (#710); the places of an edited line's characters are found together for assistive technology (#725); what a start leaves is collected in two pauses (#702) | Nothing |
| 0.69 | A program's own data with undo and who did what: `rally/work`; `document-save-copy!`; `rally/platform/earlier-copies` (#730) | Nothing |
| 0.70 | A full collection of memory is put off from the first input on, and waits for a longer pause the longer it takes (#733) | Nothing |
| 0.71 | A whole application joined from its parts: `rally/app`; `open-window`'s `#:menu-bar`; `document`'s `#:recent?` (#734) | Nothing |
| 0.72 | Typing soon after something large was opened doesn't wait for a collection, and what the opening left goes a second after the program rests (#745) | Nothing |
| 0.73 | A new bitmap is blanked by Skia, and the window's ground is laid only where it can be seen; less work for each cell of a table and each color (#746, #747) | Nothing |
| 0.74 | A door gives the program's own requests, and its windows only where the program says so (#736); the web page window and the search bring their libraries as packages of their own (#737); an edit lays out only the lines that changed (#735) | Yes: a program that opens a door, shows a web page or searches changes a line |
| 0.75 | A line of plain ASCII in one font is shaped without Skia's paragraph (#748, native set 21); a window draws first and tells assistive technology in the next turn (#735, #729); a change made later reaches every observer and is the person's (#750, #751) | Only for a program that asks for `(current-place)` or `(current-author)` in what runs later |
| 0.76 | A program of the language has undo, files and commands over `rally/app` and `rally/work` (#683); a new element asks no ancestor where it shows, and what a person did is matched in one pass (#683); a recognizer takes a kind (#714); list items are counted from an edit only (#728); the clean-ups after a start leave what is in use in place (#753) | Nothing |
| 0.77 | Which commands ran, and on what, is kept with the steps of a work; scripts of them, made afterwards or proposed by an assistant: `rally/scripts`, `rally-kit/script-maker` (#741); a `keyed-view` made in a `computed` signal follows its list by itself | Only for a `change-command` with `#:gives` |
| 0.78 | Pictures shown small are drawn from smaller copies, and a repaint of 4 million pixels or more in bands on several cores (#759, native set 22); the language says where a mistake is, and refuses `define-values` and `match-define` that read state once (#756) | Only for a program of the language with such definitions |
| 0.79 | Skia keeps 32 MB of drawn letters (#760), a picture file is read into sRGB by its profile (#761), and a line that ends at a soft hyphen shows one (#762); native set 23 | Nothing |
| 0.80 | A frame is drawn into the memory that the window is shown from, on Linux and Windows (#765) | `popup-surfaces` has a field more, for a window backend of a program's own |
| 0.81 | PDFs that say what is on their pages (#766), photographs in them as their files (#763), `#:on-problem` where pages are made in turns (#769); native set 24 | The drawing library's interface is 8 |

0.2 to 0.6 are released as 0.6. 0.7 to 0.9 were decided by Marc on 2026-12-22, and 0.10 and 0.11 were added on 2026-12-23, 0.11 from what
Rackmac asked for. On 2026-12-24, after a review of 0.11's architecture and its tests, Marc chose the order of 0.12 to 0.24: each release holds one kind of
change and is small, tests come before moves of code, and moves before the features that need them. On 2026-12-25 he put four
fixes, the sandbox and pages ahead of the prompt and Claude's tools, which gives 0.18 to 0.25. On 2026-12-25 he chose the order after 0.25: known faults, then the look and accessibility, grid cells, and speed and memory, which gives 0.26 to 0.29. On 2026-12-26 a review of modules and functions that had grown large put a release of moved code after speed and memory. On 2026-12-28 Marc put the corrections to 0.28 before both, which gives 0.29 for them, 0.30 for speed and memory and 0.31 for moved code. The same day he put Rackmac's faults and its requests for pages in one release, 0.32. He then asked for the open faults to be scheduled, which gives 0.33 to 0.37, with features after them as proposals. On 2026-12-29 he chose 0.41, and then the order after it, from a review of what belongs in a toolkit: Rally owns layout, drawing, controls and the services of the system, and what a document means is the program's. 0.42 makes `rally` narrower first, so that new names go into modules of their own. After it two lines of work take turns, and get their numbers one at a time: what is shown linked to the object behind it, and what programs with documents need. Their numbers only go on with the count. The
[roadmap](../ROADMAP.md) has the order of work. Each is a milestone of that name.
Rally is a beta in active development, and breaking changes are allowed. No 1.0 is planned: Marc says when. What is in no
release is in the milestone "Rally: later" or in none, without an order: the rest of accessibility, the package
catalog, signing, and what needs a real machine or a device. No release waits for another project.

A public name that is not stable changes only to fix a real problem, and each change gets a line in `docs/MIGRATION.md`. That is a habit and no promise, so that programs
can follow. The stable names keep section 13.2's promise (#699). Before 0.62 names were called `settled` instead, more than half of them, and 0.42 moved some of those to other modules.

macOS, Linux and Windows are built and checked on GitHub's build service, started from a tag (#371; section 10). Nothing
runs on a push. What a build service cannot show (a real mouse, touch, a screen reader read aloud,
an input method used by a person) stays not verified.

**The published manual** (#387). `rally-tools/manual-site.rkt` makes everything that is published as one folder: the HTML manuals of
Rally, rally-text, rally-kit, rally-racket-draw and rally/platform, linked to each other and to docs.racket-lang.org, and the
same as Markdown with `llms.txt`. The folder is to be replaced as a whole on GitHub Pages by a release tag (`v*`) and by nothing
else, so the address shows the last release and never `develop`. A tag `try-manual-N` builds it and publishes nothing, for before a
release's tag, and a test finds two pages with one name (#460). It runs the manuals' examples; one that raises stops the
release's step.

There is no phone work; input events, frames and host services are shaped so that it stays possible.

### 13.2 When each part of the API becomes a promise

A promised name, its arguments and its behaviour do not change without a deprecation that lasts one release. A promise
is made at the end of the release named, by making the part `settled` in `rally-tools/surface.rktd`; until then it is `may-change`,
and the manual says so (#369). A settled name that goes is listed there under `gone`, so a program that uses it is told what to write. The host backend's internals and anything
under `private/` are never promised.

| Part | Promised at the end of |
| --- | --- |
| Windows, the loop, threads and custodians | 0.2 |
| Input event shapes | 0.2 |
| Drawing values: colour, font, path, picture, paragraph | 0.2 |
| Elements, properties, signals, layout, the existing controls | 0.2 |
| Themes and what a type declares as styleable; drawers | 0.2 |
| The backend interface, for a backend written outside Rally | 0.3 |
| Effects, materials, motion | 0.3 |
| Printing and PDF | 0.3 |
| Host services and `rally/platform` | 0.4 |
| Touch, pen and gestures | 0.4 |
| Undo by author | 0.5 |
| The kit package | Its own version; not before the candidate |
| Views as data, the door for models and scripts | 0.6 |

### 13.3 Drawing: a replaceable backend

A backend is one immutable struct of functions, chosen once before the first window (`current-drawing-backend`; built, see
section 6 "Drawing").

- Text is data like everything else. Shaped text holds measurements any code may read and a private handle only its
  backend draws.
- A frame is pixels: a pointer, width, height, row length and scale, in premultiplied BGRA. It may have transparent
  areas. It can be a GPU texture instead, which Skia makes on macOS.
- No drawing call takes or returns another library's object. `racket/draw` is
  not loaded, which `rally-tests/rally-without-racket-draw-test.rkt` holds. That stands in for a third backend in plain Racket, once planned.
- One test suite judges every backend: measured sizes, caret positions, right-to-left order, clipping and sampled
  pixels. No screenshots are compared.

Rally's own values replace `racket/draw`'s in every public name. All are immutable, compare with `equal?` and print
readably: `rgba` (colour strings are still accepted), `font` (families in order of preference, size in logical pixels,
weight, slant, features), `path` (`drawing-path?`, because `path?` is about files) and `picture` (opaque pixels with a size).
A name that went gives an error that says what to write instead (the `gone` part of `rally-tools/surface.rktd`). The paragraph is `lay-out-text`'s `text-layout`: styled
runs, direction, an indent and inline boxes. A control shows one with `text` (#345). Pictures from `pict` and `plot` come in through a separate
package, `rally-racket-draw` (#353, built; section 3). Icons stay names that Rally draws as outlines.

| Step | What changes | Release |
| --- | --- | --- |
| 1 | Skia trial: size, speed at 4K, a Windows build. It ends with go or stop | 0.2 |
| 2 | Rally's own values replace `racket/draw` objects (done) | 0.2 |
| 3 | Text as data (done) | 0.2 |
| 4 | The backend interface; Cairo moves behind it (done) | 0.2 |
| 5 | The Skia backend, through `rally-skia`, a small Rust library with a C interface Rally defines, built for each system so users build nothing (the backend is done; the libraries for all three systems are published with a release, and `info.rkt` depends on `rally-native-0.19`) | 0.3 |
| 6 | Skia becomes the default (done); Cairo stays selectable for one release (done), and is removed (done, #386) | 0.3 to 0.8 |
| 7 | Glass, then the GPU only where a measurement shows a need | 0.3 |

On Linux, GTK still loads Cairo and Pango for itself, and draws the strips of a finished frame with Cairo (`host/gtk/strips.rkt`).

Four font families are always installed: Inter, Source Serif 4, JetBrains Mono and Noto Sans Symbols. They ship
unmodified, with their licences. Larger collections (office-compatible widths, world scripts, CJK, emoji) are optional
packages. A program can register another file with `register-font-file!` and list the families with `font-names` (#522).

Code from the earlier Skia and mobile repositories may be reused once each carries its Apache-2.0 or MIT licence files.
Rally takes the knowledge and not the dependency: its backend does not go through a patched `racket/draw` or
`racket/gui`.

### 13.4 Windows: a value, and Rally's own loop

`host/native/turns.rkt` stays. The window as a value, Rally's own loop, the thread check, custodians and parameters are built
and described in section 9. What is left:

- A window's menu bar is its own option, with the application's as the default, and a dialog given no window stands
  alone.

The Win32 host exists (`host/win32/`), and 0.25 ran on Windows. What remains of Windows is in other issues, such as a new window that can reach below the screen (#509).

### 13.5 Four extension points, and what they need

A theme may then hold functions, so it is no longer only data.

1. **A drawer for a part** (#356): built, see section 6. Control templates stay out (#264).
2. **A type declares what a theme may style** (#357): built, see section 6.
3. **Effects as values** (#358). An effect is a list of immutable filters from a closed set (blur, saturate, tint,
   fade, shift, scale), each saying how far it reaches. `shadow`, `shadow-radius` and `opacity` become shorthand. The
   display list gains two operations: a kept layer, and a filter of what is behind.
4. **Easing and mixing that can be extended** (#359). An easing may be any function from a fraction to a number, and a
   value may say how it mixes with another.

Beside them: a frame may become a few kept layers; each optional host service is a value with a headless stand-in
(#38); input events have room for device and phase, which is built (section 6), and hosts
that say them (#360). Composed controls and the command palette go to the kit (#362; begun, in `rally-kit/`), which
uses only promised names; services with no window go to `rally/platform`; rich text with tables is designed in #363.

**Glass** (#262) is a material: a paint of filters, which always carries a plain fallback paint. The system draws the
glass behind a window (macOS, Windows 11, some Wayland compositors), where Rally leaves pixels transparent and tells
the host the regions. Rally draws the glass over its own content; only a backend that can blur does, and another paints a
more opaque tint. High contrast, reduced transparency, a host or backend without the effect, or frames repeatedly over
budget select the fallback, by one pure function. A tint keeps a text contrast of 4.5:1 over black and over white. Until
a measurement at 4K holds the typing budget, the default theme uses Rally's glass only over still content.

### 13.6 The door for scripts and models (#366; built)

`windows/door.rkt` (public as `rally/door`) lets a program open a door: a script or a model in another process sends the requests that the program declares and, where the program
allows it, reads the windows' semantic trees and runs their actions. `door-link.rkt` (public as `rally/door-client`) is a client that loads
nothing else of Rally. The manual's chapter (`rally/scribblings/door.scrbl`) has the format and says what a client can do.

- **A table of operations** (#463). `windows/door-operations.rkt` has each request's name, whether it reads or acts, the thread it runs on and what it does, and
  knows no connection. `windows/door.rkt` has the connections: one thread reads a request and waits until its reply is out, another alone writes. The interface thread
  writes nothing and waits for no client.
- **One source.** A door serves the kept tree (section 7), which the accessibility bridge sends, and runs that tree's actions.
  A client can see and do what a person with a screen reader can. There is no second description of a control.
- **Off unless opened.** Nothing listens until the program calls `open-door`. No environment variable or setting opens one.
- **Its windows are off unless given** (#736, Marc 2026-12-30). A door has the program's declared requests and no others. Rally's own requests, which read whole windows and run what is in them, are there only when the program says
  `#:window-access 'read` or `'act`; until 0.74 every door had them. The programs that had a door for an assistant had each switched them off, and a request says what it gives where a window gives all it shows. A door with neither
  is an error at `open-door`, so that a program written for the old rule is told, not silently emptied. `serve-door` and `rally-kit/door-control` follow the same setting, and the kit's questions say what a client would get.
  `rally/live`'s door, for a program being written, has all: who writes a program looks at its windows.
- **The same person, the same machine.** The door listens on `127.0.0.1` only, and the first line must carry a token of
  256 random bits, kept in a file that is its owner's alone from the moment it exists. This is one way for macOS,
  Linux and Windows; a Unix socket would not exist on Windows and is not in Racket's base. The format is lines of JSON
  and not HTTP, so a page in a browser cannot speak it. At most 16 clients are in at once; a further one is told
  `refused` and runs no action. A connection has a client's place once it has shown the token; one that has not is limited apart, in
  number, time and the length of its line (#545).
- **Passwords.** For a node with the state `protected` the door sends no value, text, selection or length, and leaves
  it out of the text of what is above it. The door enforces this itself and does not rely on the field's dots, which
  say how many characters there are. Such a field can be set. What a node presents is never sent.
- **Versioned.** `door-version` is in the door's file, the hello and every tree. A door refuses a version it does not
  speak and says which it does.
- **On the interface thread.** Each request runs in `call-now`, so it reads a whole tree. A tree is made into JSON on the client's thread.
- **Events** (#463). A client that asked (`watch`) is told that a window changed or closed, and reads the tree again. One of a kind waits for each window at most. A change of a protected node that the
  door would not show is not told, or a client could count the keys.

- **The person is asked** (#441). With `#:ask` the program asks about each client, by the name that it gives. The name proves nothing, since any program of the
  person's can read the token and say any name; the question is there so that nothing comes in unnoticed. So the answer is never kept by the name: a client that was let in gets
  a pass in the reply to its hello, 256 random bits, and comes in again with it as what it was, until the door closes. `door-connect` keeps it in the process, for that door's token and that name, so all connections of one process are one client. The door asks no more after three refusals, or after ten clients in a row that went before the answer, and pauses half a second between two questions. Only a refusal is kept by the name, which spares the person a question. What a client may do is the visitor's, so one reads while another acts. After three refusals nobody
  is asked again. `door-read-only` marks what a client may read and not use, in the element's semantics, so the tree offers no action there; an action looks at the elements themselves. An overlay counts as in the element it was opened for, and an editing command that a client runs, from whatever menu or button, is held back at `root-perform!` when it would act on a marked part (#526).
- **Tools for a model** (#441). `rally/door-mcp` is a server of the Model Context Protocol over standard input and output (`base/mcp.rkt`, written here since Racket has none, in both ways of beginning that
  hosts use; `base/door-tools.rkt` has the tools). It is a client like any other and loads nothing that draws. For a program that is being written it starts `rally/live` with a door in a
  folder of its own, off the screen unless the person wants to see it (Marc, 2026-12-25), and the door has two operations more, `inspect` and `picture` (`windows/door-development.rkt`), which `raco rally-bundle` never packs.
  Whether a model may evaluate code in the running program is not decided, so there is no tool for it. Every result says that what a window shows is data.
  `rally-tools/door-mcp-program.rkt` makes a program of it for people without Racket, and `rally-tools/claude-plugin/` is a plugin for Claude Code.
- **A program's own requests** (#649). `base/door-own.rkt` (public as `rally/door-tools`) says what a request is, as data: a name, a kind, a description, and inputs as a record's declaration (`rally/records`) or a
  JSON schema. It loads no window, so the program and the server that a model's host starts read the same module. `door-operation` (`rally/door`) adds the procedure, or a command (#706), of which the tool is checked to ask for what the command takes. The tool stays data of its own: a model's host must not learn from a running program what it can do. The rules it keeps:
  - *The door refuses, not the list of tools.* What the program doesn't give is not in the door's table, for any client. Without `act` a tree names no actions.
  - *Three levels:* read, ask, act, each with those before it. A request that asks is put to the person and waits. A client has one question open at a time, by the semaphore of its admission, which its connections share; a door
    that asks nobody who comes in has one for all. Such a request, and each that runs on a thread of its own, runs under the custodian that opened the door, so that it outlives the door by the moment that
    it needs to take its question away or to come to an end.
  - *The input is checked at the door* against the declaration, which takes only the words that the door checks. For a record it takes what a person could type in the form.
  - *Tools are what is installed.* `serve-door` gets them from its caller, and never from a running program. What they give is marked as data.
  - A program's own requests go round what Rally keeps from a client (passwords, `door-read-only`). The manual says so, since Rally cannot know what they give.
- **A Flatpak's door** cannot be reached from outside: its files and its network are its own. Left out, and the manual says so.

Not built: saying in an event what changed, and keys and the pointer (only actions).

### 13.7 Prompts (#441, #443; built)

Two prompts, for two people, which share nothing but the console's look.

**The developer's** (`entry/prompt.rkt`, `rally/live --prompt`) is Racket: expressions are evaluated in the program's own module, on the interface thread, at one of its turns. It is in the terminal, or in a window beside the program's (`rally-kit/prompt-window`, #474), which has the same engine through `rally/prompt`.

- The program runs on a thread of its own and the main thread hears Control-C, which ends the evaluation (the invoker's `end-call!`) and never the program.
- The namespace is asked for at each expression, so a reload is seen. Elements that are shown get numbers, held for the last 200.
- `raco rally-bundle` refuses a program that would carry it.
- The program's structs are made under an inspector of their own (`run-live`), so a tool that was loaded before it shows what opaque ones hold: `,value`, and `rally-kit/value-view` (#594), which reads only what is open.
- In a window, an evaluation that takes longer than ten seconds is ended, since nobody can press a button in a window that stands still.

**What failed** (#656) is kept by an invoker of its own (`tree/failures.rkt`): the windows go on with the default at once, as ever, and `rally-kit/failure-bar` lets the person try again, skip, or look inside. Only what its author wrapped
in `call-retryable` runs again, since what it did before it failed was done; an element's layout and drawing always can.

**The user's** (`rally-kit/scripting.rkt`) is not Racket. `rally-kit/private/script.rkt` reads and interprets a small language that looks like it.

- **Why its own language.** Racket's `eval` in a packaged application needs the expander, the compiler and the modules' declarations, and a namespace is no wall: whatever is reachable from a value or a macro is reachable. Racket's sandbox
  holds an evaluator back by a security guard, and the application's windows run in the same process outside of it. An interpreter has what its table has. It adds 0.6 MB to an application, and no compiler.
- **The commands are the security of it.** A script reaches the application by the listed commands alone, which run on the interface thread. What a command gives that is no plain data is opaque.
- A `command` of the application is one too (#706), called with keys and values, and an action is, without any. One that is off ends the script with its reason (#697), and names the step that would allow it only when that is a command of the script's too.
- **What a script may cost.** It runs on a thread under a custodian with a limit for memory, and what one step makes is bounded, so that it can be stopped between steps. While it runs, its thread alone holds the names that scripts have defined:
  Racket counts memory for the custodian that alone reaches it, and does not count for a thread what a parameter holds.
- **The person turns it on**, by an alert that says what it means, since "paste this here" is a known way to misuse people. A paste of several lines is asked about. A door's client can type nothing there.
- `raco rally-bundle` packs it only when the description says `(scripting #t)`, so that it is never there unnoticed. A door has the same rule, `(door #t)` (#527), and `door-read-only` is a name of `rally/element` too, so that
  a part that marks itself with it brings no door.

## 14. The redesign after 0.82 (Marc, 2026-12-31; not built)

A review of 0.81 against the leading toolkits found the engine's design sound, one idea written several times above it, inner loops
slower than the design needs, and platform work that stops half way. Marc asked on 2026-12-31 for all of its changes, the deep
decisions included, with no regard to programs written for earlier releases. This section is the final form that the releases of
[ROADMAP.md](../ROADMAP.md), "The redesign", build towards. Where an earlier section says otherwise, this one governs once its
release is out, and that release rewrites the earlier section.

Decisions of earlier sections that this section ends: the promise of stable names (section 11, "The first stable release", and
2026-12-30) is suspended until the new names stand; "nothing is added" to small controls and diagrams (section 1) no longer holds,
by Marc's rule of 2026-12-31 that a toolkit does not leave a capability out because few would use it; a call from other code is no
longer ended by a break (section 5); a partial repaint no longer equals a whole one to the pixel (section 6); web content may sit in a
window through a system view (section 1 ruled it out).

What stays as it is: the signal graph, `define-element` and the property table as data, display lists kept per element and sent
once a frame, the replay check, the text model of `rally-text`, the items protocol with keys and exact scrolling, the host
contract and its test, themes as one immutable value, contracts on a program's calls only, and the layers.

Each later release builds on these final forms. Marc settled the three designs that had two good forms (D3, D13, D17) on 2026-12-31.

**D1. Properties are slots.** `define-element` gives each property an index at expansion time. An element holds one vector of
slots; a slot is a value, a signal, or unset. The style resolves into a parallel vector shared by all elements of one (type,
states, classes). `(property el 'name)` with a literal name expands to vector reads: own, style, default. A property every element has sits at the same index in every type; any other literal name is resolved once at its place of use to a number, and each type maps that number to its index. A signal in a slot is
read when the property is read (`signal-peek`), so an element outside a root is never stale; being attached only connects the
edge that invalidates. A type's pointer is swapped once at reload, so `latest` leaves the read path. `locals`, `style-map`,
the catch-up on join and the `data*` bag go; a type declares `#:state (field default) ...` and gets a struct; engine extras are
one typed struct made on demand; flags and states are fixnum masks; children are a growable vector; the context is pushed down
the subtree (no process-wide epoch); an element holds its root, so "attached?" is constant time.

**D2. One scheduling rule for signals.** Every call through the invoker and every host turn is a transaction: observers hear
once, after it. A loop that turns inside a waiting call (a dialog's answer) tells what is pending before its first turn, and each of its turns is a transaction of its own. The graph's dynamic state (`reading`, `pending`) is module state under `dynamic-wind`, not parameters. Observers
are kept in the order they were added. A bound property is a direct edge from signal to (element, slot), not an observer.
`signal-ref`, `signal-peek` and `signal-observe!` raise off the interface thread; ids come from an atomic counter. Layer 1 owns
a thread-safe queue `(call-soon thunk)`; `signal-post!` and a new `signal-post-update!` are built on it.

**D3. Views: signals and two structural forms** (Marc, 2026-12-31; the other form was a reconciled description tree). Authors build with constructors given signals, plus `(show signal make)` for one of several
children and `(each items #:key k make)` for a list, where `make` receives a signal of its item, so a changed item under the same
key can never show old data. `signal-view`, `keyed-view`, `choose-child` and `each-child` become these two. Comparing `inputs`
is internal to descriptions and reload. One `match-children` (key, then type and order) serves all callers. Structure changes run
in a phase of their own at the start of a frame, through the invoker; `#:intrinsic` and `#:layout` are pure and call no
program code. A control's value may be `(bind s)`: the value and the write-back as one argument, so rule 4 (an element writes
only what it was handed for writing) holds and the hand-written write-back goes. `#lang rally` becomes a thin notation over the
library with the same names.

**D4. One command.** `command` has typed parameters, an effect (`read`, `ask`, `change`), and a reason when it is off. An action
is a command with no parameters as a menu or a button shows it. `change-command`, `door-tool` with `door-operation`,
`extension-command`, `document-action`, `work-undo-action` and `script` steps are entries of one command table; menus, key
profiles, the palette, scripts, the recorder, tests and a model's tools read it.

**D5. One history.** `work` is already built on the text's history; what is double is the public surface. `work` holds steps of any kind of change behind one small interface (apply, invert, map through, describe);
a text's change set is one kind, with undo by source and author as rally-text has it. One Undo action, one list of steps, one
format for saved steps. `work-undo` gives the same work when there is nothing to undo; the reason is on the action.

**D6. One vocabulary.** `#:value` with `#:on-change` for every control with one value; `#:selection` with `#:on-select` for
views with a selection, and the callback gets what the property takes (keys); a list's present `#:selection 'one | 'many` becomes `#:multiple?`; `#:key` is identity everywhere and an element's own
is `#:id`; `#:shortcuts` on commands, `#:keys` only on elements; `#:label` is a string or content and the per-item function is
`#:item-label`; every list of choices may be a signal; `tabs` takes ids, not an index.

**D7. One collection, two tables.** Any view of rows takes a list, a vector, a `gen:items` value or a signal of one; paging is the
one advanced source. `table-view` replaces list columns, tree columns and `record-table`: columns are `table-column` values
(`#:id #:title #:width #:min-width #:resizable? #:sort-key #:align #:cell #:editor`), a cell is a string (painted, the fast
path) or an element from a pool per column, and widths, order, hidden columns and sort are one `table-state` value reported by
one `#:on-state`. `grid-view` stays the spreadsheet and gains optional row keys so a selection follows its data.

**D8. Eleven modules, and packages.** `rally`, `rally/data`, `rally/commands`, `rally/documents`, `rally/text`, `rally/grid`,
`rally/draw`, `rally/system`, `rally/element`, `rally/test`, `rally/dev`; `rally/language` stays for `#lang rally` and no program requires it. Packages: `rally-kit`, `rally-automation` (the door,
its client, MCP for a shipped program), `rally-extensions` (owners' limits, sandboxed extensions, the picture worker),
`rally-web-page`, `rally-search`, `rally-bundle`, `rally-rhombus`. The promise of stable names (2026-12-30) is suspended until
the subtraction is done, then made again over the new names.

**D9. Owners without breaks.** An owner is a label and a custodian. The invoker catches and reports; the watchdog reports a
stall. `end-call!`, `unbroken`, `interruptible`, `hearing-breaks` and the limit for one call go. Code that must be held runs in a
process (`rally-extensions`).

**D10. Painting.** The display list per element stays the contract. A partial repaint uses the canvas's own clip and may differ
from a whole one by one level at antialiased edges; the pin pixels, the shader round solid colours and the aliased bands go. The
wire format is bytes with an opcode and a length for each operation, and one version number. A layer tree: scroll content,
overlays and any element with `#:layer? #t` or a moving transform keep an image in the library (tiles for tall content); a frame
composes layers with a transform, a clip and an opacity; the library animates a layer's transform and opacity between Racket's
frames on its own thread. Paths and paints are interned by id.

**D11. Text view.** One persistent balanced tree of paragraphs beside the rope; a node caches characters, lines, rows, height and
its shaped pieces, and an edit rebuilds one path. Caret, hit and range rectangles are answered by the Skia library
(`rs-caret`, `rs-hit`, `rs-range-rects`); caret and selection are painted in a layer of their own. The editor state is per view
and holds the one selection. Every host binds one document-backed input protocol (text in a range, selection, marked range,
replace a range, rectangle of a range, position at a point), with TSF on Windows. Words, sentences and line breaks come from ICU
(UAX 29). The text view splits into an editor core, a fragmenter that fills regions (pages, columns, linked boxes), and a
document view; `paginate` uses the same fragmenter.

**D12. Layout.** The protocol stays (constraints down, sizes up). A child keeps a small cache of constraints to size, used in
every mode, and a panel lays a child out once; a grid sizes rows by a dry query. An element keeps its resolved layout inputs in a
struct rebuilt only when a `measure` property changes. A dirty element is laid out again under its last constraints and the climb
stops when its size, natural size and minimum are unchanged. New words: a baseline as a third result of layout,
`#:align 'baseline`, padding of one, two or four values with start and end, `margin`, `#:justify`, an `overlay` panel, grid
tracks that know spans, `minmax` and auto-placement.

**D13. Hosts.** The hosts stay in Racket (Marc, 2026-12-31). Their foreign bindings are written by a generator from one table, from the
systems' own descriptions (GObject introspection for GTK, the Win32 metadata with COM tables, the Objective-C runtime's types), and checked
against the systems' headers in the build and on GitHub's machines. There is no native host library for the desktop systems. No wait
polls: nested waits and alerts are woken by events. Work in atomic mode has a time budget, calls that wait are marked and made as
blocking calls, and a frame's garbage is measured and kept low; collecting in idle time and leaving atomic mode inside a callback
wait for Racket. Linux stays on GTK 4: a texture is handed to GTK inside its frame clock, popups are placed by GDK's positioner, Rally
draws the title bar where the compositor draws none, and the patched class table goes; there is no direct Wayland or X11 backend. On
Windows frames go through a swap chain made in the Rust drawing library, and TSF is bound through COM from Racket. On macOS the whole
`NSTextInputClient` is bound in Racket, and Racket pulls AppKit's events on the main thread. The experimental hosts for phones have a
small C interface of their own, with their backend in Racket (`host/phone/`).

**D14. Accessibility.** The vocabulary grows: heading (with level), paragraph, document, landmarks, alert, status, figure, meter,
scroll bar and the rest; states mixed, required, visited, modal, current; actions scroll into view, scroll by page, set scroll
offset, realise a row; text runs carry attributes; a program's commands reach assistive technology as named actions. One bridge:
compact node records over a C interface that the Rust side turns into AccessKit's types. The macOS pull bridge stays only if it
wins a measurement on long texts.

**D15. Input.** Routing walks down first (`#:on-preview`), then up. `capture-pointer!` and `release-pointer!`. Access keys from
"&" in a button's or a label's text; `#:default?` and `#:cancel?` on a button, resolved by the nearest focus scope;
`#:tab-index` or a `focus-group`. Every input event has an OS timestamp; a key event has a physical code, a repeat flag and a
location; pens report tilt, twist and tool. Gestures are `gesture-recognizer` values that compete in an arena. A pointer-cancel event is a type of its own.

**D16. Records.** `define-record ... #:key #:label` gives the kind. Value kinds for date, time, money, reference and list-of. A
`(selection collection)` with `current`, `select!` and `change!` that a form and a table share.

**D17. One kernel.** Rackmac adopts Rally's commands, work and kinds (Marc, 2026-12-31). Rally's are finished first (D4, D5, D16), and what
Rackmac needs that they lack is filed as Rally's requirements.

**D18. Tokens and variants.** Typed references (`(role 'accent)`, `(metric 'radius-md)`, `(effect 'menu-shadow)`), a component
tier (`button.radius`) that a subtree can override, style classes as a set or typed variants, styles keyed by the type value,
spacing tokens, a schema for axes.

**D19. Motion.** Transitions keep value and velocity; springs are physical and go on from the current state; an `animation` value
with play, pause, reverse, seek, repeat and an end event; a scoped "with this transition"; leaving finished for overlays and
hidden elements.

**D20. Windows.** One immutable `window-attributes` value: title bar mode (system, overlay, none), drag regions, caption insets,
always on top, opacity, minimise, backdrop. Popups always native where the host has surfaces. A `native-view` service for a
system view in a layout. Screens have ids, names and rates, with a change event. Context menus are native on macOS.
