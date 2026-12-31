# Unreleased

- **A callback that sets a signal and then reads what follows that signal** reads the old state until it returns (#775): a property that is bound to the signal (`(property el 'text)`), or a second signal or a variable that an observer of the first one sets. Every callback is a transaction now, and observers hear when it ends. Read the signal itself (`signal-ref`, `signal-peek`), or what the callback just computed. A callback that needs the observers to have run before it goes on does the rest in `(call-soon (lambda () ...))`.
- **`signal-ref`, `signal-peek`, `signal-observe!` and `signal-observe-weakly!` on another thread than the interface thread** raise (#780). A worker thread gets the value before it starts, or asks with `(call-now (lambda () (signal-ref s)))`; it sets with `signal-post!` as before. In the Rally language a `state` is a signal: what a recognizer's or a completion source's procedure needs of it is taken before, as in `(let ([known clients]) (recognizer known (lambda (name) (member name known))))`.
- **A program that calls `rs_paint` of `native/rally-skia` itself** leaves out the last two arguments, the damage rectangles (#781), and builds the library again: its interface number has moved on.
- **`keyed-view` calls `make` again** for an item that is not `equal?` to the last one with its key, and puts the new element in the place of the old one (#776). A program that kept the element itself in a variable asks the view for it now. Where a control in the element is dragged, or items change often, let `make` return inputs or give the element signals: the element stays then.
- **`work-undo`, `work-redo` and `work-take-back`** give the same work back where they gave an `off-because` (#777). Ask `(work-undo-off w)`, `(work-redo-off w)` or `(work-take-back-off w id)` whether it can be done: `#f`, or the reason why not.
- **A procedure that fails while a window is laid out or drawn** is reported and given an answer of Rally's own, where the error came out of the frame (#779): `signal-view` keeps the last element, a dock's tab shows its key, a pane or a row is empty, a field shows the value as `~a` writes it. A test that expected the error from `headless-frame!` reads it from the invoker.
- **A growing child in a row that is too narrow** is no longer squeezed below its longest word or its `#:min-width` (#784): the others that grow give way first, and then the row runs over. A child that should rather be cut takes a `#:max-width`.
- **`edit-menu`, `document-menu` and `document-set-menu`** give a menu of the bar, not a list (#786). Write `(menu-bar (document-menu file) (edit-menu))` for `(menu-bar (bar-menu "&File" (document-menu file)) (bar-menu "&Edit" (edit-menu)))`. Where the list itself is used, in a menu with more entries, a toolbar or a `#:context-menu`, it is `(edit-entries)`, `(document-entries file)` and `(document-set-entries files)`.
- **`signal-set!` and `signal-update!`** return `(void)` (#783). A program that used the result reads the signal after it: `(signal-peek s)`.
- **No name is stable for now** (#818). Nothing has to change, but the 130 names that were promised may change like any other: read this page when you go to a new version.
- The text of errors for wrong arguments is new (#785). An action, a command and a menu print as `#<action save "Save">`, and no longer with all that is in them.

# From 0.80 to 0.81

- **A program that builds `native/rally-skia` from the submodule** has to build it again: its interface is number 8, and Rally does not load one of number 7.
- PDFs say what is on their pages (#766), and are larger by that: one of 300 pages of text by 200 KB. Say the language of the text with `#:language`.

# From 0.79 to 0.80

- **Only for a window backend of a program's own:** `popup-surfaces` has a new field before `present!`, `pixels!`; give it `#f`. `make-backend` takes `#:window-pixels!`, which may be left out (#765).

# From 0.78 to 0.79

Nothing has to change. Two things may look different:

- **`read-picture`** gives a file with a colour profile in other colours than before, those that other programs show. A picture kept from an earlier version is not equal to the same file read again (#761).
- **A row that ends at a soft hyphen (U+00AD)** shows one, and is wider by it (#762).

# From 0.77 to 0.78

- **In `#lang rally`**, `(define-values (a b) (values n 2))` where `n` is state is an error now, and so is the same with `match-define`. Its names never followed the state. Write a `derived` for each name that is to follow, or
  `(define-values (a b) (snapshot (values n 2)))` to keep the values of now.

# From 0.76 to 0.77

- **`change-command` with `#:gives`** did nothing with it. Now its function gives two values, the new value and the thing that it made (#741).
- A program that reads what `work->steps-data` gives finds a fifth item in a step that a command made. Files from before are read as they were; Rally 0.76 leaves out the steps of a file that has such items, and says so in its log.

# From 0.75 to 0.76

No program has to change. Two things to know:

- **A `computed` signal that makes a control** no longer runs again when a signal that only the control was given changes; the control follows that one by itself (#683).
- **In `#lang rally`** the names `kept`, `command`, `step`, `this-work` and `this-document` are the language's. A program's own definition of one of them takes its place. One that comes from another module, such as `command` of `rally/objects`,
  has to be left out or renamed where it is required.

# From 0.74 to 0.75

Nothing changes for a program that does none of these:

- **A program that asks for `(current-place)` in what runs later**, as in a timer, a thread or the answer of a dialog: it is `#f` there. Take it while the command runs, `(define place (current-place))`, and use that later (#751).
- **A program that counts on `(current-author)` there:** it is `'person`. `call-as-author` puts later work down to somebody else (#751).

# From 0.73 to 0.74

A program without a door, a web page window or full-text search needs no change.

## A door gives the program's own requests, and its windows only when told to (#736)

Until 0.73 every door let a client read all the windows' contents and use what is in them, unless the program switched that off. Now it is off until the program turns it on, with `#:window-access`.

| Was | Is now |
| --- | --- |
| `(open-door shown)` | `(open-door shown #:window-access 'act)`, or `'read` for a client that only looks |
| `(open-door shown #:act? #f)` | `(open-door shown #:window-access 'read)` |
| `(open-door shown #:operations ops)` | the same, for a client that gets those requests alone; with `#:window-access 'act` it is as it was |
| `(open-door shown #:operations ops #:without '("act"))` | `(open-door shown #:operations ops #:window-access 'read)` |
| `(open-door shown #:operations ops #:without '("windows" "tree" "text" "watch" "act"))` | `(open-door shown #:operations ops)` |

- `serve-door` and rally-kit's `make-door-control` take `#:window-access` in the same way. `#:act?` and `#:without` are gone from all three, and an old one is an error.
- A door with neither operations nor window access is an error that says so.
- `#:without` could leave out single requests. Now `'read` gives all that read and `'act` those and `act`. A program that wants fewer declares its own.
- The command `racket -l- rally/door-mcp NAME` offers a program's windows as before, with `--read-only` without `act`. The program's door decides what is answered.
- `rally/live` and `serve-program` are for a program being written, and give all of it as before.
- A program with its own `current-kit-words`: `'let-programs-detail-with`, `'let-in-detail-with`, `'and-give`, `'and-press`, `'and-do` and `'and-ask` are gone. New are `'let-in-detail-read`, `'can-read-windows`, `'can-read-given`, `'can-press`,
  `'can-do`, `'can-ask`, `'and-can` and `'not-windows`.
- For programs that use Rally's private modules: `open-door/table` has no `#:act?`; `operations-with` takes the program's operations and the window access; `make-served` takes the windows and whether a client presses; `allowed-operations`
  takes a visitor alone; `door-tools` and `source-instructions` take `#:window-access` in place of `#:without`; `base/door-own.rkt` has `window-access/c` in place of `built-in-requests` and `built-in-tools`. `base/mcp.rkt` is unchanged.

## The web page window and the search are packages of their own (#737)

A program that uses `rally/web-page` or `rally/platform/search` requires the same modules as before, and also needs the package with that part's library:

```sh
raco pkg install --auto "https://github.com/marctjones/rally.git?path=rally-web-page"
raco pkg install --auto "https://github.com/marctjones/rally.git?path=rally-search"
```

- A program that is a package names the address among its `deps`, beside Rally's.
- Without `rally-web-page` a page opens in the person's browser, and `web-page-problem` says what to install. Without `rally-search`, opening a database raises an error that names the package.
- `raco rally-bundle` packs what is installed, and says when a program uses a part that is not.
- Updating Rally leaves the libraries that an earlier version brought. They work until `raco pkg remove --auto` takes them away, so install the package now and not when they are missed.
- A program that uses Rally as a submodule and builds the libraries itself needs no change.
- `rally/sign-in` needs neither.

# From 0.63 to 0.64

A program that declares its commands with `action` or `command` needs no change (#706, #700).

- `command-run-on` gives an `off-because` where it raised because the command was off. It still raises for a thing that the command does not take. It gives what the command's procedure gives.
- A step of a text's history that a door's client made has an author. Its source is `'person`, as before.
- New names: rally has `author`, `author?`, `author-kind`, `author-name`, `current-author` and `call-as-author`; rally/objects has the names of `kind` and of commands by keys and values; rally/text has `author-annotation` and `history-node-author`.

# From 0.60 to 0.62

There is no 0.61: its stable names came out with 0.62.

## Stable names

130 names are stable from this version on; the manual lists them under "Stable names" (#699). Three things changed before that, once:

- **`choice`, `radio-group` and rally-kit's `segmented`** take values and tell the value chosen, not its position. `#:selection` is now `#:selected`, `choice-selection` is `choice-selected` and `radio-group-selection` is `radio-group-selected`. For

  ```racket
  (choice (map person-name people) #:selection index #:on-change (lambda (i) (signal-set! index i)))
  ```

  write

  ```racket
  (choice people #:label person-name #:selected person #:on-change (lambda (p) (signal-set! person p)))
  ```

  where `person` holds one of `people`, or `#f` for none. Choices that are strings need no `#:label`. An old `#:selection` is an error that names the options there are, but **a procedure given to `#:on-change` alone is not found that way: it now gets the value**.
  A position that a program saved in its settings has to be read as the value it stood for.
- **`fluent-theme`** is `rally-theme`, with the same arguments.
- **`headless-picture`** is `window-picture`.
- **A program with names of its own like the new ones:** `rally` has `rally-theme`, `choice-selected` and `radio-group-selected`, and `rally/test` has `window-picture`. A definition in the program's own module wins over a required one; another module's needs an `except-in`.
- **`names.txt` of the plain manual** says `stable` or `may-change` for each name, and no longer `settled`.

## Why a command is off

A program that gives `#:enabled?` a boolean needs no change (#697). Four things can be noticed:

- **`text-view-refusal`** answers an `off-because` where it gave a string. Its words are `(off-because-why ...)`, and it can be given to the button's `#:enabled?` as it is.
- **A tooltip** longer than the window allows goes on in further lines, and tooltips show for what is in a dialog too.
- **A long detail in a list's row** leaves the label its room, up to half of the row, and is cut instead of the label.
- **A program with names of its own like the new ones:** `rally` has `off-because`, `off-because?`, `off-because-why`, `off-because-offer` and `action-off-because`, and `rally/element` has `element-off-because`.

Where a program reads an action's `action-enabled?` itself, it may now find an `off-because` there, which is true to `if`. Only a program that gives reasons gets any. `action-enabled-now?` says yes or no.

An extension in a program of its own has to be built with the same Rally as the application, as ever: reasons cross between them in a new form.

# From 0.59 to 0.60

Nothing changes for a program.

# From 0.58 to 0.59

Nothing changes for a program that does none of these:

- **A program that makes or matches a `text-view-state` by position:** it has a further field at the end, `doing` (#691).
- **A program that keeps what `default-text-keymap` gave:** it is the keymap of the key profile in use now, so read it when it is needed. `system-text-keymap`, of `rally/element`, is the system's whatever the profile.
- **A program that shows shortcuts of actions in a place of its own:** `action-keys-now` in place of `action-keys` gives those in use. Either may be a sequence.
- **A program with names of its own like the new ones:** `rally` has `key-profile`, `key-profile?`, `key-profile-id`, `key-profile-name`, `key-profiles`, `system-key-profile`, `emacs-key-profile`, `current-key-profile`, `set-key-profile!`, `find-key-profile` and `action-keys-now`.

# From 0.57 to 0.58

No public name changes. Two things a program may notice:

- **What stands on half a pixel** is drawn at the pixel before it; until now a half went to the even one (#688). A test that compares pictures of a program may find a control one pixel higher or further left. In Rally's gallery that is so for sliders on 3 of its pages.
- **A layout of the program's own**, by `define-element`, runs as before. Inside a scroll area with a bar it is still asked twice at a change in it, since Rally can't tell what such a layout reads.

# From 0.56 to 0.57

Nothing changes for a program that does none of these:

- **An application made by `raco rally-bundle`** has its modules as files in its folder (#652). Copy or sign the whole folder, not the executable alone. What the program requires late is found if it is named by `lazy-require`, `define-runtime-path` or
  `define-runtime-module-path-index`, as before.
- **A program that reads what `grid-view-commit!` answers:** it is `#t` when the edit is over and `#f` when what was typed was refused by the new `#:check-edit` or `#:choices` (#678).
- **A program with names of its own like the new ones:** `rally/grid` has `record-table`, `record-table?`, `record-table-current`, `record-table-records` and `record-table-select!` (#678). A definition in the program's own module wins over a required
  one; another module's needs an `except-in`.

# From 0.55 to 0.56

Nothing changes for a program that does none of these:

- **A program that shows web pages** with the new `rally/web-page` needs WebKitGTK on Linux (`libwebkit2gtk-4.1-0` on Ubuntu). A `.deb` of `raco rally-bundle` asks for it by itself (#673).
- **A program with names of its own like the new ones:** `rally/draw` has `call-with-mask`, `path-rule`, `gradient-spread`, `gradient-units`, `linear-gradient-to`, `radial-gradient-focus` and `radial-gradient-rotation` (#658). A definition in the program's own module wins over a required one; another module's needs an `except-in`.
- **A program that builds the native libraries itself** builds `native/rally-skia` again, since an older one is refused, and `native/rally-webpage` if it shows web pages.

# From 0.54 to 0.55

**Every program looks different** (#684): filled buttons and choices without an outline, rounder corners, cool greys and an indigo. There is no switch back to the old look. Then:

- **A program that used the accent colour the person chose in the system** gives it itself now: `(system-theme look #:accent (system-look-accent look))`. For a colour of the program's own, give that to `system-theme` or `fluent-theme` as `#:accent`.
- **A theme with colours of its own over `default-control-themes`** needs the role `accent-on-selection`: accent text that can be read on `selection`.
- **A control of a program's own that takes its outline from the effect `control-line`:** it draws nothing in light and dark now, and is the outline still in high contrast. Use the colour `stroke-strong`.
- **A rule or a test that expects the accent under a switched-on `icon-button`:** its ground is `selection`.
- **A test that compares colours or pictures** has new values. Compare with `(theme-color theme 'control)` and the like, and the next change of colour breaks nothing.
- **A program with names of its own like the new ones:** `rally` and `rally/test` have `theme-family`, `theme-family?`, `theme-family-id`, `theme-family-name`, `rally-family`, `theme-families` and `find-theme-family`, and rally-text has
  `editor-state-extensions` (#659). A definition in the program's own module wins over a required one; another module's needs an `except-in`.
- **Code that reads the announcements of an `accessibility-update`:** one may have `'left` beside `'polite` and `'assertive`: what is wrong with the field that was just left (#679).

# From 0.53 to 0.54

Nothing changes for a program that does none of these:

- **A program that calls `diagram-part-rect` on a diagram of more than 500 parts and lines:** it is `#f` until the part has a place (#665).
- **A tree whose data has no `items-revision` and changes unseen:** opening one branch no longer reads the other branches again (#449). Give changing data as `mutable-items`, or as a signal.
- **A program that calls `mutable-items-treelist` after every change of a long list:** each first call after a change reads every item. Read with `items-ref` and `items-count` instead (#680).
- **A program that counts on Racket collecting nothing until 256 MB have been allocated:** it collects what is new every 32 MB, until the first window has been left alone, 4 GB have been allocated or 512 MB are in use (#681).

# From 0.52 to 0.53

Nothing changes for a program that does none of these:

- **A program that changes a string that Rally gave it:** what `rope->string` and a field's `#:on-change` and `#:on-enter` give is immutable. Take a copy with `string-copy` before `string-set!` and the like (#597).
- **A program that calls `focus!` on a container with a control in it** to give the container itself the focus: the first control in it gets it now (#597).

# From 0.51 to 0.52

Nothing changes for a program that does none of these:

- **A program with a name of its own like the new one:** `rally/door-tools` has `door-tool-needs` (#670).
- **A test that compares a list's accessibility tree:** a row of a list with columns has a description now, with the text of the further columns (#13).

# From 0.50 to 0.51

Nothing changes for a program that does none of these:

- **A program that catches the error of an element given a colour that its theme lacks:** the error comes when the element is given it, and names the element, the option and the nearest colour (#674).
- **A test that compares the text of the error for a role that no element has:** it lists the roles now (#674).

# From 0.49 to 0.50

Nothing changes for a program. The new names are in modules of their own, `rally/extensions`, `rally/extension-program` and `rally-kit/extension-control`.

# From 0.48 to 0.49

Nothing changes for a program that does none of these:

- **A program or a test that compares the whole text of an error:** when a constructor refuses a value, the text ends with `called at:` and the place of the call. `invocation->string` says `on-change of button at notes.rkt:14:2, owner Notes`, with the place
  in the middle, and for a signal's observer the procedure (#667).
- **A program that takes an empty `element-sources` to mean that it isn't loaded for development:** the list now has the constructor's call in any program.
- **A program with names of its own like the new ones:** `rally/owners` and `rally/element` have `fault-owner`, `value-for-owner` and `value-from-owner`, `rally/test` has `fault-owner`, and `rally/element` has `failure-fault`. A definition in the program's own
  module wins over a required one; another module's needs an `except-in`.

# From 0.47 to 0.48

Nothing changes for a program that does none of these:

- **A program that catches an error of a page's drawing around `print-pages!`:** the error is reported in the log instead, and `then` is called with `#f` (#661). On macOS and Linux the dialog comes once every page is drawn; `#:on-progress` says how far that is.
- **A worker with a `#:memory-limit` on Linux without systemd:** the limit now counts the memory in use, so a worker that was ended for memory it had only reserved goes on (#660).
- **A program with names of its own like the new ones:** `rally/print` has `pages->pdf-soon` (#661), and `rally/dev` has `record-changes!`, `undo-code-change!`, `redo-code-change!` and `code-changes` (#643). A definition in the program's own module wins over a
  required one; another module's needs an `except-in`.
- **A test that picks the inspector's tabs by number:** "Why" and "Changes" stand before "Events" (#643).

# From 0.44 to 0.47

0.45 and 0.46 were never released by themselves. Nothing changes for a program that does none of these:

- **A program with names of its own like the new ones:** `rally/editor` now has `floating` and the names that begin with `floating-` (#537); `rally/grid` has `cell-drawing`, the names that begin with it, and `grid-source-cell-drawing` (#639);
  `rally/forms` has `define-record`, `ask-for-record!`, `record-need` and the other names of `rally/records` but `invalid` and its like (#595); `rally/element` has `make-failure-log`, `call-retryable` and the names that begin with `failure-` (#656); `rally/door` has
  `door-operation` and the names that begin with `door-operation-` or `door-caller` (#649); and `rally/objects` has `command-run-on`. A definition in the program's own module wins over a required one; another module's needs an `except-in`.
- **A text whose program already used a character property called `'floating`** for something else must give it another name.
- **An `#:ask` of `open-door` or an `operation`** that is written out may now be answered with `'ask` too.
- **A program that uses `rally/private/base/door-tools`:** `#:act? #f` is `#:without '("act")`.

# From 0.43 to 0.44

Nothing changes for a program that does none of these:

- **Code that reads what others made:** `completion-text` may give a procedure (#625), and `line-look-wrap-prefix` a `wrap-under` (#571).
- **A program with names of its own like the new ones:** `rally/transfer` now has `clipboard`, `clipboard-read`, `clipboard-write` and `clipboard-forms` (#517). A definition in the program's own module wins over a
  required one; another module's needs an `except-in`.
- **A program that required `rally/private/tree/clipboard`** for these four takes them from `rally/transfer`.

# From 0.41.1 to 0.42

This release breaks programs once, so that `rally` can grow without getting in anybody's way. Most programs only add modules to a `require`.

**`rally` gave up 330 of its 701 names to narrower modules** (#472). Require those that you use beside `rally`:

| Module | What moved there |
| --- | --- |
| `rally/grid` | `grid-view`, `data-grid`, grid sources, selections, and cell styles, lines, edits and marks |
| `rally/dock` | `dock`, dock layouts and their edits |
| `rally/documents` | `document`, `document-set`, their windows, and recovered work |
| `rally/print` | `paginate`, `paginate-text`, `print-pages!`, `page-setup-dialog` and pages as values |
| `rally/forms` | `record-form`, its fields and entries |
| `rally/transfer` | the clipboard in several forms (`clip`, `request-clipboard`), and drag and drop. `request-clipboard-text` and `set-clipboard-text!` stay in `rally` |
| `rally/system` | notifications, the tray, keys that work everywhere, progress on the program's icon, and `system-look` |
| `rally/owners` | owners, `owned-view`, invocations, the paste check and what watches for a window that stands still |

`racket rally-tools/split-requires.rkt FILE-OR-FOLDER ...`, in a copy of Rally's repository, changes the requires of a program, and `--dry-run` only says what it would do. It names what it
leaves to a person. A name that `rally/element`, `rally/test` or `rally/editor` also gives is still there. `rally-tools/moved-names.rktd` lists all of them.

**What went** (#635, #637), and what to write instead:

- `page-break`, an element: `#:page-break-before? #t` on the element that starts the page. The property `'page-break` of a text is another thing, and stays.
- `#:overview?` of `text-view`: nothing. `#:scroll-marks` still marks places on the scroll bar.
- The link and heading entries in the menu of a styled text, and the commands `'link` and `'heading-1` to `'heading-6`: entries of the program's own, in `#:context-menu`. Only it
  knows what address a link has and which headings a document may have.
- `rope-invariant-errors`, `rope-chunk-min`, `rope-chunk-max`, `rope-chunks`, `rope-leaf-count`, `rope-depth`, `decoration-set-invariant-errors` and `decoration-set-depth` of
  `rally/editor` and `rally/text`: they are in `rally-text/main`, for tests of the text model.
- `star-rating`, `focus-mode` (`dock-solo`, `dock-solo-apply`, `dimmed`), `accent-picker` (`accented-theme`, `theme-preview`) and `history-slider` of `rally-kit`: copy the file from
  `rally-demo/controls/`. Their words left `english-kit-words`, so a translation has to leave out `'beginning`, `'undone`, `'history`, `'usual` and `'an-option`.

**Things to look at:** `time-picker` of `rally-kit` asks for an hour from 1 to 12 and for AM or PM where the person's locale writes a time so (#636). An element made from `inputs` belongs to
the owner whose code made the inputs, and not to whoever shows it (#645).

# From 0.41 to 0.41.1

Nothing changes for a program, nor for a client made with `rally/door-client` or `rally/door-mcp`. A client that you wrote yourself, for a door that asks the person, takes `"pass"` from the reply to its hello
and sends it in its next hello. Without it the person is asked again.

# From 0.40 to 0.41

No public name went. Things to look at:

- The text style `error` no longer colours the letters, only the wave under them (#519). A program that used it for red text uses `(text-style #:color 'error)`.
- A style over another that has an underline brings that line's colour too, or the text's when it names none (`merge-text-styles`).
- A wavy underline in a label or a grid's cell is drawn as a wave. It was a straight line.

# From 0.39 to 0.40

No public name went, and none changed. `set-paste-check!` is new, and a program that does not call it has nothing to do (#503).

# From 0.38 to 0.39

Nothing changes for a program. On Windows an exit code of 1 from a worker is the worker's own again (#633).

# From 0.37 to 0.38

No public name went, and none changed. Things to look at:

- On Windows the programs that a worker started end when the worker does, also when it ends by itself (#626). A program that is to go on after its worker is
  started by Racket's `subprocess` from the program itself. Whoever gave a worker a very high memory limit only to have such programs ended can stop doing so.
- A program that prints long documents can make their pages with `paginate-text-soon`, so that its windows go on meanwhile (#630).
- In a list or tree whose fixed `#:columns` are wider than it, the column without a width is 80 wide, 120 in a tree, and the last ones run past the end (#632). It had nothing before.

# From 0.36 to 0.37

No public name went, and none changed. Things to look at:

- What is beside the divider of a split pane or a dock has one pixel less, for the divider is 7 wide (#576). Under the density `'touch` a dock's dividers are 25 wide, as a split pane's are (#554).
- A stepper under the density `'touch` is 80 wide and no longer 40 (#554).

# From 0.34 to 0.36

No public name went, and none changed. Things to look at:

- A program that names other fonts for signs such as ♦ and ☎, or draws them as shapes, so that they take the text's colour can stop doing so. One that wants such a sign in colours writes U+FE0F after it (#534).
- A program that made up for the place of a line that begins with a tab, or used `call-with-clip-path` for a rectangle in a turned drawing, can stop doing so (#533, #624).
- `choose-file` for a file to save gives a path with an ending where the person typed none (#620). A program that added one itself can stop doing so. One that saves files without an ending offers a `#:name` without one, and no `#:filters`.
- A program that passes its own theme has a title bar that is as dark as it (#575).
- `current-print-answer` may also answer a pair, the paper that somebody chose. Nothing else about it changed (#558).
- The native libraries are new, set 14. An update by `raco pkg update` brings them; a checkout that builds its own runs `cargo build --release --locked` in `native/rally-skia` again.

# From 0.33 to 0.34

One thing to change, for a program that is packaged and has a door:

- `raco rally-bundle` refuses a program that has `rally/door` in it, itself or by a library such as `rally-kit/door-control`, when its description does not say so. Add the line
  `(door #t)` to the description. If the program should have no door, something it requires brings one (#527).

Things to look at:

- An application made by `raco rally-bundle` has a folder of licence texts. For a native library that was built on the computer rather than installed, the command asks `cargo` and `rustc` what is linked into it, so
  both have to be there, with the toolchain that rustup installs (#508).
- `door-read-only` is in `rally/element` too, for a part that marks what a client may only read and has no door itself (#527).
- `racket rally-tools/surface.rkt rewrite FILE ...` keeps `only-in`, `except-in`, `prefix-in` and `rename-in` when it rewrites a program's requires, and leaves a module of which the program uses no name (#501).

# From 0.32 to 0.33

No public name went, and none changed. Things to look at:

- `selection-map`, and so a text view's selection after an edit, keeps selected what an edit put in place of the selected text. A program that put the selection back itself can stop doing so (#516).
- Alt with an arrow key in a grid no longer moves the selection. It goes to `#:on-key` and the program's shortcuts (#502).
- A program that reads the message of an error to tell what was called finds `column` or `row` where it said `stack`, and `font` where it said `new-font` (#404).

# From 0.31 to 0.32

No public name went, and none changed. Things to look at:

- `rally/editor` has new names: `page-setup-scale`, `page-line`, `page-line?`, `page-line-left`, `page-line-middle` and `page-line-right` (#521, #524).
  A module that defines one of its own is not affected; one that takes the same name from another module is told so when it is compiled.
- `#:zoom` of a text view with `#:pages` draws the sheets larger or smaller. It did nothing there before, so a program that gave one all the same now sees it (#521).
- A picture that comes from the clipboard or a drag has the scale that its file says, so one of a Retina screen is half as large as it was. Its pixels are the same (#614).
- A page starts behind a character that has the property `'page-break`, and a table that says `'table-lines` is drawn with those. Properties of these names that a program used for something else need others (#611, #532).

# From 0.30 to 0.31

No public name went, and none changed. A program that requires modules of `rally/private/`, which are internal, may have to look at one: `draw-flow-row!`, `draw-flow-text!`, `draw-flow-box!` and
`draw-flow-cells!` are in `rally/private/paint-kit/text-flow`, and no longer in `rally/private/mechanisms/text-flow` (#600).

# From 0.29 to 0.30

No public name went, and each keeps its contract. Things to look at:

- A program that requires modules of `rally/private/`, which are internal, gets their names without contracts there now, so a wrong value is found later and with another message. The public
  modules have the same names under contract. A file that requires both a public module and a private one can be told `identifier already required`: take the name from the public one alone (#490).
- An item source's `#:label` and `#:detail` that give no string raise an error of their own, `#:label did not give a string`, where it was a contract's. So does a keyed view's `#:make` (#490).
- On Linux Rally sets `GSK_RENDERER` to `cairo` when it is not set, for its own process and those that it starts. To have GTK's own choice, set it yourself, as `GSK_RENDERER=ngl` (#612).

# From 0.28 to 0.29

No public name went. Things to look at:

- A `cell-line` that names no colour is drawn in the theme's `text`, where it was `stroke`. To keep the old colour, give `#:color 'stroke` (#484).
- A cell's long text (`#:overflow?`) goes on past the edge of the frozen columns, stops at a merged cell, and stays in its cell where that is merged (#485).
- A painter of your own that drew a ring with the numbers 2 and 1 reads the theme's metrics `'focus-width` and `'focus-gap`, or gives the look that it has to `draw-focus-ring!`, which has them (#437).
- A theme from `make-theme` with rules that name the colour `'typing-ring` need not have it: it is the accent (#437).

# From 0.25 to 0.28

No public name went. Things to look at:

- On macOS a compact control is 28 high; elsewhere it stays 24 (#437).
- A list or a tree has a ground and a thin border (#438).
- `rally` has new names for grid cells (#484, #485): `cell-line` and `cell-border` and their accessors, `cell-style-overflow?` and `cell-style-border`. A program that defines one of its own is not affected.

- On the headless host (`RALLY_HOST=headless`), `open-file`, `open-url`, `reveal!` and `trash!` raise unless `current-files-backend` is set. A test of a real backend asks for it: `(parameterize ([current-files-backend (system-files-backend)]) ...)` (#487).
- A canvas with `#:on-pointer` takes a `'context-menu` event only when the action answers `#t`. Otherwise a context menu of the canvas, or of what it is in, opens (#486).
- In the scripting prompt, `text` of a thing is `#<thing>`. An entry of several lines from the history is asked about as a paste is (#525).
- A door takes 16 connections. A further client is told `refused` (#545).

# From 0.21 to 0.25

There are no versions 0.22 to 0.24. No public name went or got another meaning. Things to look at in lists, paragraphs, tables and text fields:

- `line-look` has five more fields after `indent-end`: `line-spacing`, `tab-stops`, `borders`, `background` and `prefix-style` (#435, #477). A program that makes one itself, or matches on it, gives them; one that uses
  `line-decoration` changes nothing.
- A bullet of a rich text's list is in the color of the text, or of the heading it stands before; it was dim (#435). An item with `'indent-first` or `'indent-start` is where it was.
- A table of a text view whose first letter is Hebrew or Arabic has its first column at the right (#435).
- `html->styled-text` and `rtf->styled-text` with `#:rich? #t` give a list's items `'list-level` and no longer a bullet or a number in the text (#435). Without `#:rich?` they do as before.
- New public names, in case yours clash with them: `text-list-marker`, `line-look-line-spacing`, `line-look-tab-stops`, `line-look-borders`, `line-look-background` and `line-look-prefix-style`.
- `text-input-key` and `text-input-edit` of `rally/element` answer `#t` for a key or a command that was theirs and changed nothing; they gave back the same state (#469). A caller that tells the two apart needs no change if it asks for `field-state?`.
- The private module `rally/private/base/field-model.rkt` is `rally/private/mechanisms/line-editing.rkt`, without `field-set-text`, `field-word-left` and `field-word-right`: use `field-move` with `'word-left` or `'word-right` (#469).

And for doors and packaged applications:

- New public names, in case yours clash with them: `door-clients` and `door-read-only` in `rally/door` (#441). `rally/door-mcp`, `rally-kit/door-control` and `rally-kit/scripting` are new modules, and change nothing until a program uses them.
- `raco rally-bundle` refuses a program that requires `rally-kit/scripting` until its description says `(scripting #t)` (#443).

And in lists and grids, the accessibility tree and views described as data:

- A list and a grid take Copy themselves while something in them is selected (#409). A program that copies from one by itself, with an `edit-menu`'s `#:run`, an `#:on-key` or a key of its own above the view,
  gives the view that procedure as `#:copy`, or `#:copy #f` to go on as before.
- The accessibility tree of a list with `#:columns` starts with its headings, also without `#:on-sort`, and a row's text has its cells after its label (#446). A test that counts a list's nodes has to know.
- `property-spec` has one more field, `described`, the last (#466). `make-property-spec` takes it as `#:described` and needs no change.
- `list/data` and `table/data` no longer take `#:row`, which did nothing (#466).
- New public names, in case yours clash with them, in `rally/element`: `root->text`, `root-text`, `root-text-at`, `root-text-range`, `text-place`, `row-texts`, `row-texts-line`, `row-texts->string`, `element-row-texts` and what
  belongs to them; `rally/test` has the first five too. `rally/description` and `rally/describe` have `rich-text-edited`, `columns-moved`, `cells-dropped` and
  `shared-text-properties` (#434). The module `rally/pictures` is new (#445), and changes nothing until a program uses it.

# From 0.19 to 0.21

There is no version 0.20. No public name changed. Three things to look at:

- `text-view-state-offset` can be below 0 in a view with `#:pages`, where the view starts in a page's margin (#436). Without pages it is as it was.
- Command-Return, and Control-Enter on Linux and Windows, starts a page in a text view with pages (#436). A program that has a use of its own for the key binds it, as for any other command.
- A procedure given to a text view as `#:decorations` is taken to say the same of a line that did not change for as long as the view has the same procedure (#467). A program whose procedure reads something of
  its own, such as a setting, gives another procedure when that changes; otherwise the scroll bar is a little off until the lines have been in view. What is in view is right either way.

# From 0.18 to 0.19

Little that a program has to change:

- The functions of `rally/text`, and those that `rally/editor` has from the text model, have contracts (#465). A wrong argument, which raised somewhere inside or went into the text, raises where it is given.
- A text of more than 20 million characters on the clipboard, or dropped, is left out (#440). A program for larger ones sets `current-text-limit`, or gives it `#f`.
- `open-url` refuses a `file:` address of another computer in every spelling; it let `file:////server/share` through on Windows (#440).
- On Linux a file on another disk goes to that disk's trash only when the trash folder there is the person's own; `trash!` raises otherwise (#440).
- New public names, in case yours clash with them: `current-text-limit` in `rally`; `launch-sandboxed-worker` and `sandbox-problem` in `rally/platform/processes`.

# From 0.17 to 0.18

Little that a program has to change:

- `set-property!` refuses a value that the property's contract does not accept, as a constructor and a bound signal do (#507). Up to 0.17 it took any, and the window was then not drawn.
- An element's `#:on-event` around a text view or a scroll area may now hear `wheel-event`s that those kept: they pass on the wheel when all they have is in sight (#505).
- A checkout is compiled with `raco make` of the program alone: it finds the parts of Rally that are loaded later (#506). Only the services that a program requires by themselves, such as
  `rally/platform/files`, load a part for each system that has to be compiled by name, for example `raco make rally/platform/private/files-macos.rkt`. An install compiles all of it, as before.

# From 0.16 to 0.17

**The developer tools are in `rally/dev`** (#464). `rally` no longer has these names; a program that uses one requires `rally/dev` beside it:

`reloadable`, `view-state`, `define-once`, `live-require`, `rally-reload!`, `current-live-redefinition?`, `element-sources`, `reloaded`, `reloaded?`, `reloaded-files`,
`reloaded-types`, `reloaded-views`, `reloaded-problems`, `run-live`, `open-inspector`, `current-source-opener`.

```racket
(require rally rally/dev)     ; for (reloadable 'page (page-view))
```

`racket -l- rally/live app.rkt` is as it was.

**Roles, states and actions are closed lists** (#462). `semantics`, `vnode`, `#:role`, and `find` in a test refuse a word that is not in them, where a screen reader was told nothing before. The
manual has the lists, under `role/c`. For an action of your own, give `#:actions` a list of `action`s, whose ids are free; as a hash it takes only the names in the list.

Also:

- An element type whose `#:semantics` or `#:rows` read something that is neither the element's own, nor below it, nor a relation, calls `(invalidate! el '(accessibility))` when that changes (#399). Up to 0.16
  any change in the window had it read again.
- `accessibility-node` has one more field, `control`, the last (#462). A program that makes one itself, or matches on all its fields, adds it.
- `checkbox?`, `switch?`, `radio-group?`, `icon-button?`, `choice?` and `tabs?` say whether that control made the element. An element that only wears the control's style is none now.
- A door's hello has `"operations"`, a node has `"control"`, and there is a request `watch` (#463). The format is still version 1: a client for 0.16 goes on as it was.
- New public names, in case yours clash with them: `role/c`, `state/c`, `action-name/c`, `element-control`, `accessibility-node-control`, `door-watch!` and `door-wait`.

# From 0.15 to 0.16

Two things a program may have to change (#461). Both concern programs that report errors in their own way or make element types.

**An invoker takes a third argument**, an `invocation?`, which says what is called: `invocation-kind`, `invocation-name`, `invocation-element` and
`invocation-owner`.

```racket
(current-invoker (lambda (thunk default) ...))         ; up to 0.15
(current-invoker (lambda (thunk default what) ...))    ; since 0.16
```

One that is called directly, such as `guarded-invoker`, takes it as well. `(invocation->string what)` is a line for a report.

- The invoker is also given calls that it was not given before: layout, painting, semantics and events of element types that the program defines. An
  invoker that counts calls, or that shows a message for each error, now meets a painting that fails, on each frame.
- When such a hook raises under `guarded-invoker`, the window goes on with the element's last layout or painting. Until 0.15 the whole frame was lost.
  `direct-invoker`, which tests use, still lets the raise through.

**`element-owner`** gives the owner whose code made the element, an `owner?`, or `#f` for the program's own. Until 0.15 it gave a
procedure of Rally's own for an element that shows, and `#f` for one that does not; use `element-root-of` for that.

Also:

- A module that requires both a public module and one of `rally/private/`, which was never promised to work, may find that `element-parent`, `root-focus!`,
  `fire!`, `set-theme-source!` and others like them are two different bindings now, and Racket refuses the second. Take them from the public module.
- New public names, in case yours clash with them: `owned-view`, `make-owner`, `call-as-owner`, `current-owner`, `close-owner!`, the `invocation-` and `stall-`
  names, `report-stall`, `end-stalled-call!` and `current-watchdog-action`.

# From 0.13 to 0.14

Every file of Rally is at a new path (#455). The public modules keep the names a program uses, so a program that requires `rally`, `rally/editor`,
`rally/text`, `rally/draw`, `rally/element`, `rally/test`, `rally/description`, `rally/describe`, `rally/door`, `rally/door-client`, `rally/live`,
`rally/platform/...`, `rally-text/...`, `rally-kit/...` or `rally-racket-draw/...` from an installed Rally changes nothing. No public name
is gone or means something else.

**A program that requires Rally by path**, from a checkout beside it or inside it, has one folder more: `"../rally/main.rkt"` is
`"../rally/rally/main.rkt"`. `racket rally/rally-tools/surface.rkt rewrite FILE ...` does it for you: it puts paths and names of before 0.14
to the new ones, and then to the public modules where those have what the file uses. It tells what it left alone. Compile Rally and the tool first, with
`raco make rally/rally/main.rkt rally/rally-tools/surface.rkt`; otherwise it takes minutes and says nothing. The tables below have
every path that changed.

**Everything that is not public is in `rally/private/`**, a folder for each layer, and may change in any version. A module that was required as
`rally/signal` was never public, but it worked; now it is `rally/private/tree/signal`, and what a program may use of it is in `rally`.
`rally/rally-text/main` is `rally-text/main`, `rally/rally-kit/main` is `rally-kit/main`, and `rally/rally-racket-draw/pict` is `rally-racket-draw/pict`.

**`rally-platform` is no longer a package of its own.** Its modules come with `rally`, under the names they had. Who has both installed updates
them in one command, since Racket does not let two packages hold one module:

```sh
raco pkg update --auto "https://github.com/marctjones/rally.git#v0.14" "https://github.com/marctjones/rally.git?path=rally-platform#v0.14"
```

`rally-platform` is then empty and can be removed with `raco pkg remove rally-platform`. A package that depended on it depends on `rally`.
Updating only one of the two stops and changes nothing: for `rally` alone Racket says that the packages conflict, and for `rally-platform` alone that
it needs a `rally` of 0.14 ("have 0.11, need 0.14", then "cannot find package on catalogs", "package: rally"). Both mean: update the two in one command, as above. The library packages of the older version, whose names end in
`-9`, stay behind and do no harm; `raco pkg remove --auto` takes them away.

Also:

- `rally/describe` is one of the public modules now, for a place that makes descriptions and shows nothing. It has the names it had.
- A new name in one of Rally's modules is public only when Rally says so (#460). Until 0.13 some came out with a public module by accident; none of
  those was taken away.
- Folders of a checkout: `tests/` is `rally-tests/`, `demo/` is `rally-demo/`, `tools/` is `rally-tools/`, `scribblings/` is `rally/scribblings/`, and
  `rally-platform/rally/platform/` is `rally/platform/`. `rally-text/`, `rally-kit/`, `rally-racket-draw/`, `rally-bundle/`, `native/` and `docs/` are where they were.
- A checkout is compiled with `raco make rally/main.rkt rally/private/drawing/skia/backend.rkt rally/private/tree/live-loader.rkt`: the last two are loaded when they are
  needed, so the first does not compile them (from 0.18 on it does). An install compiles all of it.
- An install no longer compiles Rally's tests, demos and tools. The gallery runs from a checkout, as before.

The public modules, from the root of a checkout:

| Up to 0.13 | Since 0.14 |
| --- | --- |
| `description.rkt` | `rally/description.rkt` |
| `door-client.rkt` | `rally/door-client.rkt` |
| `door.rkt` | `rally/door.rkt` |
| `draw.rkt` | `rally/draw.rkt` |
| `editor.rkt` | `rally/editor.rkt` |
| `element.rkt` | `rally/element.rkt` |
| `live.rkt` | `rally/live.rkt` |
| `main.rkt` | `rally/main.rkt` |
| `test.rkt` | `rally/test.rkt` |
| `text.rkt` | `rally/text.rkt` |

The services, whose names (`rally/platform/files` and the others) are as they were:

| Up to 0.13 | Since 0.14 |
| --- | --- |
| `rally-platform/rally/platform/credentials.rkt` | `rally/platform/credentials.rkt` |
| `rally-platform/rally/platform/disk.rkt` | `rally/platform/disk.rkt` |
| `rally-platform/rally/platform/files.rkt` | `rally/platform/files.rkt` |
| `rally-platform/rally/platform/locale.rkt` | `rally/platform/locale.rkt` |
| `rally-platform/rally/platform/paper.rkt` | `rally/platform/paper.rkt` |
| `rally-platform/rally/platform/paths.rkt` | `rally/platform/paths.rkt` |
| `rally-platform/rally/platform/private/credentials-macos.rkt` | `rally/platform/private/credentials-macos.rkt` |
| `rally-platform/rally/platform/private/credentials-unix.rkt` | `rally/platform/private/credentials-unix.rkt` |
| `rally-platform/rally/platform/private/credentials-windows.rkt` | `rally/platform/private/credentials-windows.rkt` |
| `rally-platform/rally/platform/private/dbus.rkt` | `rally/platform/private/dbus.rkt` |
| `rally-platform/rally/platform/private/file-url.rkt` | `rally/platform/private/file-url.rkt` |
| `rally-platform/rally/platform/private/files-macos.rkt` | `rally/platform/private/files-macos.rkt` |
| `rally-platform/rally/platform/private/files-unix.rkt` | `rally/platform/private/files-unix.rkt` |
| `rally-platform/rally/platform/private/files-windows.rkt` | `rally/platform/private/files-windows.rkt` |
| `rally-platform/rally/platform/private/icu.rkt` | `rally/platform/private/icu.rkt` |
| `rally-platform/rally/platform/private/locale-macos.rkt` | `rally/platform/private/locale-macos.rkt` |
| `rally-platform/rally/platform/private/locale-names.rkt` | `rally/platform/private/locale-names.rkt` |
| `rally-platform/rally/platform/private/locale-unix.rkt` | `rally/platform/private/locale-unix.rkt` |
| `rally-platform/rally/platform/private/locale-windows.rkt` | `rally/platform/private/locale-windows.rkt` |
| `rally-platform/rally/platform/private/os.rkt` | `rally/platform/private/os.rkt` |
| `rally-platform/rally/platform/private/paper-macos.rkt` | `rally/platform/private/paper-macos.rkt` |
| `rally-platform/rally/platform/private/paper-unix.rkt` | `rally/platform/private/paper-unix.rkt` |
| `rally-platform/rally/platform/private/paper-windows.rkt` | `rally/platform/private/paper-windows.rkt` |
| `rally-platform/rally/platform/private/paths-macos.rkt` | `rally/platform/private/paths-macos.rkt` |
| `rally-platform/rally/platform/private/paths-unix.rkt` | `rally/platform/private/paths-unix.rkt` |
| `rally-platform/rally/platform/private/paths-windows.rkt` | `rally/platform/private/paths-windows.rkt` |
| `rally-platform/rally/platform/private/processes-macos.rkt` | `rally/platform/private/processes-macos.rkt` |
| `rally-platform/rally/platform/private/processes-unix.rkt` | `rally/platform/private/processes-unix.rkt` |
| `rally-platform/rally/platform/private/processes-windows.rkt` | `rally/platform/private/processes-windows.rkt` |
| `rally-platform/rally/platform/private/programs.rkt` | `rally/platform/private/programs.rkt` |
| `rally-platform/rally/platform/private/spawn.rkt` | `rally/platform/private/spawn.rkt` |
| `rally-platform/rally/platform/private/spelling-macos.rkt` | `rally/platform/private/spelling-macos.rkt` |
| `rally-platform/rally/platform/private/spelling-unix.rkt` | `rally/platform/private/spelling-unix.rkt` |
| `rally-platform/rally/platform/private/spelling-windows.rkt` | `rally/platform/private/spelling-windows.rkt` |
| `rally-platform/rally/platform/private/spelling-words.rkt` | `rally/platform/private/spelling-words.rkt` |
| `rally-platform/rally/platform/private/sqlite-ffi.rkt` | `rally/platform/private/sqlite-ffi.rkt` |
| `rally-platform/rally/platform/private/utf16.rkt` | `rally/platform/private/utf16.rkt` |
| `rally-platform/rally/platform/processes.rkt` | `rally/platform/processes.rkt` |
| `rally-platform/rally/platform/recovery.rkt` | `rally/platform/recovery.rkt` |
| `rally-platform/rally/platform/search.rkt` | `rally/platform/search.rkt` |
| `rally-platform/rally/platform/spelling.rkt` | `rally/platform/spelling.rkt` |
| `rally-platform/rally/platform/tools/build-sqlite.rkt` | `rally/platform/tools/build-sqlite.rkt` |
| `rally-platform/rally/platform/updates.rkt` | `rally/platform/updates.rkt` |

What is not public, and one file for tests:

| Up to 0.13 | Since 0.14 |
| --- | --- |
| `accessibility-bridge.rkt` | `rally/private/runtime/accessibility-bridge.rkt` |
| `accessibility.rkt` | `rally/private/mechanisms/accessibility.rkt` |
| `action.rkt` | `rally/private/tree/action.rkt` |
| `arriving.rkt` | `rally/private/mechanisms/arriving.rkt` |
| `behavior.rkt` | `rally/private/runtime/behavior.rkt` |
| `clipboard.rkt` | `rally/private/tree/clipboard.rkt` |
| `color.rkt` | `rally/private/drawing/color.rkt` |
| `controls/base.rkt` | `rally/private/paint-kit/base.rkt` |
| `controls/choice.rkt` | `rally/private/controls/choice.rkt` |
| `controls/combo-box.rkt` | `rally/private/controls/combo-box.rkt` |
| `controls/data-grid.rkt` | `rally/private/controls/data-grid.rkt` |
| `controls/description-view.rkt` | `rally/private/description/description-view.rkt` |
| `controls/icon-button.rkt` | `rally/private/controls/icon-button.rkt` |
| `controls/menu.rkt` | `rally/private/controls/menu.rkt` |
| `controls/number-field.rkt` | `rally/private/controls/number-field.rkt` |
| `controls/place-view.rkt` | `rally/private/description/place-view.rkt` |
| `controls/record-form.rkt` | `rally/private/controls/record-form.rkt` |
| `controls/simple.rkt` | `rally/private/controls/simple.rkt` |
| `controls/tabs.rkt` | `rally/private/controls/tabs.rkt` |
| `controls/task-view.rkt` | `rally/private/controls/task-view.rkt` |
| `controls/text-area.rkt` | `rally/private/controls/text-area.rkt` |
| `controls/toolbar.rkt` | `rally/private/controls/toolbar.rkt` |
| `controls/tree.rkt` | `rally/private/controls/tree.rkt` |
| `cursor.rkt` | `rally/private/base/cursor.rkt` |
| `describe.rkt` | `rally/private/description/describe.rkt` |
| `dock-layout.rkt` | `rally/private/mechanisms/dock-layout.rkt` |
| `door-link.rkt` | `rally/private/base/door-link.rkt` |
| `drag.rkt` | `rally/private/tree/drag.rkt` |
| `edit-menu.rkt` | `rally/private/mechanisms/edit-menu.rkt` |
| `effect.rkt` | `rally/private/drawing/effect.rkt` |
| `elements/button.rkt` | `rally/private/elements/button.rkt` |
| `elements/dialog.rkt` | `rally/private/elements/dialog.rkt` |
| `elements/dock.rkt` | `rally/private/elements/dock.rkt` |
| `elements/grid-view.rkt` | `rally/private/elements/grid-view.rkt` |
| `elements/image.rkt` | `rally/private/elements/image.rkt` |
| `elements/list-view.rkt` | `rally/private/elements/list-view.rkt` |
| `elements/menu-strip.rkt` | `rally/private/elements/menu-strip.rkt` |
| `elements/popup.rkt` | `rally/private/elements/popup.rkt` |
| `elements/progress.rkt` | `rally/private/elements/progress.rkt` |
| `elements/reveal.rkt` | `rally/private/elements/reveal.rkt` |
| `elements/scroll-area.rkt` | `rally/private/elements/scroll-area.rkt` |
| `elements/signal-view.rkt` | `rally/private/elements/signal-view.rkt` |
| `elements/slider.rkt` | `rally/private/elements/slider.rkt` |
| `elements/split-pane.rkt` | `rally/private/elements/split-pane.rkt` |
| `elements/stepper.rkt` | `rally/private/elements/stepper.rkt` |
| `elements/text-field.rkt` | `rally/private/elements/text-field.rkt` |
| `elements/text-view.rkt` | `rally/private/elements/text-view.rkt` |
| `elements/text.rkt` | `rally/private/elements/text.rkt` |
| `elements/toolbar-panel.rkt` | `rally/private/elements/toolbar-panel.rkt` |
| `field-model.rkt` | `rally/private/mechanisms/line-editing.rkt` |
| `font.rkt` | `rally/private/drawing/font.rkt` |
| `fonts.rkt` | `rally/private/drawing/fonts.rkt` |
| `geom.rkt` | `rally/private/base/geom.rkt` |
| `gfx.rkt` | `rally/private/drawing/gfx.rkt` |
| `grid-source.rkt` | `rally/private/mechanisms/grid-source.rkt` |
| `host/app-progress.rkt` | `rally/private/tree/app-progress.rkt` |
| `host/application.rkt` | `rally/private/windows/application.rkt` |
| `host/backdrop.rkt` | `rally/private/tree/backdrop.rkt` |
| `host/cocoa/accessibility.rkt` | `rally/private/host/cocoa/accessibility.rkt` |
| `host/cocoa/app-progress.rkt` | `rally/private/host/cocoa/app-progress.rkt` |
| `host/cocoa/app.rkt` | `rally/private/host/cocoa/app.rkt` |
| `host/cocoa/ax-text.rkt` | `rally/private/host/cocoa/ax-text.rkt` |
| `host/cocoa/backdrop.rkt` | `rally/private/host/cocoa/backdrop.rkt` |
| `host/cocoa/backend.rkt` | `rally/private/host/cocoa/backend.rkt` |
| `host/cocoa/drag.rkt` | `rally/private/host/cocoa/drag.rkt` |
| `host/cocoa/ffi.rkt` | `rally/private/host/cocoa/ffi.rkt` |
| `host/cocoa/file-panel.rkt` | `rally/private/host/cocoa/file-panel.rkt` |
| `host/cocoa/global-keys.rkt` | `rally/private/host/cocoa/global-keys.rkt` |
| `host/cocoa/menu.rkt` | `rally/private/host/cocoa/menu.rkt` |
| `host/cocoa/notifications.rkt` | `rally/private/host/cocoa/notifications.rkt` |
| `host/cocoa/panels.rkt` | `rally/private/host/cocoa/panels.rkt` |
| `host/cocoa/pasteboard.rkt` | `rally/private/host/cocoa/pasteboard.rkt` |
| `host/cocoa/present.rkt` | `rally/private/host/cocoa/present.rkt` |
| `host/cocoa/print.rkt` | `rally/private/host/cocoa/print.rkt` |
| `host/cocoa/secure-input.rkt` | `rally/private/host/cocoa/secure-input.rkt` |
| `host/cocoa/tray.rkt` | `rally/private/host/cocoa/tray.rkt` |
| `host/document-set.rkt` | `rally/private/windows/document-set.rkt` |
| `host/documents.rkt` | `rally/private/windows/documents.rkt` |
| `host/door.rkt` | `rally/private/windows/door.rkt` |
| `host/global-keys.rkt` | `rally/private/tree/global-keys.rkt` |
| `host/gtk/app-progress.rkt` | `rally/private/host/gtk/app-progress.rkt` |
| `host/gtk/backend.rkt` | `rally/private/host/gtk/backend.rkt` |
| `host/gtk/clip.rkt` | `rally/private/host/gtk/clip.rkt` |
| `host/gtk/dbus.rkt` | `rally/private/host/gtk/dbus.rkt` |
| `host/gtk/drag.rkt` | `rally/private/host/gtk/drag.rkt` |
| `host/gtk/ffi.rkt` | `rally/private/host/gtk/ffi.rkt` |
| `host/gtk/global-keys.rkt` | `rally/private/host/gtk/global-keys.rkt` |
| `host/gtk/notifications.rkt` | `rally/private/host/gtk/notifications.rkt` |
| `host/gtk/pointer.rkt` | `rally/private/host/gtk/pointer.rkt` |
| `host/gtk/print.rkt` | `rally/private/host/gtk/print.rkt` |
| `host/gtk/shell.rkt` | `rally/private/host/gtk/shell.rkt` |
| `host/gtk/tray.rkt` | `rally/private/host/gtk/tray.rkt` |
| `host/headless.rkt` | `rally/private/host/headless.rkt` |
| `host/native/accesskit-text.rkt` | `rally/private/host/native/accesskit-text.rkt` |
| `host/native/accesskit.rkt` | `rally/private/host/native/accesskit.rkt` |
| `host/native/backend.rkt` | `rally/private/host/native/backend.rkt` |
| `host/native/callback.rkt` | `rally/private/host/native/callback.rkt` |
| `host/native/clip-parts.rkt` | `rally/private/host/native/clip-parts.rkt` |
| `host/native/driver.rkt` | `rally/private/host/native/driver.rkt` |
| `host/native/frame-clock.rkt` | `rally/private/host/native/frame-clock.rkt` |
| `host/native/placement.rkt` | `rally/private/host/native/placement.rkt` |
| `host/native/test-backend.rkt` | `rally/private/host/native/test-backend.rkt` |
| `host/native/turns.rkt` | `rally/private/host/native/turns.rkt` |
| `host/native/watchdog.rkt` | `rally/private/host/native/watchdog.rkt` |
| `host/notifications.rkt` | `rally/private/mechanisms/notifications.rkt` |
| `host/print-service.rkt` | `rally/private/tree/print-service.rkt` |
| `host/print.rkt` | `rally/private/windows/print.rkt` |
| `host/service.rkt` | `rally/private/tree/service.rkt` |
| `host/tray.rkt` | `rally/private/mechanisms/tray.rkt` |
| `host/win32/app-progress.rkt` | `rally/private/host/win32/app-progress.rkt` |
| `host/win32/backend.rkt` | `rally/private/host/win32/backend.rkt` |
| `host/win32/clip.rkt` | `rally/private/host/win32/clip.rkt` |
| `host/win32/com-object.rkt` | `rally/private/host/win32/com-object.rkt` |
| `host/win32/com.rkt` | `rally/private/host/win32/com.rkt` |
| `host/win32/dialogs.rkt` | `rally/private/host/win32/dialogs.rkt` |
| `host/win32/displays.rkt` | `rally/private/host/win32/displays.rkt` |
| `host/win32/drag.rkt` | `rally/private/host/win32/drag.rkt` |
| `host/win32/ffi.rkt` | `rally/private/host/win32/ffi.rkt` |
| `host/win32/global-keys.rkt` | `rally/private/host/win32/global-keys.rkt` |
| `host/win32/icon.rkt` | `rally/private/host/win32/icon.rkt` |
| `host/win32/ime.rkt` | `rally/private/host/win32/ime.rkt` |
| `host/win32/look.rkt` | `rally/private/host/win32/look.rkt` |
| `host/win32/menu.rkt` | `rally/private/host/win32/menu.rkt` |
| `host/win32/notifications.rkt` | `rally/private/host/win32/notifications.rkt` |
| `host/win32/notify-icon.rkt` | `rally/private/host/win32/notify-icon.rkt` |
| `host/win32/pointer.rkt` | `rally/private/host/win32/pointer.rkt` |
| `host/win32/popups.rkt` | `rally/private/host/win32/popups.rkt` |
| `host/win32/print.rkt` | `rally/private/host/win32/print.rkt` |
| `host/win32/service-window.rkt` | `rally/private/host/win32/service-window.rkt` |
| `host/win32/shell.rkt` | `rally/private/host/win32/shell.rkt` |
| `host/win32/surface.rkt` | `rally/private/host/win32/surface.rkt` |
| `host/win32/tray.rkt` | `rally/private/host/win32/tray.rkt` |
| `host/window.rkt` | `rally/private/windows/window.rkt` |
| `icon.rkt` | `rally/private/drawing/icon.rkt` |
| `icons/fluent.rkt` | `rally/private/drawing/icons/fluent.rkt` |
| `input.rkt` | `rally/private/mechanisms/input.rkt` |
| `inspector.rkt` | `rally/private/entry/inspector.rkt` |
| `invoker.rkt` | `rally/private/tree/invoker.rkt` |
| `item-source.rkt` | `rally/private/mechanisms/item-source.rkt` |
| `items.rkt` | `rally/private/mechanisms/items.rkt` |
| `keys.rkt` | `rally/private/tree/keys.rkt` |
| `layout.rkt` | `rally/private/mechanisms/layout.rkt` |
| `look.rkt` | `rally/private/drawing/look.rkt` |
| `material.rkt` | `rally/private/drawing/material.rkt` |
| `menu-bar.rkt` | `rally/private/mechanisms/menu-bar.rkt` |
| `motion.rkt` | `rally/private/drawing/motion.rkt` |
| `moving.rkt` | `rally/private/runtime/moving.rkt` |
| `pages.rkt` | `rally/private/windows/pages.rkt` |
| `paint.rkt` | `rally/private/drawing/paint.rkt` |
| `path.rkt` | `rally/private/drawing/path.rkt` |
| `picture.rkt` | `rally/private/drawing/picture.rkt` |
| `platform-lib.rkt` | `rally/private/base/platform-lib.rkt` |
| `print-page.rkt` | `rally/private/drawing/print-page.rkt` |
| `private/cell-look.rkt` | `rally/private/mechanisms/cell-look.rkt` |
| `private/constructor.rkt` | `rally/private/tree/constructor.rkt` |
| `private/current-backend.rkt` | `rally/private/drawing/current-backend.rkt` |
| `private/display-difference.rkt` | `rally/private/drawing/display-difference.rkt` |
| `private/display-list.rkt` | `rally/private/runtime/display-list.rkt` |
| `private/dock-geometry.rkt` | `rally/private/mechanisms/dock-geometry.rkt` |
| `private/door-wire.rkt` | `rally/private/base/door-wire.rkt` |
| `private/drawing-and-look.rkt` | `rally/private/entry/drawing-and-look.rkt` |
| `private/drawing-backend.rkt` | `rally/private/drawing/drawing-backend.rkt` |
| `private/element-author.rkt` | `rally/private/tree/element-author.rkt` |
| `private/element.rkt` | `rally/private/tree/element.rkt` |
| `private/event-struct.rkt` | `rally/private/base/event-struct.rkt` |
| `private/gone.rkt` | `rally/private/base/gone.rkt` |
| `private/inspection.rkt` | `rally/private/runtime/inspection.rkt` |
| `private/interface-thread.rkt` | `rally/private/base/interface-thread.rkt` |
| `private/kept-look.rkt` | `rally/private/runtime/kept-look.rkt` |
| `private/live-loader.rkt` | `rally/private/tree/live-loader.rkt` |
| `private/look-properties.rkt` | `rally/private/tree/look-properties.rkt` |
| `private/memory.rkt` | `rally/private/base/memory.rkt` |
| `private/metal.rkt` | `rally/private/drawing/metal.rkt` |
| `private/on-the-way.rkt` | `rally/private/drawing/on-the-way.rkt` |
| `private/one-copy.rkt` | `rally/private/base/one-copy.rkt` |
| `private/option-names.rkt` | `rally/private/base/option-names.rkt` |
| `private/overscroll.rkt` | `rally/private/paint-kit/overscroll.rkt` |
| `private/parallel-work.rkt` | `rally/private/base/parallel-work.rkt` |
| `private/paste.rkt` | `rally/private/elements/paste.rkt` |
| `private/png.rkt` | `rally/private/drawing/png.rkt` |
| `private/range.rkt` | `rally/private/base/range.rkt` |
| `private/renamed.rkt` | `rally/private/base/renamed.rkt` |
| `private/rich-text.rkt` | `rally/private/base/rich-text.rkt` |
| `private/row-scroll.rkt` | `rally/private/base/row-scroll.rkt` |
| `private/scroll-bar.rkt` | `rally/private/paint-kit/scroll-bar.rkt` |
| `private/shaped-text.rkt` | `rally/private/drawing/shaped-text.rkt` |
| `private/style-declaration.rkt` | `rally/private/drawing/style-declaration.rkt` |
| `private/style-rule.rkt` | `rally/private/drawing/style-rule.rkt` |
| `private/test-kit.rkt` | `rally/private/entry/test-kit.rkt` |
| `private/text-drag.rkt` | `rally/private/elements/text-drag.rkt` |
| `private/text-sides.rkt` | `rally/private/tree/text-sides.rkt` |
| `private/touch.rkt` | `rally/private/mechanisms/touch.rkt` |
| `private/view-editor.rkt` | `rally/private/description/view-editor.rkt` |
| `private/view-grid.rkt` | `rally/private/description/view-grid.rkt` |
| `private/view-kinds.rkt` | `rally/private/description/view-kinds.rkt` |
| `private/view-queue.rkt` | `rally/private/description/view-queue.rkt` |
| `private/view-values.rkt` | `rally/private/tree/view-values.rkt` |
| `property.rkt` | `rally/private/tree/property.rkt` |
| `reload.rkt` | `rally/private/runtime/reload.rkt` |
| `root.rkt` | `rally/private/runtime/root.rkt` |
| `semantics.rkt` | `rally/private/tree/semantics.rkt` |
| `settings.rkt` | `rally/private/tree/settings.rkt` |
| `signal.rkt` | `rally/private/tree/signal.rkt` |
| `skia/backend.rkt` | `rally/private/drawing/skia/backend.rkt` |
| `skia/gpu.rkt` | `rally/private/drawing/skia/gpu.rkt` |
| `skia/kept.rkt` | `rally/private/drawing/skia/kept.rkt` |
| `skia/library.rkt` | `rally/private/drawing/skia/library.rkt` |
| `skia/paint.rkt` | `rally/private/drawing/skia/paint.rkt` |
| `skia/text.rkt` | `rally/private/drawing/skia/text.rkt` |
| `style.rkt` | `rally/private/mechanisms/style.rkt` |
| `subscribe.rkt` | `rally/private/tree/subscribe.rkt` |
| `system-look.rkt` | `rally/private/drawing/system-look.rkt` |
| `text-decoration.rkt` | `rally/private/tree/text-decoration.rkt` |
| `text-flow.rkt` | `rally/private/mechanisms/text-flow.rkt` |
| `text-layout.rkt` | `rally/private/drawing/text-layout.rkt` |
| `text-lib.rkt` | `rally/private/base/text-lib.rkt` |
| `text-span.rkt` | `rally/private/tree/text-span.rkt` |
| `text-style.rkt` | `rally/private/drawing/text-style.rkt` |
| `text-view-state.rkt` | `rally/private/mechanisms/text-view-state.rkt` |
| `theme.rkt` | `rally/private/drawing/theme.rkt` |
| `theme/default.rkt` | `rally/private/theme/default.rkt` |
| `theme/fluent-tokens.rkt` | `rally/private/theme/fluent-tokens.rkt` |
| `tooltip.rkt` | `rally/private/mechanisms/tooltip.rkt` |
| `view.rkt` | `rally/private/runtime/view.rkt` |
| `words.rkt` | `rally/private/base/words.rkt` |
| `tests/temp.rkt` | `rally-tests/temp.rkt` |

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

The text model's names are older still: a program written on it before 0.1 was released, when it was Rackmac's, has `text` where every release has `rope`. The compiler says only that the
name is unbound. `text?` is `rope?`, `string->text` and `text->string` are `string->rope` and `rope->string`, `bytes->text` and `text->bytes` are `bytes->rope` and `rope->bytes`,
`text-length` is `rope-length`, `text-byte-length` is `rope-byte-length`, `text-ref-string` is `rope-ref-string`, and so on for the other functions of a text's characters and lines (#579).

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
