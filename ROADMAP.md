# Roadmap

The faults that were known after 0.32 are corrected, in 0.33 to 0.39, and 0.40 is one addition that Marc Jones agreed to. 0.41 has three additions: pages, tables and drawing. 0.42 makes `rally` smaller. 0.43 links what a window shows to the things it stands for, 0.44 is what programs with documents need, and 0.47 goes on with both. 0.48 steps back through what a program did, and corrects four faults. 0.49 says whose code was at fault in an error. 0.50 runs extensions that nobody vouches for. 0.51 is easier to learn. 0.52 is corrected after real screen readers, and lets a packaged program open links and sign a person in. 0.53 has a language for windows. 0.54 keeps large data smooth and starts programs sooner. 0.55 has a new look and more themes. 0.56 shows web pages in a window of their own. 0.57 makes packaged programs smaller and sooner, and has a table that sorts and is edited. 0.58 changes long lists faster. 0.59 has the shortcuts of Emacs for who wants them. 0.60 corrects slowdowns of the versions before it. 0.62 has names that stay, and commands that say why they are off. 0.63 recognizes names in what is typed. 0.64 has each command declared once. 0.65 types without pauses. 0.66 corrects what screen readers hear, who gets the keyboard, and larger text, and 0.67 corrects one of those corrections. 0.68 is faster in long texts with lists or a screen reader, and takes less memory at rest. Marc chose the order after 0.52 on 2026-12-29, from a review of what belongs in a toolkit.
No release has a date. Rally is a beta and no 1.0 is planned, so a release can
break a program written for the one before; [docs/MIGRATION.md](docs/MIGRATION.md) says what changes. What is released
is in [CHANGELOG.md](CHANGELOG.md).

Each release is a [milestone](https://github.com/marctjones/rally/milestones) of the same name, which holds its issues.
The numbers only go on with the count. Releases that are ready at the same time go out as one, under the last one's number.

## The rules behind the order

1. **One kind of change in a release.** Fixes, speed, moved code, a new feature: each ships apart, so a fault found
   afterwards has one likely cause.
2. **A release is small enough to finish soon:** about a dozen issues, and one large piece of work at most.
3. **Tests before moves, moves before the features that need them.**
4. **Each public name breaks once.** The paths change once, in 0.14. The invoker changes once, for both of its features.
5. **What two releases read is built before the first of them.**

## After 0.81

A release gets its number when it is next. One that is ready does not wait for one that is not.

What is left are the issues of the milestone [Rally: later](https://github.com/marctjones/rally/milestone/26), and what people who use Rally report.

A new idea has to pass the test in [docs/DESIGN.md](docs/DESIGN.md), "What belongs in it". Nothing is added to sandboxed extensions, more themes, and the language in Rhombus's notation; their faults are corrected. Small controls and diagrams are open again: a toolkit does not leave a capability out because few would use it (Marc, 2026-12-31).

Beside the releases, without a number yet:

- **A small trial of a designer** in the manner of Visual Basic (#657): a list of every control with its properties and events, a design mode in which a click selects, and the way from a control to its code. The
  designer itself is an application and no part of Rally. Marc decides after the trial.

## The redesign (after 0.82)

A review of 0.81 against the leading toolkits (2026-12-31) found Rally's engine sound, one idea written several times above it, inner loops slower than the design needs, and work on the systems that stops half way. Marc asked the same day for all of its changes, with no regard to programs written for earlier releases. The final forms are in [docs/DESIGN.md](docs/DESIGN.md), section 14; each release below builds towards them and rewrites the sections it changes.

There are 31 releases and 252 issues. Each issue says the fault or the goal, the new design, the files, how to know it is done, the measurement where speed is the point, and which model suits it (labels `model:fable`, `model:opus`, `model:sonnet`). A release keeps to one kind of change. The letters are lanes, not numbers: a release gets its number when it goes out.

**What is under way stays.** 0.82 goes out as it is. Graphics card drawing on Windows and Linux is finished as it is being built, with the making of the surface and the presenting kept in the Rust library. The second release of Skia's drawing (letter shapes by language, font settings, spacing, whole words in Japanese, Chinese and Thai) builds its native side before P1 and leaves the names to T1, T5 and P12. The PDF viewer comes after A6, so that it is written once in the new names. Hosts for phones are experimental, stand beside this order and hold no release.

**Three decisions that had two good forms are settled** (Marc, 2026-12-31): views are built with signals and two list forms; the hosts stay in Racket, with bindings written and checked by machine; and Rackmac adopts Rally's framework once it is finished.

**Racket's own faults.** Rally builds no new way round a fault of Racket's unless the fault hurts people who use Rally now. Such work carries the label `waits-for-racket` and is not done until Racket answers.

Three lanes run side by side. Within a lane the order is fixed, and a release that is ready does not wait for another lane.

### The core and the names

- **A1** [core faults](https://github.com/marctjones/rally/milestone/110) (14 issues). Depends on nothing. The promise of stable names is suspended here.
- **A2** [measures and tests the redesign is held to](https://github.com/marctjones/rally/milestone/111) (9 issues). After A1. No change in behaviour: the figures and tests the rest is held to, and code moved to its final folders.
- **A3** [properties in slots](https://github.com/marctjones/rally/milestone/112) (9 issues). After A2.
- **A4** [signals and structure](https://github.com/marctjones/rally/milestone/113) (7 issues). After A3.
- **A5** [layout cost](https://github.com/marctjones/rally/milestone/114) (5 issues). After A3.
- **A6** [one vocabulary and two list forms](https://github.com/marctjones/rally/milestone/115) (11 issues). After A4.
- **A7** [one command](https://github.com/marctjones/rally/milestone/116) (9 issues). After A6.
- **A8** [one history](https://github.com/marctjones/rally/milestone/117) (5 issues). After A7.
- **A9** [records and the selection](https://github.com/marctjones/rally/milestone/118) (5 issues). After A7.
- **A10** [one collection and the table](https://github.com/marctjones/rally/milestone/119) (8 issues). After A6 and A5.
- **A11** [modules, packages and the documents](https://github.com/marctjones/rally/milestone/120) (10 issues). After A7 to A10. The promise of stable names is made again here.
- **A12** [Rackmac on the framework](https://github.com/marctjones/rally/milestone/121) (6 issues). After A11. Its first issue, public names for what Rackmac takes from `rally/private`, does not wait.

### Text

- **T1** [text geometry from Skia, a caret layer, words from ICU](https://github.com/marctjones/rally/milestone/122) (5 issues). After A1. Its native side comes with the second release of Skia's drawing.
- **T2** [input methods that read the document](https://github.com/marctjones/rally/milestone/123) (8 issues). After T1. Needs real input methods on each system, on GitHub's machines and by a person.
- **T3** [the kept layout tree and one selection](https://github.com/marctjones/rally/milestone/124) (6 issues). After T1 and A3.
- **T4** [the text view in three parts and one fragmenter](https://github.com/marctjones/rally/milestone/125) (6 issues). After T3.
- **T5** [text extras: typography, syntax, markers, spelling, commands](https://github.com/marctjones/rally/milestone/126) (14 issues). After T3.

### Drawing and the systems

- **P1** [painting made plain](https://github.com/marctjones/rally/milestone/127) (8 issues). After graphics card drawing. No further drawing operation is added before its new format for a frame, so each is added once.
- **P2** [the layer tree, composed off the interface thread](https://github.com/marctjones/rally/milestone/128) (8 issues). After P1; easier after A3.
- **P3** [accessibility says more, through one bridge](https://github.com/marctjones/rally/milestone/129) (9 issues). After A1.
- **P4** [input goes down and then up, with complete events](https://github.com/marctjones/rally/milestone/130) (8 issues). After A4.
- **P5** [layout words](https://github.com/marctjones/rally/milestone/131) (7 issues). After A5.
- **P6** [the hosts' bindings checked by machine, the loop, and Linux on GTK](https://github.com/marctjones/rally/milestone/132) (11 issues). Its check of the bindings and the end of polling wait for nothing; the texture for GTK after graphics card drawing.
- **P7** [Windows in Racket: generated bindings, a swap chain, and what the host owes](https://github.com/marctjones/rally/milestone/133) (5 issues). After P6; beside P8.
- **P8** [macOS in Racket: generated bindings, the run loop's turns, and the checks left](https://github.com/marctjones/rally/milestone/134) (5 issues). After P6; beside P7.
- **P9** [windows, popups and system views](https://github.com/marctjones/rally/milestone/135) (10 issues). Menus on macOS at once; the rest after P6's Linux issues.
- **P10** [controls built from shared parts, overlays, fields and tiers](https://github.com/marctjones/rally/milestone/136) (14 issues). After A6 and P5.
- **P11** [tokens, variants and motion](https://github.com/marctjones/rally/milestone/137) (9 issues). After A3; its animation value after A4.
- **P12** [drawing completed, and the rest of Skia](https://github.com/marctjones/rally/milestone/138) (9 issues). After P1.
- **P13** [gestures as recogniser values that compete in an arena](https://github.com/marctjones/rally/milestone/139) (5 issues). After P4.
- **P14** [shipping a program: signing, notarising, updating, toasts](https://github.com/marctjones/rally/milestone/140) (7 issues). At any time.

**What a person notices first:** A1 corrects ten faults of the core rules. A3 to A5 make layout several times cheaper. T1 to T3 end the cost of a typed letter that the releases on typing tuned around. T2 and P3 are what people who write Chinese or Japanese, or who use a screen reader, cannot work around.

## 0.12: dependable (released)

Saved work survives a power cut, known faults are gone, and the tests can be trusted. [CHANGELOG.md](CHANGELOG.md) has it all.

## 0.13: faster and lighter (released)

Long keyed lists change fast, a program starts sooner, and a window at rest takes less memory.

## 0.14: new paths (released)

Rally is one package of real collections, with what is not public in `rally/private/`.

## 0.15: code moved inside (released)

No change in behaviour, shown by a comparison of old and new code (#454):

- `root.rkt` in modules behind the same facade (#456)
- the paint kit, the primitives and the controls as three layers (#457)
- one headless host over the real driver, and the driver's loop apart from its windows (#458)
- a state struct each for the list and the grid (#459)

## 0.16: views from code you did not write (released)

Against mistakes in such code, not against attackers; those are 0.19's.

- The invoker is told whose code it calls (#461), and a call that hangs can be ended (#412).
- A view from other code cannot reach the rest of its window (#411).
- Undo: two people's edits come back exactly, text properties too (#426), and long undo steps stay quick (#427).

## 0.17: an accessibility tree and a door that are cheap to read (released)

- The accessibility tree is updated in parts (#399), and there is one closed list of roles, states and actions (#462).
- The door's operations are a table, with events for a client that asks (#463).
- Developer tools are in a module of their own, `rally/dev` (#464).

## 0.18: four fixes (released)

- A line of more than 32,767 letters no longer ends the program (#504).
- A text view that has nowhere to scroll leaves the wheel to what is around it (#505).
- `raco make` of a program compiles Rally's drawing code too, so it is not compiled again at every start (#506).
- `set-property!` refuses a value that the property's contract does not accept (#507).

## 0.19: a sandbox (released)

1. **Before the review** (#465): the AccessKit library's safety shell, contracts on the text modules, an inventory of
   foreign calls, one event queue for the three hosts.
2. A child process in the system's sandbox, which cannot reach files, the network or the program's door beyond what it
   was given (#414).
3. A review of the foreign calls and the Rust libraries, and size limits for text and files (#440), and a security review
   of the sandbox.

## 0.20: text layout that remembers (released in 0.21)

Structure only, and only what pages need. The rest of the rework is 0.24.

1. **Tests first:** an edit gives the same layout as starting afresh.
2. **A persistent index of blocks and their heights** (#467).
3. **The text view split,** so that painting and hit testing work on placed lines (#468).

## 0.21: documents in pages (released)

A text view shows its document on sheets of paper, edited there, with page breaks, headers and footers, and prints the same pages (#436).
Footnotes, headers edited in their place, and sections with paper of their own are not in it; they are in no release yet.

## 0.22: a prompt, Claude's tools, and scripting in packaged applications (released in 0.25)

1. A prompt inside a running program for its developer, under live reload, and tools for Claude Code over the door; for
   packaged applications, a door that their users can open, and Claude's server connecting to it (#441).
2. A scripting prompt for the users of packaged applications, with the commands their author chose, in a small language of
   its own (#443).

## 0.23: smaller parts that programs built themselves (released in 0.25)

1. **The structure under them** (#466).
2. A general picker, of which the command palette is one use (#416).
3. A whole window read as one ordered text, with each control's range, and without passwords (#446).
4. Pictures from outside decoded in a process of their own, in 0.19's sandbox (#445).
5. Copying the selected rows of a list or grid (#409).
6. What a grid and an editor in a view described as data leave out (#434).

## 0.24: one editing core and one row viewport (released in 0.25)

Structure only: the part of the text and list rework that pages did not need.

- **One editing core** for the text field and the text view (#469).
- **One row viewport** under list and grid (#470).
- **A table index kept through changes** (#439).

## 0.25: what the new text layout allows (released)

- Numbered lists, and tables in a text read from the right (#435).
- For one paragraph: line spacing, borders and tab stops, and indents that follow the zoom (#477).
- Frozen columns in a grid (#478).

## 0.26: known faults (released in 0.28)

Faults only, nothing visibly new:

- A pasted script that was refused runs without a question when the history brings it back, and two smaller gaps of the
  scripting prompt (#525).
- A canvas with `#:on-pointer` never opens its context menu (#486).
- On macOS, spelling checked without a language misses plain mistakes (#528).
- A context menu over a part marked `door-read-only` is not read only, with two smaller gaps (#526).
- A scroll area smaller than its scroll bar raises in layout (#499).
- On the headless host, `open-file`, `open-url`, `reveal!` and `trash!` raise when no stand-in is set (#487).
- `bytes->rope` fails with an internal error when the first byte continues a character (#538).
- A new Windows window can reach below the screen (#509).
- A packaged program on the windowless host shows a box when its start fails, and waits (#539).
- Limits on connections to a program's door (#545).

## 0.27: the look and accessibility on each system (released in 0.28)

1. **The structure under it** (#471, #44): remaining theme metrics, what a host can do stated as capabilities, one
   accessibility mapping policy for the Mac's bridge and AccessKit, and one composition state in the editing core.
2. The Mac's focus ring and control sizes (#437), and what is left of the design review of 0.10 (#438).
3. What screen readers are not told: that several rows can be chosen (#299), a column's sort direction (#287), a table's
   attributes on macOS (#108), closing a tab (#158).

## 0.28: grid cells (released)

Two additions to what a grid's cell can show: text that does not wrap runs over empty neighbours (#485), and a cell's
style can give it borders (#484).

## 0.29: corrections to 0.28 (released)

- What 0.28 left wrong in the known faults (#525, #526, #528, #545), the look and accessibility (#437, #438, #299, #108) and
  grid cells (#484, #485, #512).
- Additions that were on `develop` by then: columns in a tree (#587), more styles from a text view's menu (#551), fonts from
  files and a font picker (#522, #588), page setup and page breaks (#561), a time picker (#589), a dock side made by a drop
  (#160), an overview beside a text (#549), and paths and turning in a canvas (#491).

## 0.30: speed and memory (released)

- A small window on Linux takes 202 MB, where it was 346: what loads late no longer brings Rally's compile-time part, GTK
  draws without OpenGL (#612), and contracts check a program's calls but not Rally's own (#490). Drawing takes 29% less
  processor time.
- A key in a text with very many decorations (#530), and long tables (#529).
- Reading a property (#483) was measured: 3 to 10% of a frame, and two faster ways changed no page, so it stays as it is.

## 0.31: code moved inside (released)

Structure only: modules and functions split, no public name changed, behaviour
the same, shown by a comparison of old and new code (#454). These issues are on the milestone
[Rally 0.31: code moved inside](https://github.com/marctjones/rally/milestone/52).

- Split `tree/element.rkt` into modules behind the same require (#599).
- Split `mechanisms/text-flow.rkt`: layout, tables, caret, and drawing (#600).
- Split `tree-rows` in `mechanisms/item-source.rkt` (#601).
- Split `host/gtk/backend.rkt` the way the other GTK host files are already split (#602).
- Split `rally-text/html.rkt` into a writer and a reader (#603).
- Split `rally-text/rtf.rkt` into a writer and a reader (#604).
- Split `arguments-of` in `description/description-view.rkt` by kind of view (#605).
- Split `default-control-themes` in `theme/default.rkt` (#606).
- Split `hear-pointer!` in `host/gtk/pointer.rkt` (#607).
- Split `root->text` in `runtime/root-text.rkt` (#608).
- Split what remains in `host/cocoa/backend.rkt` (#609).
- Move the foreign calls of `rally/platform/search.rkt` and `rally/platform/disk.rkt` into `rally/platform/private/` (#543).

## 0.32: corrections, and pages for word processing (released)

What [Rackmac](https://github.com/marctjones/rackmac) found and asked for, in one release. The issues are on the milestone
[Rally 0.32](https://github.com/marctjones/rally/milestone/54).

- Faults: a key or a paste that failed after a change near the top of a text on pages (#616), the caret beside a table (#619), screenshots
  pasted at twice their size (#614), and long pastes into a grid's cell (#618). A key in 200 pages (#617) was measured, and takes no longer than before 0.25.
- Pages: a page break inside a paragraph (#611), a table's own lines and margins (#532), the larger of two spaces between paragraphs (#531),
  sheets for a text made for 96 pixels to the inch (#524); and of #521 a table's heading rows again on each page, headers in parts, and a zoom.
- Long tables inside another text are drawn only where they are in sight (#615).
- Not in it: sections with paper of their own (#621), and headers edited in place (#622).

## 0.33: lost settings and wrong results (released)

Faults that lose something a person made, or show or print something wrong. The native libraries stayed the same.

- A settings file that cannot be read is replaced at the next change, and every other setting in it is lost (#489).
- `paginate-text` prints the view's scroll bar on each page (#610).
- A selection whose text is replaced becomes a caret (#516).
- A grid takes Alt with an arrow key, so a program never gets it (#502).
- A console that is made smaller stops following its output (#565).
- A reply of a door has no limit of size (#562).
- A wrong argument is reported under another function's name (#404).

## 0.34: what a program ships with (released)

Things that a program made with Rally carries, or that its author reads, and that were missing or wrong. The issues are on the milestone
[Rally 0.34](https://github.com/marctjones/rally/milestone/56). The native libraries stayed the same.

- A packaged program carries the licence texts of Rally, Racket and everything linked into the native libraries (#508).
- A packaged program has a door only when its description says so, as for a scripting prompt (#527).
- `surface.rkt rewrite` keeps the names of an `only-in`, and drops no require (#501).
- The manuals show Rally's version (#578), the migration guide names the rope names (#579), and documents point only to what is there (#542).

## 0.36: text and drawing in the native library, and faults of one system (released)

The first half was to be 0.35. Both were ready together, so there is no version 0.35.

Everything here changes `native/rally-skia`, so it shares one new set, 14. The issues are on the milestone [Rally 0.35](https://github.com/marctjones/rally/milestone/57).

- A rectangle clip inside a turned drawing is turned with it (#624), and a line that begins with a tab keeps to its width (#533).
- Signs such as ♦ and ☎ are drawn as text, in the text's colour, unless U+FE0F follows (#534).
- A line of many trailing spaces takes linear time (#510), and Skia's font manager is made once (#488).
- The notices of Skia are those of the Skia that each system ships (#574).

The second half is on the milestone [Rally 0.36](https://github.com/marctjones/rally/milestone/58).

- **Windows:** the application's name over a question (#585), progress on a window that opens later (#569), and printing that does not hold the window still (#559).
- **macOS:** a file opened with a second copy of an application (#580), the print dialog under `RALLY_HIDDEN` (#560), and a keychain of the test's own (#114).
- **Linux:** a tray icon that follows the desktop's look (#568), and the locale of the process left alone (#95).
- **All three:** an ending for a saved file (#620), a title bar that follows the window's theme (#575), and pages laid out again for other paper (#558).

## 0.37: smaller faults in controls (released)

The issues are on the milestone [Rally 0.37](https://github.com/marctjones/rally/milestone/59). The native libraries stayed the same.

- A drag held at the edge of a grid's cell editor scrolls its text (#548).
- macOS is told every selection of a text view (#563). On Windows and Linux that waits for AccessKit, which takes one.
- A context menu that a key opened underlines letters (#555), targets are large enough for a finger under `'touch` (#554), and the box of a divider's focus ring has a width (#576).
- A text that ends with a table can be shown without the blank line below it (#583).
- What the inspector counts is one window's own (#490).
- Tests for the parts that a theme may draw and that had none (#556).

## 0.38: workers on Windows, long documents to print, and tall menus on Linux (released)

Three faults that Rackmac met, and one of a demo. The issues are on the milestone [Rally 0.38](https://github.com/marctjones/rally/milestone/60). The native libraries stayed the same.

- On Windows, what a worker started ends with the worker (#626).
- The pages of a long document are made while the window goes on (#630).
- On Linux a menu higher than the room beside its title opens (#631).
- Fixed columns leave a list's names room (#632).

## 0.39: the exit code of a worker on Windows (released)

One fault that 0.38 brought. The issue is on the milestone [Rally 0.39](https://github.com/marctjones/rally/milestone/61). The native libraries stayed the same.

- On Windows a worker that ended well is no longer now and then reported with exit code 1 (#633).

## 0.40: which pastes an element takes (released)

Rackmac asked for it, for its extensions. The issue is on the milestone [Rally 0.40](https://github.com/marctjones/rally/milestone/62). The native libraries stayed the same.

- A program that shows views made by other code decides which pastes an element takes, and is told whether the person asked for each (#634).

## 0.41: pages, tables and drawing (released)

Three additions, chosen by Marc on 2026-12-29, in one release with a new set of native libraries, 15. The issues are on the milestone [Rally 0.41](https://github.com/marctjones/rally/milestone/70).

- **Pages that differ:** sections with paper, headers and page numbers of their own (#621), and a high header moves only its own page (#629).
- **Tables:** in a grid an indent, and `###` in place of a number that does not fit (#515), a mark in a cell (#500), a double line (#623), and copying with looks, borders and merged cells (#540); and row heights, alignment, margins and more kinds of line for tables in a text (#628).
- **Drawing and text:** line ends, joins and dashes (#491), struck, raised and lowered text (#492), and an underline with a colour of its own (#519).

## 0.42: narrower modules, and what goes (released)

`rally` had 701 names, and has 369. It breaks programs once: most of them add a module to a `require`, and a tool does that for them. The native libraries are new, set 16. The issues are on the
milestone [Rally 0.42](https://github.com/marctjones/rally/milestone/63).

- The grid, the dock, documents, printing, forms, the clipboard and drags, services of the system, and views from other code have public modules of their own, and left `rally` (#472).
- What went: the overview beside a text, the link and heading entries in the menu of a styled text, eight names that check or show how Rally stores a text, and four controls of `rally-kit` that are examples in the gallery now (#635).
- What changed: a time picker asks for the hour as the person writes it, a page break is a property of the element that starts the page, and the guide for people who come from `racket/gui` is put right (#636, #637, #638).
- Three faults: an element made from `inputs` belongs to the owner that made them, and not to whoever shows it (#645); a program can say that a saved name,
  such as `Makefile`, is right without an ending (#646); and the licence texts that a packaged program carries include the sandbox's under its own name (#648).
- A window in use takes less memory, 562 to 365 MB on Linux after 250 screens of a grid, and on Linux GTK loads no OpenGL (#651).

## 0.43: point at the real thing (released)

The name of something a program works on is linked to it wherever it shows: in a grid, a list, a text or a drawing. It adds and breaks nothing, and the native libraries are those of 0.42. The issues are on the
milestone [Rally 0.43](https://github.com/marctjones/rally/milestone/71).

- A right-click offers what can be done with a thing, a command can ask for one by lighting up every one in sight, and it can be dragged and copied as itself. The module is `rally/objects` (#647).
- A command is declared once, and is in the menu, on its key, on a click, in the palette and on the things it works on (#653).
- Where a command asks for one thing, a person may point at another that leads to it (#654).
- A line says what a click or a key will do on what is under the pointer, and a screen reader hears the same (#655).

## 0.44: what programs with documents need (released)

Three releases of the plan, built at the same time and shipped as one. It breaks nothing, and the native libraries are new, set 17. The issues are on the
milestone [Rally 0.44](https://github.com/marctjones/rally/milestone/64).

- **The foot of a page and texts in its margin:** room kept at the foot of a page for something tied to a line on it (#520), and a text in the margin edited in its place (#622). What a footnote is, and which header belongs to which section, is the program's.
- **Small gaps:** a text view as high as its text (#582), size, weight and slant in the font picker (#588), a completion that runs something (#625), spelling checked without suggestions (#518), a door that notices when a client has gone and tools for a model without `act` (#650), and hooks that programs worked around (#581, #571, #584, #566, #586, #517, #482).
- **Office work, mostly on Windows and Linux:** printing with real text on Windows (#557), files that another program only promises (#577), notifications from inside a Flatpak (#570), and on every system the pointer hidden and the display kept awake (#493, #494).

## 0.47: pictures beside text, forms, diagrams, looking inside (released)

Three releases of the plan, 0.45 to 0.47, built at the same time and shipped as one. It breaks almost nothing, and the native libraries are those of 0.44. The issues are on the
milestone [Rally 0.47](https://github.com/marctjones/rally/milestone/68).

- **Pictures and boxes beside text**, that a text goes round, stops at, or runs over or under, on the screen and in print (#537).
- **A program's own drawing in a grid's cell** (#639), and **a list shown as tiles** (#640).
- **Forms and dialogs from one declaration** of a record, and a dialog that asks for what a command still needs (#595).
- **Diagrams:** linked things laid out as a graph, with parts that a person can move (#642).
- **A running program that its developer can look into and script:** a value shown as a tree (#594), the prompt in a window (#474), and errors that a person can recover from (#656).
- **A program's own requests at its door, and its own tools for a model** (#649). A client can be let in to ask the person without a right to act.

## 0.48: stepping back, and four corrections (released)

It breaks almost nothing, and the native libraries are new, set 18. The issues are on the milestone [Rally 0.48](https://github.com/marctjones/rally/milestone/72).

- **Stepping back** through what a program did, and seeing why each part changed. A live code change can be undone like an edit (#643).
- **Corrected:** a worker's memory limit on Linux without systemd (#660), printing that held every page's pictures (#661), a caret one pixel off (#662), and a table left of the text that was cut off (#663).

## 0.50: extensions that nobody vouches for (released)

It breaks nothing, and the native libraries are those of 0.48. The issues are on the milestone [Rally 0.50](https://github.com/marctjones/rally/milestone/74).

- **Extensions in programs of their own**, in the system's sandbox. They show views as data, add commands to the menus of linked things, and ask for what the program offers (#503).
- **They also run from an application made by `raco rally-bundle`**, which then carries a small Racket for them (#668).

## 0.51: easier to learn (released)

It breaks almost nothing, and the native libraries are those of 0.48. The issue is on the milestone [Rally 0.51](https://github.com/marctjones/rally/milestone/77).

- **Three programs built from the manual alone**, by AI assistants that had never seen Rally's sources. What tripped them in the manual and in messages is corrected (#674).
- **`raco rally-new`** makes the folder of a new program that works, with a test.

## 0.52: heard by screen readers, opened by links (released)

It breaks almost nothing. The native libraries are new, set 19. The issues are on the milestone [Rally 0.52](https://github.com/marctjones/rally/milestone/76).

- **VoiceOver, NVDA and Orca have read Rally's windows** on GitHub's machines, and what they got wrong is corrected (#13). Tables and styled text go to LibreOffice and back (#433).
- **A packaged program has links of its own** (#641), signs a person in through their own browser (#672), and starts on Windows without Microsoft's runtime installed (#398).
- **A question can be taken back** once it is open (#669), and a request at a door can need more than its kind (#670).

## 0.53: a language for windows (released)

It breaks almost nothing, and the native libraries are those of 0.52. The issue is on the milestone [Rally 0.53](https://github.com/marctjones/rally/milestone/81).

- **`#lang rally`** describes a window as a function of what the program keeps, and shows many mistakes before the program runs (#597).
- **`#lang rally/rhombus`** is the same in Rhombus's notation, for who installs Rhombus.

## 0.54: large data stays smooth (released)

It breaks almost nothing, and the native libraries are those of 0.52. The issues are on the milestone [Rally 0.54](https://github.com/marctjones/rally/milestone/79).

- **Large texts, tables, trees and diagrams answer sooner** (#677, #644, #449, #665), and large pictures and files leave less in memory (#675, #676).
- **A crash is corrected** when items are moved in a long list (#680).
- **Programs start sooner** (#681).
- **Six icons** for the toolbar of a text editor.

## 0.55: a new look and more themes (released)

Every program looks different, and little else can break. The native libraries are those of 0.52. The issues are on the milestone [Rally 0.55](https://github.com/marctjones/rally/milestone/83).

- **A default look of Rally's own**, which Marc chose from pictures, and **six more themes**; a theme of one's own is a few colours (#684).
- **Screen readers** hear a table in a text, what is wrong with a field that was just left, and on macOS a progress bar (#679).
- **What was typed stays** in a text view when its code is loaded again (#659).

## 0.56: a web page in a window of its own (released)

It breaks almost nothing. The native libraries are new, set 20. The issues are on the milestone [Rally 0.56](https://github.com/marctjones/rally/milestone/84).

- **A web page in a window of its own**, shown by the system's own web view in a process of its own, with no way into the program (#673).
- **What SVG pictures need of the drawing layer:** the evenodd rule, gradients between any points, ovals with a focus, and masks (#658).
- **Pages side by side** in a text view, and an edit that no longer moves a view inside a row higher than a page (#521).

## In no release

- **Measured, and left out for now:** the graphics memory of windows nobody can see (#430), not waiting for the GPU after each frame (#432).
- **Not planned:** freezing all of the public names (#388; 130 of them are stable since 0.62, #699), a listing in Racket's package catalog (#389).
- **Not Rally's:** editing Racket code (#593) and showing what Check Syntax says (#592) belong to an editor; Rally has the marks, completions and overlays that one needs.
- **Will not be made:** live reloading as a library for code with no view (#417), a public name for the key of a decoration source (#535), Scribble documents in a window (#596), and lists, grids and texts that spring back at their ends (#552).
- **Waits for a program that needs it:** shortcuts of two keys in a row (#573), and a style for each level of heading (#572).
- **Waits:** several fingers and pens, for which devices are needed (#553, #383); several selections for screen readers on Windows and Linux (#563); colour codes in the console (#564); icons in Linux tray menus (#567); a view of the system, such as a web page, inside a Rally window (#550).
- **Needs a person or a real machine:** 0.11's new parts seen on Windows 11 and with Microsoft Word (#433), and whether what a screen reader says is pleasant to work with.
- **Left as they are for now:** a view lost when its author lets go of a place channel, which nobody has reproduced (#422), and slow work on threads that wait for a correction in Racket (#396).
- Everything else that is open is in the milestone [Rally: later](https://github.com/marctjones/rally/milestone/26),
  without an order.

## 0.57: smaller packaged programs, and a table of records (released)

The issues are on the milestones [78](https://github.com/marctjones/rally/milestone/78) and [82](https://github.com/marctjones/rally/milestone/82).

- **An application's modules are files beside it**, read when they are needed (#652). Packing everything into one file was tried and does not hold.
- **macOS: a window that nobody can see** lets go of a copy of its pixels (#430).
- **A table of records that a person sorts and edits** (#678).

## 0.58: faster lists (released)

The issues are on the milestone [85](https://github.com/marctjones/rally/milestone/85).

- **A change in one row of a scrolled list** lays out and paints that row, and no other (#686).
- **Boxes on half a pixel** keep their width (#688), and what is drawn in a box too narrow for it stays inside.
- Looked at and left: the filter of a large table. Its time is the program's own comparison of texts.

## 0.59: key profiles (released)

The issues are on the milestone [86](https://github.com/marctjones/rally/milestone/86).

One switch gives a whole program the shortcuts of Emacs in place of the system's, and a shortcut can be keys pressed in sequence, such as Ctrl-X Ctrl-S. The system's stay the default (#691, #573). On macOS a frame no longer waits for the graphics card (#432).

## 0.60: slowdowns corrected (released)

The issues are on the milestone [88](https://github.com/marctjones/rally/milestone/88).

- **A key in a cell of a long table** no longer reads the whole table (#694).
- **Many rows of a scrolled list that change at once** take as long as before 0.58 (#704).
- **A rare crash on Linux**, while a window's frame is copied (#696).
- **On macOS no library is taken from the folder a program is started in.** The changelog says who has to do what.
- A test of what a scrolled grid paints (#695).

## 0.62: stable names, and why a command is off (released)

The issues are on the milestones [91](https://github.com/marctjones/rally/milestone/91) and [89](https://github.com/marctjones/rally/milestone/89). The two were ready together and went out as one.

- **130 names are stable**: a program that uses only these keeps working with later versions (#699).
- **A command that is off can say why**, in the program's words, and offer the step that would allow it (#697).

## 0.63: text that recognizes things (released)

The issue is on the milestone [90](https://github.com/marctjones/rally/milestone/90).

- **A name that is typed becomes the thing** it stands for, when the program says what to recognize (#698).

## 0.64: commands declared once (released)

The issues are on the milestone [92](https://github.com/marctjones/rally/milestone/92).

- **One declaration of a command** for menus, buttons, linked things, scripts and the door, and **kinds of things**: a name, a test, a label, and the way to a key and back (#706).
- **Who asked for a change** is known: the person, a script or a client at the door (#700).

## 0.65: smoother typing (released)

The issues are on the milestone [93](https://github.com/marctjones/rally/milestone/93).

- **No pause in the middle of a word** while Racket cleans up memory (#712), and on Linux **only the part of a window that changed is drawn again** (#709).
- Less work for each letter in a long table on pages (#711).

## 0.66: accessibility, keyboard and text size (released)

The issues are on the milestone [94](https://github.com/marctjones/rally/milestone/94).

- **What a screen reader hears**: headings and list items of a text, the words of a table's cell, a control's new name, and an empty list (#716, #717, #718).
- **The keyboard** goes to another window on macOS when one closes (#723), and **larger text** makes icons, marks, tabs and the menu bar larger (#719).
- Three faults: dragging inside a split pane (#722), a colour that the default theme lacked (#720), and an error of a replaced text (#715).

## 0.67: the marker that is shown (released)

- **A list's item is read with the number or bullet that stands before it**, also where that is the program's (#727).

## 0.68: long texts with lists, and memory at rest (released)

- **A letter costs less** in a text with many list items (#710), and on Linux with assistive technology switched on (#725).
- **A program at rest takes less memory**, on macOS most of all (#702).

## 0.69: undo for a program's data (released)

- **`rally/work`**: a program's own value with the steps that led to it, who made each, and Undo for any one of them (#730). The steps go into the program's file only when the program asks for it.
- **Earlier copies of a file**, for a program that saves by itself.

## 0.70: no freezes while typing (released)

- **A letter does not wait for Racket's full collection** (#733): not when somebody types at once and without a pause, and hardly ever when they go on after one.

## 0.71: an application from its parts (released)

- **`rally/app`**: one function that joins a program's data with undo, its files, its commands and its view, and hands every part back (#734). No class to start from, and no layout.
- **A menu bar for each window**, so that Save and Undo are those of the window they are chosen in.

## 0.72: no freeze after opening something large (released)

- **A letter typed soon after a very long document was opened** does not wait while what the opening left is collected (#745).
- **That memory goes back** a second after the program rests, unless somebody has typed since.

## 0.73: resizing and scrolling keep up with the hand (released)

- **Resizing a large window** in about a third of the time or less (#746), and its first frame sooner.
- **Scrolling a large table** in a half to two thirds of the time (#747). A jump through one, where every cell is new, is left for later (#748).

## 0.74: a narrower door, and two optional packages (released)

- **A door gives the requests that a program declares** (#736). Its windows can be read, or used, only where the program turns that on.
- **The web page window and the text search** bring their libraries as packages that a program adds when it wants them (#737).
- **A letter in a long formatted text** shows sooner: only what changed is laid out again (#735, its first part).
- **A step that changes thousands of things** is joined and taken back at once (#744), and three larger samples after old ideas join the demos (#738).
- **What belongs in Rally**, and what is finished, is written down in [docs/DESIGN.md](docs/DESIGN.md).

## 0.75: jumps through a table, and changes made later (released)

- **A jump through a large table** takes half the time of a frame or less, with new native libraries (#748).
- **With assistive technology switched on**, a letter is drawn first and told right after (#735, its second part, and #729).
- **Changes made later** by a timer, a thread or a window's events reach everybody who listens (#750), and count as the person's (#751).

## 0.76: whole applications in the Rally language (released)

- **Undo, files, recovery and commands in `#lang rally`** (#683): `kept`, `command` and `step`. What was left over is in #752.
- **The three samples after old ideas** are written in it, with the same tests, and Fieldbook and Cardstock have rules, a week's plan and questions with blanks (#738).
- **Showing many new controls at once** is faster in every program (#683).
- **A recognizer takes a kind** (#714), and **Enter in a text with thousands of list items** is faster (#728).

## 0.77: what was done, done again (released)

- **A script of what was done** (#741): steps that a person picks afterwards become a command that does them again, as one step. What an assistant proposes is the same thing.
- **Fieldbook has both** (#741). What was left over is in #755.

## 0.78: clear small pictures, and several cores (released)

- **A large picture shown small is clear, and a very large window is repainted on several cores** (#759).
- **The language says where a mistake is**, and refuses state that is read once by a definition of several names (#756).

## 0.79: three corrections in how Skia is used (released)

- **Chinese and Japanese text scrolls without stopping** (#760).
- **A photograph shows the colours that its file means** (#761).
- **A word divided at a soft hyphen has a hyphen there** (#762).

## 0.80: drawing into the window's own memory (released)

- **A window on Linux is redrawn in about half the time, and is held once in memory**, on Windows too (#765).

## 0.81: accessible PDFs (released)

- **A PDF says what is on its pages**: headings, which are its bookmarks too, paragraphs, lists, tables, notes, links and what pictures show, with a language, an author and dates (#766).
- **A photograph is in a PDF as its own file** (#763), and a program hears when a page of one fails (#769).
