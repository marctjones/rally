# Roadmap

What comes next is faults: 0.33 to 0.37, the serious ones first. The new features after them are proposals, and Marc Jones chooses among them.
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

| Release | What it brings | Breaks programs |
|---|---|---|
| [0.33](https://github.com/marctjones/rally/milestone/55) | Lost settings, and results that are wrong | Nothing |
| [0.34](https://github.com/marctjones/rally/milestone/56) | What a packaged program ships with, and what the documents say | A packaged program with a door says so |
| [0.35](https://github.com/marctjones/rally/milestone/57) | Text and drawing in the native library, one new set | Nothing; some signs look different |
| [0.36](https://github.com/marctjones/rally/milestone/58) | Faults of one system: Windows, macOS or Linux | Nothing |
| [0.37](https://github.com/marctjones/rally/milestone/59) | Smaller faults in controls | Nothing |

## 0.33: lost settings and wrong results

Faults that lose something a person made, or show or print something wrong. None needs new native libraries.

- A settings file that cannot be read is replaced at the next change, and every other setting in it is lost (#489, small).
- `paginate-text` prints the view's scroll bar on each page (#610, small).
- A selection whose text is replaced becomes a caret (#516, small).
- A grid takes Alt with an arrow key, so a program never gets it (#502, small).
- A console that is made smaller stops following its output (#565, small).
- A reply of a door has no limit of size (#562, small).
- A wrong argument is reported under another function's name (#404, small).

## 0.34: what a program ships with

- A packaged program carries the notices of everything linked into its native libraries. Today it carries none (#508, medium).
- A packaged program has a door only when its description says so, as for a scripting prompt (#527, small; breaks a packaged program that has one).
- `surface.rkt rewrite` keeps the names of an `only-in`, and drops no require (#501, small).
- The manuals show Rally's version (#578), the migration guide names the rope names (#579), and what else the documents say wrong (#542); all small.

## 0.35: text and drawing in the native library

Everything here changes `native/rally-skia`, so it shares one new set, 14.

- A rectangle clip inside a turned drawing cuts at the upright box round it (#624, small).
- A line that begins with a tab runs past the layout's width (#533, medium).
- Signs such as ♦ and ☎ are drawn as colour emoji, and U+FE0E is ignored (#534, medium).
- A line of many trailing spaces takes quadratic time (#510, small), and Skia's font manager is made again for each font (#488, small).
- The notices of Skia are those of the Skia that each system ships (#574, small).

## 0.36: faults of one system

- **Windows:** a name typed without its ending is saved without one (#620, medium), a question without a title shows the program's file name (#585, small), a window opened while
  progress shows does not show it (#569, small), and printing holds the window still (#559, medium).
- **macOS:** a file opened with a second copy of an application is not opened (#580, medium), the print dialog shows under `RALLY_HIDDEN` (#560, small), and the credentials test needs the default keychain (#114, small).
- **Linux:** the tray icon does not follow the panel's look (#568, small), and reading the paper size switches the locale of the whole process (#95, small).
- **All three:** the title bar does not follow a theme that differs from the system (#575, medium), and pages are scaled to other paper instead of laid out for it (#558, medium).

## 0.37: smaller faults in controls

- Dragging in a grid's cell editor does not reach text past its edge (#548, medium).
- A screen reader is given only the main one of several selections (#563, medium).
- A context menu opened from the keyboard underlines no letters (#555, small), some targets are too small for a finger (#554, small), and the box of a split pane's focus ring can have no width (#576, small).
- A text view that is only a table has a blank line below it (#583, small).
- What one window counts and keeps is mixed with other windows' (#490, medium).
- Tests for the parts that a theme may draw and that have none (#556, small).

## Proposed after that

Features, none of them chosen, and without a number:

- **Pages:** sections with paper of their own (#621), and headers and footers edited in their place (#622): each a release of its own. Footnotes (#520) come after sections.
- **Grid cells:** an indent, and a mark in place of a number that does not fit (#515), a mark for a comment (#500), a double line (#623), and copying with styles, borders and merged cells (#540): one release.
- **Drawing and text:** line ends, joins and dashes (#491), struck, raised and lowered text (#492), and an underline with a colour of its own (#519): one release, with a native set.
- **Full screen:** no pointer (#493), a display kept awake (#494), and several displays in tests (#495): one release.
- **Smaller:** the size, weight and slant in the font picker (#588).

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

## In no release

- **Measured, and left out for now:** the graphics memory of windows nobody can see (#430), opening a branch of a tree
  with 100,000 rows (#449), not waiting for the GPU after each frame (#432).
- **Not planned:** live reloading as a library for code with no view (#417), freezing the public names (#388) and what
  comes before it (#472), the prompt in a window (#474), a listing in Racket's package catalog (#389).
- **Needs a person or a real machine:** 0.11's new parts seen in a window, on Windows 11 and with a word processor (#433).
- **Left as they are for now:** a view lost when its author lets go of a place channel, which nobody has reproduced (#422), and slow work on threads that wait for a correction in Racket (#396).
- Everything else that is open is in the milestone [Rally: later](https://github.com/marctjones/rally/milestone/26),
  without an order.
