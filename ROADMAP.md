# Roadmap

What comes after 0.27; 0.28 is next. Marc Jones chooses what each release holds; this order is of 25 December 2026:
fixes, the sandbox, then pages; then known faults, the look and accessibility, grid cells, and speed and memory. It rests on a review of 0.11's architecture and tests. No release has a date. Rally is a beta and no 1.0 is planned, so a release can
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
| [0.28](https://github.com/marctjones/rally/milestone/50) | Grid cells: long text over empty neighbours, borders | Additions |
| [0.29](https://github.com/marctjones/rally/milestone/51) | Speed and memory | Nothing |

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

## 0.26: known faults (released)

Little that a program has to change, and nothing visibly new.

- A pasted script that the person refused no longer runs without a question when the history brings it back, with two
  smaller gaps of the scripting prompt (#525).
- A canvas with `#:on-pointer` opens its context menu (#486).
- On macOS, spelling checked without a language finds plain mistakes (#528).
- A context menu over a part marked `door-read-only` is read only too, with two smaller gaps of the door (#526).
- A scroll area smaller than its scroll bar no longer raises in layout (#499).
- On the headless host, opening a file or a link, revealing and moving to the trash raise when no stand-in is set,
  and never reach the real system (#487).
- Limits on connections to a program's door.

## 0.27: the look and accessibility on each system (released)

Some controls look different.

- The structure under it (#471): sizes from the theme, what a host can do, one role table.
- The Mac's focus ring and control sizes (#437), and what was left of the design review of 0.10 (#438).
- Screen readers are told that several rows can be chosen, and can choose them (#299), a table's attributes on macOS (#108),
  and closing a tab (#158). A column's sort direction (#287) is told on macOS and Windows; on Linux AccessKit does not pass it on.
- A packaged program that a test starts shows no box when its start fails (#539).

## 0.28: grid cells

- Text in a cell that does not wrap runs over the empty cells beside it (#485).
- A cell's style can give it borders (#484).

## 0.29: speed and memory

Reading a property is the largest single cost of a frame, and comes first (#483). What else goes in is chosen after 0.25
has been measured.

## In no release

- **Measured, and left out for now:** the graphics memory of windows nobody can see (#430), opening a branch of a tree
  with 100,000 rows (#449), not waiting for the GPU after each frame (#432).
- **Not planned:** live reloading as a library for code with no view (#417), freezing the public names (#388) and what
  comes before it (#472), the prompt in a window (#474), a listing in Racket's package catalog (#389).
- **Needs a person or a real machine:** 0.11's new parts seen in a window, on Windows 11 and with a word processor (#433).
- **One at a time, when work is nearby:** small gaps and ideas (#343).
- Everything else that is open is in the milestone [Rally: later](https://github.com/marctjones/rally/milestone/26),
  without an order.
