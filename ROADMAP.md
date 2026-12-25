# Roadmap

What comes after 0.17, in order; 0.18 is next. Marc Jones chooses what each release holds; this order is of 25 December 2026:
fixes, the sandbox, then pages. It rests on a review of 0.11's architecture and tests. No release has a date. Rally is a beta and no 1.0 is planned, so a release can
break a program written for the one before; [docs/MIGRATION.md](docs/MIGRATION.md) says what changes. What is released
is in [CHANGELOG.md](CHANGELOG.md).

Each release is a [milestone](https://github.com/marctjones/rally/milestones) of the same name, which holds its issues.
The numbers only go on with the count.

## The rules behind the order

1. **One kind of change in a release.** Fixes, speed, moved code, a new feature: each ships apart, so a fault found
   afterwards has one likely cause.
2. **A release is small enough to finish soon:** about a dozen issues, and one large piece of work at most.
3. **Tests before moves, moves before the features that need them.**
4. **Each public name breaks once.** The paths change once, in 0.14. The invoker changes once, for both of its features.
5. **What two releases read is built before the first of them.**

| Release | What it brings | Breaks programs |
|---|---|---|
| [0.18](https://github.com/marctjones/rally/milestone/47) | Four fixes | Nothing |
| [0.19](https://github.com/marctjones/rally/milestone/36) | A sandbox, with a security review | To be seen in the design |
| [0.20](https://github.com/marctjones/rally/milestone/41) | Text layout that remembers: what pages need | `text-view-state`, with facades for one release |
| [0.21](https://github.com/marctjones/rally/milestone/38) | Documents in pages | Additions |
| [0.22](https://github.com/marctjones/rally/milestone/45) | A prompt inside a running program, Claude's tools, and scripting in packaged applications | To be seen in the design |
| [0.23](https://github.com/marctjones/rally/milestone/37) | Smaller parts that programs now build themselves | Little |
| [0.24](https://github.com/marctjones/rally/milestone/48) | One editing core and one row viewport | Nothing meant |
| [0.25](https://github.com/marctjones/rally/milestone/46) | What the new text layout allows: lists, paragraphs, frozen columns | Additions |
| [0.26](https://github.com/marctjones/rally/milestone/39) | The look and accessibility on each system | Some controls look different |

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

## 0.18: four fixes

Nothing a program has to change.

- A text with a word of more than 32,767 letters ends the program (#504).
- A text view keeps the wheel when it has nowhere to scroll, so what is around it stops scrolling (#505).
- `raco make` leaves the Skia backend uncompiled, so a program compiles Rally's drawing code again at every start (#506).
- `set-property!` takes a value that the property's contract refuses, and then the whole window is not drawn (#507).

## 0.19: a sandbox

1. **Before the review** (#465): the AccessKit library's safety shell, contracts on the text modules, an inventory of
   foreign calls, one event queue for the three hosts.
2. A child process in the system's sandbox, which cannot reach files, the network or the program's door beyond what it
   was given (#414).
3. A review of the foreign calls and the Rust libraries, and size limits for text and files (#440), and a security review
   of the sandbox.

## 0.20: text layout that remembers

Structure only, and only what pages need. The rest of the rework is 0.24.

1. **Tests first:** an edit gives the same layout as starting afresh.
2. **A persistent index of blocks and their heights** (#467).
3. **The text view split,** so that painting and hit testing work on placed lines (#468).

## 0.21: documents in pages

A paged view with headers, footers and footnotes: a page model, and a document of several texts under one undo history
(#436). After a design.

## 0.22: a prompt, Claude's tools, and scripting in packaged applications

1. A prompt inside a running program for its developer, under live reload, and tools for Claude Code over the door; for
   packaged applications, a door that their users can open, and Claude's server connecting to it (#441).
2. A scripting prompt for the users of packaged applications, with the commands their author chose, in 0.19's sandbox
   (#443).

## 0.23: smaller parts that programs now build themselves

1. **The structure under them** (#466).
2. A general picker, of which the command palette is one use (#416).
3. A whole window read as one ordered text, with each control's range, and without passwords (#446).
4. Pictures from outside decoded in a process of their own, in 0.19's sandbox (#445).
5. Copying the selected rows of a list or grid (#409).
6. What a grid and an editor in a view described as data leave out (#434).

## 0.24: one editing core and one row viewport

Structure only: the part of the text and list rework that pages did not need.

- **One editing core** for the text field and the text view (#469).
- **One row viewport** under list and grid (#470).
- **A table index kept through changes** (#439).

## 0.25: what the new text layout allows

- Numbered lists, and tables in a text read from the right (#435).
- For one paragraph: line spacing, borders and tab stops, and indents that follow the zoom (#477).
- Frozen columns in a grid (#478).

## 0.26: the look and accessibility on each system

1. **The structure under it** (#471): sizes from the theme, what a host can do, one role table.
2. The Mac's focus ring and control sizes (#437), and what is left of the design review of 0.10 (#438).
3. What screen readers are not told: that several rows can be chosen (#299), a column's sort direction (#287), a table's
   attributes on macOS (#108), closing a tab (#158).

## In no release

- **Measured, and left out for now:** the graphics memory of windows nobody can see (#430), opening a branch of a tree
  with 100,000 rows (#449), not waiting for the GPU after each frame (#432).
- **Not planned:** live reloading as a library for code with no view (#417), freezing the public names (#388) and what
  comes before it (#472), the prompt in a window (#474).
- **Needs a person or a real machine:** 0.11's new parts seen in a window, on Windows 11 and with a word processor (#433).
- **One at a time, when work is nearby:** small gaps and ideas (#343).
- Everything else that is open is in the milestone [Rally: later](https://github.com/marctjones/rally/milestone/26),
  without an order.
