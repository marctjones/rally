# Roadmap

What comes after 0.11, in order. Marc Jones chooses what each release holds; this order is of 24 December 2026, after a
review of 0.11's architecture and tests. No release has a date. Rally is a beta and no 1.0 is planned, so a release can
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
| [0.12](https://github.com/marctjones/rally/milestone/34) | Dependable: tests that can be trusted, no lost work, no known faults | Nothing |
| [0.13](https://github.com/marctjones/rally/milestone/42) | Faster and lighter: the measured causes | Nothing |
| [0.14](https://github.com/marctjones/rally/milestone/43) | New paths: the package layout | Module paths, once |
| [0.15](https://github.com/marctjones/rally/milestone/44) | Code moved inside, with no change in behaviour | Nothing |
| [0.16](https://github.com/marctjones/rally/milestone/40) | Views from code a program did not write | The invoker, `element-owner` |
| [0.17](https://github.com/marctjones/rally/milestone/35) | An accessibility tree and a door that are cheap to read | About 20 names of the developer tools move |
| [0.18](https://github.com/marctjones/rally/milestone/45) | A prompt inside a running program, and Claude's tools | To be seen in the design |
| [0.19](https://github.com/marctjones/rally/milestone/36) | A sandbox, and scripting in packaged applications, with a security review | To be seen in the design |
| [0.20](https://github.com/marctjones/rally/milestone/37) | Smaller parts that programs now build themselves | Little |
| [0.21](https://github.com/marctjones/rally/milestone/41) | Text layout that remembers | `text-view-state`, with facades for one release |
| [0.22](https://github.com/marctjones/rally/milestone/46) | What the new text layout allows: lists, paragraphs, frozen columns | Additions |
| [0.23](https://github.com/marctjones/rally/milestone/38) | Documents in pages | Additions |
| [0.24](https://github.com/marctjones/rally/milestone/39) | The look and accessibility on each system | Some controls look different |

## 0.12: dependable

Nothing a program has to change.

- **Tests that can be trusted:** the tests that no run starts are run (#451), the test rounds are made dependable (#452),
  the tests that are missing for several documents in a window, recovery and settings are written (#453), and two tests
  no longer fail beside another working copy (#408).
- **No lost work:** a saved file and its recovery copy survive a power cut (#442), a program with no window can keep
  recovery copies (#415), and a value posted to a signal before the host starts is set (#473).
- **No known faults:** on macOS a method that AppKit can call while Racket is in a blocking call (#476), a selected row
  under a grey accent (#421), a cut focus ring (#423), one spelling of "several rows can be chosen" (part of #299).
- **Three small additions:** word completion no longer copies the whole text for each word typed (#447), `rally/text`
  gains decorations and plain edits (#475), and a grid's cell can open another text for editing than the one it shows
  (#481). Rally offers that hook; what the two texts are is the program's.

Done when the tests pass on macOS, Linux and Windows, and a fresh install and an update from 0.11 work.

## 0.13: faster and lighter

The measurements are made (#429). The work goes where they found the cost: a keyed list of 10,000 rows that takes 0.3 to
0.6 s to change (#448), a faster start (#431), a view's description loaded without the drawing library (#428), and the
memory of a window at rest, most of which is Racket's heap (#450). The last begins with finding out what that memory is.

It comes before the code moves, so that speed is measured on code that has not just moved.

## 0.14: new paths

The one release that changes module paths: real collections in one package, with internals under `private/` by layer
(#455), and the release's own tools, which depend on that layout (#460).

## 0.15: code moved inside

No change in behaviour, shown by a comparison of old and new code (#454):

- `root.rkt` in modules behind the same facade (#456)
- the paint kit, the primitives and the controls as three layers (#457)
- one headless host over the real driver, and the driver's loop apart from its windows (#458)
- a state struct each for the list and the grid (#459)

## 0.16: views from code you did not write

Against mistakes in such code, not against attackers; those are 0.19's.

1. **One design** for both features, with two open questions: how a stuck layout or paint is ended, and what the invoker is told.
2. **Tests first:** every hook of an element type raises, and never returns.
3. **The invoker is told whose code it calls** (#461).
4. **A view whose layout or paint is stuck can be ended** (#412), through one way to call every hook, in a frame that
   loses nothing when a hook is ended.
5. **A view cannot reach the rest of its window** (#411), on a boundary round its part of the tree.
6. **Undo:** two sources keep properties (#426), by giving property steps the identity that characters have, and long
   undo steps stay quick (#427), in the same code.

## 0.17: an accessibility tree and a door that are cheap to read

1. **The accessibility tree is updated in parts** (#399), with the whole build kept as a check in tests.
2. **One closed list of roles, states and actions** (#462).
3. **The door's operations as a table,** with events for a client that asks (#463).
4. **Developer tools in a module of their own** (#464).

## 0.18: a prompt and Claude's tools

A prompt inside a running program for its developer, under live reload, and tools for Claude Code over the door; for
packaged applications, a door that their users can open, and Claude's server connecting to it (#441).

## 0.19: a sandbox, and scripting in packaged applications

1. **Before the review** (#465): the AccessKit library's safety shell, contracts on the text modules, an inventory of
   foreign calls, one event queue for the three hosts.
2. A child process in the system's sandbox, which cannot reach files, the network or the program's door beyond what it
   was given (#414).
3. A scripting prompt for the users of packaged applications, with the commands their author chose (#443).
4. A review of the foreign calls and the Rust libraries, and size limits for text and files (#440), and a security review
   of the sandbox and the scripting prompt.

## 0.20: smaller parts that programs now build themselves

1. **The structure under them** (#466).
2. A general picker, of which the command palette is one use (#416).
3. A whole window read as one ordered text, with each control's range, and without passwords (#446).
4. Pictures from outside decoded in a process of their own, in 0.19's sandbox (#445).
5. Copying the selected rows of a list or grid (#409).
6. What a grid and an editor in a view described as data leave out (#434).

## 0.21: text layout that remembers

Structure only. It is the largest and riskiest structural work, which is why it stands alone.

1. **Tests first:** an edit gives the same layout as starting afresh.
2. **A persistent index of blocks and their heights** (#467).
3. **The text view split,** so that painting and hit testing work on placed lines (#468).
4. **One editing core** for the text field and the text view (#469).
5. **A table index kept through changes** (#439), and one row viewport under list and grid (#470).

## 0.22: what the new text layout allows

- Numbered lists, and tables in a text read from the right (#435).
- For one paragraph: line spacing, borders and tab stops, and indents that follow the zoom (#477).
- Frozen columns in a grid (#478).

## 0.23: documents in pages

A paged view with headers, footers and footnotes: a page model, and a document of several texts under one undo history
(#436).

## 0.24: the look and accessibility on each system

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
