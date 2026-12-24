# Roadmap

What comes after 0.11, in order. Marc Jones chooses what each release holds; this order is of 24 December 2026.
No release has a date. Rally is a beta and no 1.0 is planned, so a release can break a program written for the one before;
[docs/MIGRATION.md](docs/MIGRATION.md) says what changes. What is released is in [docs/RELEASES.md](docs/RELEASES.md).

Each release is a [milestone](https://github.com/marctjones/rally/milestones) of the same name, which holds its issues.
The numbers after 0.12 only go on with the count.

| Release | What it brings | Needs first |
|---|---|---|
| [0.12](https://github.com/marctjones/rally/milestone/34) | Views from code a program did not write, and performance | 0.11 |
| [0.13](https://github.com/marctjones/rally/milestone/35) | A prompt inside a running program, and tools for Claude Code | 0.12's way to end stuck code |
| [0.14](https://github.com/marctjones/rally/milestone/36) | A sandbox, and scripting in packaged applications, with a security review | 0.13 |
| [0.15](https://github.com/marctjones/rally/milestone/37) | Smaller parts that programs now build themselves | 0.14's sandbox, for pictures |
| [0.16](https://github.com/marctjones/rally/milestone/38) | Documents in pages | A design, written beforehand |
| [0.17](https://github.com/marctjones/rally/milestone/39) | The look and accessibility on each system | Nothing |

## 0.12: views from code you did not write, and performance

Against mistakes in such code, not against attackers; those are 0.14's.

In this order:

1. **Measure** where start time, memory, idle CPU and pauses go (#429). Beside it, one design for the change to the invoker,
   the procedure through which a program receives Rally's calls, since the two steps under 3 both change it.
2. **Performance:** give back the graphics memory of windows nobody can see (#430), then start faster (#431).
3. **Views from other code:** a view whose layout or paint is stuck can be ended (#412), and a view cannot reach the rest of
   its window (#411).
4. **Saving:** a saved file and its recovery copy survive a power cut (#442), and a program with no window can keep recovery
   copies (#415). Both change the same file.
5. **Fixes:** undo by two sources and long undo steps (#426, #427), compiling a view's description without Skia (#428), a
   selected row under a grey accent (#421), a cut focus ring (#423), two tests (#408).

Done when the tests pass on macOS, Linux and Windows, a fresh install and an update from 0.11 work, and the gallery shows 3.

## 0.13: a prompt and Claude's tools

All of it is #441. Nothing is built.

- **For the developer:** a prompt in the terminal inside the running program, under live reload. Claude Code can start the
  program, read its windows and act in them, through the door (`rally/door`).
- **For packaged applications:** a door that the application's user can open, and Claude's server connecting to it.

## 0.14: a sandbox, and scripting in packaged applications

- A child process in the system's sandbox, which cannot reach files, the network or the program's door beyond what it was
  given (#414).
- A scripting prompt for the users of packaged applications, with the commands their author chose (#443).
- A review of the foreign calls and the Rust libraries, and size limits for text and files (#440).
- A security review of the sandbox and the scripting prompt.

## 0.15: smaller parts that programs now build themselves

- A general picker, of which the command palette is one use (#416).
- A whole window read as one ordered text, with each control's range, and without passwords (#446).
- Pictures from outside decoded in a process of their own, in 0.14's sandbox (#445).
- Copying the selected rows of a list or grid (#409).
- What a grid and an editor in a view described as data leave out (#434).

## 0.16: documents in pages

- A paged view with headers, footers and footnotes (#436). It is the largest piece of work left and gets a design first.
- Numbered lists, and tables in a text read from the right (#435).
- Typing beside very long tables (#439).

## 0.17: the look and accessibility on each system

- The Mac's focus ring and control sizes (#437), and what is left of the design review of 0.10 (#438).
- Less work for each frame while a screen reader is on (#399).
- What screen readers are not told: that several rows can be chosen (#299), a column's sort direction (#287), a table's
  attributes on macOS (#108), closing a tab (#158).

## In no release

- **Only if 0.12's measurements show a need:** not waiting for the GPU after each frame (#432).
- **Not planned:** live reloading as a library for code with no view (#417), freezing the public names (#388).
- **Needs a person or a real machine:** 0.11's new parts seen in a window, on Windows 11 and with a word processor (#433).
- **One at a time, when work is nearby:** small gaps and ideas (#343).
- Everything else that is open is in the milestone [Rally: later](https://github.com/marctjones/rally/milestone/26),
  without an order.
