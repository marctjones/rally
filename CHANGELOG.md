# Changelog

What changed in each version of Rally, the newest first, and what was and was not run before it came out. Rally is in beta: all but
the stable names may change from one version to the next, and [docs/MIGRATION.md](docs/MIGRATION.md) says what a program then has to change.

## Unreleased

## 0.84, beta (31 December 2026)

**Windows on Linux and Windows are drawn on the graphics card, where the computer has one.** It has not run on a real card yet: the machines that test Rally have none, so it was tested with drivers that play a card on the processor. That it is faster is assumed and not measured.
No program has to change, but one that builds the native libraries itself builds them again; [docs/MIGRATION.md](docs/MIGRATION.md) says so.

- **Skia draws windows on the graphics card on Linux and Windows too** (#1044), as it has on macOS: with OpenGL on Linux, where that needs GTK 4.14 or later, and with Direct3D 12 on Windows. Popups on Windows, pictures and PDFs are drawn on the processor as before.
  - A card is used only after it has drawn a small test picture right. When one fails later, or goes away, all windows of the program go on on the processor.
  - **With the environment variable `RALLY_GPU` at `off` everything is drawn on the processor**, as in 0.83. Try that first if a window looks wrong, and please report it. The log says at the level `info` which of the two draws.
  - A computer without a graphics card starts as fast as before and needs no more memory. The drawing library is 2 MB larger on Linux, and up to 3 MB on Windows.
  - `racket rally-tools/card-trial.rkt`, in a copy of Rally's repository, compares the processor and the card on a computer that has one. It opens windows for two to three minutes. Its figures are welcome.

The native libraries are new, set 26, in the release `rally-native-0.84`. The interface of the drawing library is number 10, so a program that builds it from the submodule has to build it again.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.84"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.84"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

## 0.83, beta (31 December 2026)

**Typing on from the moment a long document opens no longer freezes.** No program has to change, and the native libraries are those of 0.82.

- **No freeze any more when somebody types on from the moment a long document opens** (#745). While somebody types, Rally collects no garbage that would take long, and took any part of memory over 32 MB for that. So garbage
  piled up there, until all of it was collected at once. Now it goes by how much of a part is probably in use. In Rackmac with a Word file of 141 pages, on Linux, three runs of 400 letters each: the longest letter took 485 to 548 ms
  before, and 33 to 44 now. The program held up to 965 MB before, and 656 now.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.83"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.83"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

## 0.82, beta (31 December 2026)

**Programs can draw more of what Skia can.** No program has to change, but one that builds the native libraries itself builds them again, and a packaged one is packaged again to get #768; [docs/MIGRATION.md](docs/MIGRATION.md) says so.

- **More of what Skia can do, for programs** (#774), in `rally/draw`:
  - `path-union`, `path-intersect` and `path-subtract` make one path of several. `path-contains?` says whether a place is inside one, and `path-length` and `path-point` how long it is and what is where along it.
  - `draw-points!` draws many dots with one call: 100,000 of them took 70 ms on one Linux machine, and 377 with a call for each.
  - `draw-triangles!` draws triangles whose colours run from corner to corner.
  - `call-with-blend` lays a drawing on what is under it by the blend modes of CSS, such as multiply. A page printed on Windows leaves the mode out.
  - `call-with-corners` shows a drawing as it is seen from the side.
  - `sweep-gradient` goes round a point, and `#:mix 'oklab` lets any gradient mix its colours as they look.
- **A packaged program that runs in a namespace of its own can start extensions and decode pictures apart** (#768). Rally there took it for a program without a Racket. It now finds what `raco rally-bundle` left beside the program, so a program has to be packaged again.
  The private `startable-again!` does nothing now and will go in a later version: a program that calls it can drop the call.
- **A picture that is drawn turned has a smooth edge** (#770), where it had a jagged one. With `gfx-set-smoothing!` at `'unsmoothed` it stays as it was.
- **The Windows and Linux packages of AccessKit, the sandbox and SQLite carry all licence texts** (#1043). Those of the Zig compiler's runtime, which is linked into them, were missing, in earlier versions too: on Windows Zig's and musl's, both MIT, and mingw-w64's, and on Linux Zig's. A program that was packaged with an earlier version lacks them as well, and gets them when it is packaged again.

The native libraries are new, set 25, in the release `rally-native-0.82`. The interface of the drawing library is number 9, so a program that builds it from the submodule has to build it again.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.82"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.82"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

## 0.81, beta (31 December 2026)

**A screen reader can read the PDFs that Rally writes.** No program has to change, but one that builds the native libraries itself builds them again; [docs/MIGRATION.md](docs/MIGRATION.md) says so.

- **PDFs that a screen reader can read** (#766): the pages of `paginate` and `paginate-text` say in a PDF what is a heading, a paragraph, a list, a table with its headings or a note, what a picture shows, and in which order all of it is read. Links can be followed, and headings are bookmarks. Headers, footers and pictures without a description are decoration. The free checker veraPDF finds this structure right. The files do not pass as PDF/UA, the standard for accessible PDFs, since they have no XMP metadata and links have no description of their own (#773). What is said takes room: a text of 300 pages makes a PDF of 510 KB, where it was 304.
- `pages->pdf`, `pages->pdf-soon` and `write-pdf` take `#:author`, `#:subject`, `#:language`, `#:created` and `#:modified` beside `#:title` (#766). Say the language: a screen reader chooses its voice by it.
- `pages->pdf-soon` and `paginate-text-soon` take `#:on-problem`, which is called with the error when a page fails, in place of the procedure for the end (#769). Before, a window that showed how far the work was went on showing it.
- **Photos no longer make PDFs large** (#763): a picture read from a JPEG file is in a PDF as that file, and not as pixels: a photo of 77 KB took 752 KB, and takes 79 now.

The native libraries are new, set 24, in the release `rally-native-0.81`. The interface of the drawing library is number 8, so a program that builds it from the submodule has to build it again.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.81"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.81"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs:

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed. One test failed on macOS, whose sample page was too short for a Mac's larger letters; with the test corrected, the Mac's part passed in a second run.
- **The PDFs' structure**, by veraPDF 1.28.2 on four samples: it found three faults in tables and notes, which are corrected, and what is left is #773.
- **The native libraries** of set 24, loaded on all six systems they are for.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.80.

Not tried: a PDF read aloud by a screen reader. Then all that 0.80 and the versions before it list as not tried.

## 0.80, beta (31 December 2026)

**Windows on Linux are redrawn in about half the time.** No program has to change, but for one that has a window backend of its own; [docs/MIGRATION.md](docs/MIGRATION.md) says what.

- **Windows on Linux are redrawn in about half the time** (#765): Rally draws on the memory that the window is shown from, where it made a copy for GTK. A frame while scrolling took 2.9 ms where it took 6.9 in a window of 2400 x 1350, and 1.4 where it took 2.2 in one of 1200 x 800. On Windows, where a copy is cheaper, a frame takes 10 to 20 % less time: 1.3 ms for 1.6 at 1024 x 689.
  A window is held once, not twice, on both: 20 MB less for the large one on Linux.

The native libraries are those of 0.79, set 23.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.80"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.80"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs:

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed. Everything passed the first time.
- **The frames compared**: what is on the screen beside what was drawn, on Linux, and no pixel differs.
- **Speed and memory** beside 0.78, in real windows on Linux and Windows. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.79.

Not tried: the speed on a computer with a real screen and graphics card, and in a large window on Windows, since the machine's screen there is small. Then all that 0.79 and the versions before it list as not tried.

## 0.79, beta (31 December 2026)

**Chinese text scrolls smoothly, photographs have their own colours, and a divided word has its hyphen.** No program has to change; [docs/MIGRATION.md](docs/MIGRATION.md) says what may look different.

- **Chinese and Japanese text scrolls without stopping** (#760). Skia had room for 2 MB of drawn letters, which a window of Chinese text on a dense screen fills, so one frame in twenty took 50 ms or more; with 32 MB that is 2 to 4 ms, measured on Linux. A program that shows many different letters may take up to 30 MB more memory.
- **Photographs show their own colours** (#761). `read-picture` goes by the colour profile in a file, such as the Display P3 of phones, and gives the picture in sRGB. Before, it left the profile out, and such photographs looked dull. Files without a profile are read as before.
- **A word divided at a soft hyphen (U+00AD) has a hyphen there** (#762), in labels, the editor, PDFs and XPS documents, in text of either direction. The caret and the selection count it, and a justified line ends with it. Before, the row just ended in the middle of the word. Rally does not divide words by itself.

The native libraries are new, set 23, in the release `rally-native-0.79`. Their interface is the same, so a program that builds them from the submodule works with its old ones, and gets these three once it builds them again.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.79"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.79"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs:

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed. On macOS the test of the prompt for developers failed: it stopped the program before the program had begun what it was to be stopped in.
  The test waits for that now. It was run again on all three systems, and all of the macOS part too, and passed.
- **The native libraries** were built for all three systems and loaded there, and their own tests ran on macOS, Linux and Windows.
- **Every page of the gallery**, light and dark, with this version's library and with that of 0.78, compared by pixels on Linux: only the two pages that show these corrections differ.
- **Speed and memory** beside 0.78, on Linux without a window: as before, but for Chinese text. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.78.

Not tried: how Chinese text scrolls in a real window, and on macOS and Windows, where it was not measured; and a phone's own photograph, since the files with a colour profile were made for the tests. Then all that 0.78 and the versions before it list as not tried.

## 0.78, beta (31 December 2026)

**Large pictures shown small are clear, and a very large window is repainted on several cores.** A program in `#lang rally` that reads state once with `define-values` or `match-define` gets an error now; [docs/MIGRATION.md](docs/MIGRATION.md) says what to write. No other program has to change.

- **Pictures shown at less than half their size are sharp and even** (#759): a scanned page shown as a thumbnail can be read, where letters were broken and thin lines were missing. Such a picture takes a third more memory from then on. PDFs are as they were.
- **A repaint of 4 million pixels or more is drawn on up to four cores**, on Linux and Windows (#759). That is a large window on a dense screen: at 2880 x 1800 on four cores, a frame while scrolling takes up to 35 % less time, for half as much processor time again to twice as much. In smaller windows it would gain nothing, so nothing changes there. The Mac draws on its graphics card.
- Tables scroll a little faster in windows of every size, about 10 % on Linux, since opaque boxes are filled in a plainer way (#759). A frame no longer sends a leftover message to the log.
- **In `#lang rally`, an error in what is shown or derived says where that is** (#756): its message ends with "in the expression at", and the file, line and column. Before, only lines of Rally's own were there. Setting state while something is shown says it too.
- Corrected: in `#lang rally`, `define-values`, `match-define` and Rhombus's `def (a, b)` could read state once, and what was shown of it never changed. Now that is an error, as it is with `define` (#756). [docs/MIGRATION.md](docs/MIGRATION.md) says what to write.
- The manual says when to write a `part`, and when a procedure.

The native libraries are new, set 22, in the release `rally-native-0.78`. Their interface is the same, so a program that builds them from the submodule works with its old ones, and gets the new drawing once it builds them again.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.78"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.78"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed. One test failed, on Windows: a page that the web page window's test shows told the test six things, and one of them never came. The test now has the page say such a thing again. It and
  all of the Windows part were run again, and passed.
- **The native libraries** were built for all three systems and loaded there. Their own tests ran on macOS, Linux and Windows. Drawing in bands is compared with drawing on one core, 50 times over on Linux.
- **Every page of the gallery**, light and dark, compared with 0.77 by pixels on Linux: only pictures shown small differ. Drawn on four cores, a few half-covered pixels differ too, by 1 in 255.
- **Speed and memory** beside 0.77, on Linux without a window. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.77.

Not tried: how much several cores help on Windows, which was not measured, and in a real window on Linux; and the clear small pictures on a Mac's screen, by a person. Then all that 0.77 and the versions before it list as not tried.

## 0.77, beta (30 December 2026)

**What a person did can be done again**, as a command made afterwards from the steps they pick. No program has to change but one with a `change-command` that says what it `#:gives`; [docs/MIGRATION.md](docs/MIGRATION.md) has it.

- **What was done can be done again** (#741): the new module `rally/scripts`. A program knows afterwards which commands ran and on what, so nothing has to be recorded beforehand. Steps that are picked become a script; each thing in it stays as it was or is asked for, and
  what an earlier step made is found by itself. A script is a command like any other, for menus, keys, the scripting prompt and the door. It is one step for Undo, and when a part of it can't be done, everything in the program's data is as before.
  What was typed by hand is listed as that. `rally-kit/script-maker` is the control for it, and shows the script as the scripting prompt would have it.
- **An assistant's proposal is the same thing** (#741): a list of commands as JSON, looked at with `data->script`, tried with `script-result` and done with `script-run`, under the assistant's name. `commands->data` tells the assistant what there is, and a kind can say what its keys look like, with `#:key-help`.
- `command` takes `#:recorded? #f`, for one that takes a password. `call-as-command` says which command a change of the program's own is, such as typing in a field. The function of a `change-command` with `#:gives` gives what it made as a second value.
- **A `check-list` shows an empty box** before what is not checked. Only a check mark showed before, so nothing said that a row can be checked. The icon `'checkbox-unchecked` is new.
- Corrected: a `keyed-view` made in a `computed` signal or in a computed place of the language was made anew, with what was typed or picked in it, whenever its list changed (#741).
- **Fieldbook, one of the samples, can be scripted** (#738): its commands are at a prompt beside the record, for the file or for a what-if. A script can also be made of what was done, typing in a record included, and is kept in the file (#741).

The native libraries are those of 0.75, set 21.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.77"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.77"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed. Everything passed the first time.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.76.
- **Speed and memory** beside 0.76, on Linux without a window: a command takes 0.002 ms more, one that changes a program's data 0.008 ms more, and all else is as it was. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).
- **Fieldbook in a real window** on Linux, driven by a program: a script was made of what was typed in a record, and run on another.
- **The gallery's page of scripts**, looked at in pictures, light and dark.

Not tried: making a script, by a person; the new page and Fieldbook's scripts in real windows on macOS and Windows; and a proposal by a real assistant through the door, in this form. Then all that 0.76 and the versions before it list as not tried.

## 0.76, beta (30 December 2026)

**A whole application can be written in the Rally language**, with undo, files, recovery after a crash and commands. No program has to change; [docs/MIGRATION.md](docs/MIGRATION.md) has two things to know.

- **The language can say a whole application** (#683). In `#lang rally` a window keeps something with `kept` in place of `state`, and it has undo by name; with `#:files` it has New, Open, Save and recovery after a crash as well. `command` says what a person can do, and it is in the menus, on its keys and at the door. The example is `rally-demo/language/matters.rkt`, 32 lines beside the 58 in plain Racket.
- **A window with places that come and go no longer keeps all it has shown.** In a program of the language, where such places stood beside each other, everything that had been shown before stayed in memory for as long as the program ran. The same could happen while a program was changed as it ran.
- An `each` whose `#:key` says nothing of the item is an error when the program is compiled. A badge's `#:kind` can follow a signal. What `rally/app`'s `#:view` gives fills the window, as an element given to `open-window` does.
- **A program in the language opens about 30 ms sooner**: it no longer loads `rally/objects`, which only its compiler needed.
- A place that is computed is not made again when only a control inside it follows what changed, so what is typed there stays.
- **Showing many new controls at once is faster, in every program.** Going to a card with some 750 buttons and back to a small one takes 157 ms where it took 192 (the card file, on Linux without a window): a control that has no place yet
  no longer asks each of its ancestors where it shows, and what a person did to the controls before is matched to those that take their place without going through all of them for each one.
- The same goes for plain Racket: a `computed` signal whose procedure makes a control no longer runs again for a signal that only the control was given.
- `choice` and `radio-group` of the language show the options there are now, when those change.
- `in-files` takes `#:file-name`, what the first Save proposes, and `opened-change!` takes `#:author`.
- A read-only field of the language may show a derived value.
- `rally/app`'s `#:menus` may give a whole `menu-bar` in place of all menus, or `#f` for the menu Commands.
- **Fieldbook has rules in plain words, and Cardstock a card with blanks** (#738). A rule says why it is so, why not, and what would make it so, which opens as a what-if. Fieldbook plans a week of records, and an
  assistant that a person lets in can propose rules from the names of the fields alone. In Cardstock a card with blanks asks for the cards that fit, and an assistant can propose what a loose slip says. They are
  samples; nothing in the toolkit has changed for them.
- **A recognizer takes a kind** (#714). `(recognizer #rx"#[0-9]+" matter-kind #:key number-of)`: what is found in a text gets the kind's label, look-up and commands, and only the way from the letters to a key is left to say. Without `#:key` the letters are the key. Recognizers with procedures work as before.
- **Enter is faster in a long text with many list items** (#728). A new line, or one taken away, counted all items of the text again. Now they are counted from the edit to where
  the numbers are as they were. With 2,400 items in 4,000 paragraphs on pages, Enter and its frame take 5 ms, 13 before (Linux, without a window); moving an item a level in or out takes 6, 31 before.
- **A small window needs less memory for a moment after it opened** (#753). The clean-up a second after the start copied what was in use. Now it stays where it is. The most that a small
  window holds is 225 MB on macOS, 264 before, 219 on Windows, 271 before, and 231 on Linux, 260 before. At rest it holds 13 MB less on Windows and 9 less on Linux.
- The windows of the three samples after old ideas, the card file, Cardstock and Fieldbook, are written in the language. In Fieldbook, Undo no longer fails when it goes back past the making of a field that is seen.

The native libraries are those of 0.75, set 21.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.76"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.76"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed. It ran twice. The first found that `rally/app` refused the menus that the language gives when the internal checks are on, and a test on Windows that most likely took another program's port for its own; the context menu of #754 also stayed open once more on Racket 9.0. In the second everything passed but one clean-up on Windows, where a test's folder was deleted before the web view had let go of it. That clean-up waits longer now, and Windows ran its whole part again and passed.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.75. It ran before the corrections above.
- **Speed and memory** beside 0.75, on Linux without a window: going to a card with many controls takes 18% less time, and typing and the start are as they were. In the card file, Undo takes 5.7 ms where it took 4.9, and memory is 2 to 11 MB more, as each place that changes is an element of its own. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).
- **The tests of the three samples** passed on all three systems.
- **The gallery's page of the language**, looked at in pictures, light and dark.

Not tried: the samples in real windows, by a person. Why a context menu stays open once in a while on Racket 9.0 is not known (#754). Then all that 0.75 and the versions before it list as not tried.

## 0.75, beta (30 December 2026)

**A jump through a large table shows in half the time or less, and changes made later reach everybody.** Two kinds of program may have to change a line: [docs/MIGRATION.md](docs/MIGRATION.md) names them.

- **Jumping through a large table** (#748): a frame in which every cell is new takes about 23 ms on Linux where it took 63, for some 740 texts in a window of 1440 x 900 points at scale 2. A line of plain ASCII in one font is shaped
  without a paragraph of Skia's, which looked for directions, breaks and fonts in it; its letters are in the same places. Labels of every control gain by it. On GitHub's machines it takes 20 ms for 35 on macOS and 10 for 20 on Windows. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).
- **With assistive technology switched on, a letter shows sooner** (#735, #729). A window told a screen reader about each change before it drew it. It now draws first and tells right after. In Rackmac with the same file, on Linux, the usual letter took 21 to 22 ms and takes 16 to 17, as without assistive technology. In a plain text of 180,000 characters it took 22 ms and takes 8.
- Corrected: a change that a timer, a thread or `call-soon` made reached no observer if it had been asked for inside `with-transaction`, and what was computed from it stayed as it was until something read it. The same went for everything in a window that
  was opened in a transaction, and for a transaction that was left by a jump. An observer that jumps out, or raises past the program's own `current-invoker`, no longer keeps others from hearing of the change (#750).
- Corrected: what a derived value's code starts for later, such as a timer, may set state (#750).
- Corrected: what a person does in a window that an assistant's or a script's command opened is the person's, and no longer the assistant's in a text's history and in `rally/work`. What a timer, a thread or `call-soon` does later is the person's too, as the manual said (#751).
  In the same way `(current-place)` is `#f` by then: a command that needs it later asks for it while it runs.

The native libraries are new, set 21, in the release `rally-native-0.75`. Their interface is the same, so a program that builds them from the submodule works with its old ones, and gets the faster table with `cargo build --release` in `native/rally-skia`.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.75"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.75"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed. Linux ran twice: with the internal checks on, a function that tells assistive technology broke its own contract, by what it returned. After that correction macOS and Windows ran the tests of that part again. A context menu stayed open after Escape once in the checks on Racket 9.0, and not when they were repeated (#754).
- **The new native libraries** on all six kinds of computer that they are built for: they load and draw. About 1,240 texts are shaped as by Skia's paragraph, letter by letter and pixel by pixel.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.74, with the new native libraries.
- **Speed** beside 0.74 on macOS, Windows and Linux, and **memory** on Linux: jumps are faster, everything else is as it was.
- **The gallery's pictures**, light and dark, scrolled, resized and with the other theme: each pixel is as in 0.74. The page of the language could not be compared.
- **Screen readers**: VoiceOver and NVDA on GitHub's machines and Orca on Linux say what they said before.

Not tried: jumps in a real window with a graphics card, and by a person. Then all that 0.74 and the versions before it list as not tried.

## 0.74, beta (30 December 2026)

**An assistant sees a program's windows only when the program says so.** A program that opens a door and wants it as it was has to say it, in these two lines:

```racket
(open-door shown #:window-access 'act)      ; other programs may read its windows and use what is in them; 'read lets them only look
(serve-door "Tasks" #:window-access 'act)   ; the same for the tools that an assistant gets, where the program serves them itself
```

A program with a web page window or full-text search adds a package. [docs/MIGRATION.md](docs/MIGRATION.md) has every case.

- **A door gives the requests that the program declares, and nothing else until it is told to** (#736). Reading the windows and using what is in them used to be on in every door. Now a program turns it on: `#:window-access 'read`, or `'act`
  for both. The same holds for `serve-door` and for rally-kit's switch and question, which tell the person what a client would get: the program's own requests, all that its windows show, or the use of them. **A program that opens a door today adds
  that setting**, or its clients get only its own requests. `#:act?` and `#:without` are gone.
- **The web page window and the text search come with packages of their own** (#737): `rally-web-page` and `rally-search`. The modules stay where they were; only their libraries are no longer installed with Rally. **A program that uses one adds its
  package**, by an address in Rally's repository as Rally itself. Without it, a page opens in the person's browser and a search says which package is missing. `raco rally-bundle` says so too.
- **A letter in a long formatted text shows sooner** (#735). An edit laid out every line in view again, though only one had changed. Now the others are taken over as they are, and what they look like is looked up once and not for each step. In Rackmac with a Word file of 141 pages, on Linux, the usual letter took 19 to 20 ms from the key to the screen and takes about 17; nine in ten are within 20 to 21, where it was 23. The slowest letters are as slow as before. No program has to change anything.
- **A step that changes thousands of things is joined and taken back at once** (#744). With 4,000 changed entries, joining a second step took 18 seconds and taking back the earlier of two 7; now 24 and 12 thousandths of a second. That goes for `rally/work` and for `keyed-change`. No program has to change anything.
- **Three larger samples after old ideas** (#738), in [rally-demo/old-ideas](rally-demo/old-ideas): a card file after HyperCard and Lotus Agenda; Cardstock, a HyperCard whose loose slips can become a table; and Fieldbook, a FileMaker with what-if copies of a file and formulas that work backwards. They use Rally's undo, commands, recognized names and door together. They are no part of the toolkit, and nothing in it has changed for them.
- **What belongs in Rally is written down**, in [docs/DESIGN.md](docs/DESIGN.md): the test for a new idea, and the four areas to which nothing is added.
- Private modules of the door changed, for programs that use them though they are not promised: they are named in docs/MIGRATION.md.

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.74"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.74"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed. Linux ran twice, since a new test did not compile with the internal checks on; only that test changed.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.73. New in it: the web page window and the search say what is missing without their packages, and work with them.
- **Speed and memory** beside 0.73 on Linux, without a screen: the usual letter in a formatted text takes 2.1 ms of work for 3.1, and everything else is as it was.

Not tried: how soon a letter shows on macOS and Windows (#735), where only the tests ran; a door used by a real assistant with the new setting, and the samples in a real window on macOS and Windows. Then all that 0.73 and the versions before it list as not tried.

## 0.73, beta (30 December 2026)

**Resizing and scrolling keep up with the hand.** No program has to change anything.

- **Resizing a large window** takes about a third of the time or less (#746): a step in a window of 1440 x 900 points at scale 2 took 46 to 54 ms, and takes 8 to 19. The first frame of a large window comes some 45 ms sooner, for the same reason: a new bitmap was blanked a byte at a time.
- **Scrolling a large table** (#747): sideways 11.5 ms a frame for 22, down 10 for 14. Plain text and lists scroll in two thirds of the time. A jump through a table, where every cell is new, still takes 47 ms (#748).

These times are from Linux, without a screen. On GitHub's Macs a resize step takes 4 to 11 ms for 25 to 46, and on its Windows machines 1 to 7 ms for 12 to 20; a table scrolls sideways in 6 and 4 ms a frame for 17 and 10. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.73"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.73"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.72.
- **Speed and memory** beside 0.70 on Linux, and beside 0.71 on macOS and Windows.
- **The gallery's pictures**, 103 pages, light and dark, scrolled, resized and with the other theme: each pixel is as in 0.71. The page of the language could not be compared.

Not tried: the same actions in a real window with a graphics card, and by a person. Then all that 0.72 and the versions before it list as not tried.

## 0.72, beta (30 December 2026)

**No freeze while typing soon after a very long document was opened.** A small correction, alone. No program has to change anything.

- **A letter typed soon after something large was opened no longer waits up to half a second** (#745). While 0.65 to 0.71 put Racket's full collection of memory off, Rally collected newer things itself, and once in a while the middle-aged ones, among which was the whole document. In Rackmac, with a Word file of 141 pages, one letter took 332 to 487 ms about 5 s after typing began. Now a large part waits for a pause while somebody types, and only small ones are collected. Nor can the first page typed meet the limit at which everything is collected whoever is typing.
- **What opening something large leaves goes back a second after the program rests**, if nobody has typed since, where 0.70 kept it for up to 30 s. Rackmac with that file open: 525 MB, where 0.71 kept 710.

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.72"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.72"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed. An older test of 300 menus failed in one Linux part (Racket 9.0), with one menu still open, and passed when that part ran again (#523). Tests alone changed while the round ran.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.71.
- **Every letter timed** in a small program that opens something of 60 to 340 MB and types at once, on all three systems, and in Rackmac on Linux in a real window. Then in a real window on Linux with a formatted text of 590,000 letters: 0.71 had three letters of 100 ms or more in each of three runs, the longest 313 ms, and this version none in 4,500 letters, the longest 46. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).

Not tried: Rackmac's own packaged program, where the freeze was found: here the document had aged differently, and the longest such collection took 31 ms before and 13 now. Rackmac on macOS and Windows. Then all that 0.71 and the versions before it list as not tried.

## 0.71, beta (30 December 2026)

**A whole application from its parts, by one function.** It is the second half of the application framework in the roadmap. No program has to change anything.

- **A whole application from its parts** (#734). `rally/app` has one function, `app`, that joins what a program has: its data with undo, its files or one file of its own, its commands and its view. New, Open, Save, recovery after a crash, the menus, keys and several windows come with it. There is no class to start from, and each part is handed back for what `app` doesn't do. A change is a function from the old value to the new, declared as a command, so a menu, a script and an assistant have it too. The example is `rally-demo/apps/matters.rkt`, and the gallery's page "An application from its parts".
- **A window can have a menu bar of its own**, by `open-window`'s `#:menu-bar`, so that Save and Undo are those of the window they are chosen in. `document` takes `#:recent? #f` for a file that the person doesn't know of.

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.71"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.71"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.70.
- **Speed and memory** beside 0.70, headless on Linux: the same. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).
- **The example program** in real windows on Linux.

Not tried: by a person, in a real program over days; the example in real windows on macOS and Windows. Then all that 0.70 and the versions before it list as not tried.

## 0.70, beta (30 December 2026)

**No freezes while typing in a long document.** No program has to change anything.

- **A letter no longer waits while Racket collects all memory** (#733). 0.65 put that off, but in a program with 350 MB or more in use a letter could still take 0.3 to 0.6 s:
  - when somebody opened a long document and typed on without a pause. Rally put the collection off only after the first pause; now it does from the first input on.
  - when memory held from the system had grown to a limit. Racket's memory manager takes a new block for nearly every large thing, and one small thing can hold the whole block. Now empty blocks go back while somebody types, and small things are kept from holding them. Rally made such a large thing itself, 16 MB each time it read a small file of settings; it no longer does.
  - when somebody went on typing just as a pause of 1 or 2 s was over, which Rally had taken for the collection. A long one now waits for a longer pause, up to 30 s. A short one, as in a small program, still takes a pause of a second.
- **What it costs:** a large program holds what a closed document left for longer, up to 30 s after the last input. Memory may grow by three times what Racket allows, where it was twice, before everything is collected in spite of somebody typing.

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.70"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.70"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.69.
- **From key to screen on Linux**, in Rackmac on Rally, beside 0.68. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).
- **Speed and memory** beside 0.69, headless on Linux: the same.

Not tried: freezes on macOS and Windows with a long document, in a real window. A pause of 12 to 30 s followed by typing at the very moment of the collection. A program that makes a new large thing every few letters can still
reach the limit after minutes of typing without a pause, and then has one such letter. Then all that 0.69 and the versions before it list as not tried.

## 0.69, beta (30 December 2026)

**Undo for a program's own data, with who did what.** It is the first half of the application framework in the roadmap, and useful alone. No program has to change anything.

- **Undo for a program's own data, with who did what** (#730). `rally/work` holds what a program is about as one immutable value, with the steps that led to it. A change is a function from the old value to the new; Rally finds what changed by comparing. Undo and Redo are ready for a menu, and any one step can be taken back by itself, with what came later left as it is. Undo takes back everyone's steps, an assistant's too, unless the program limits it. The gallery's page is "Undo for a program's data".
- **The steps are not in the program's file unless the program puts them there**, since whoever gets the file could read what was deleted, and by whom. `work->steps-data` gives them as plain data, `work-restart` begins with them again, and `document-save-copy!` in `rally/documents` saves a copy without them.
- **Earlier copies of a file**, for a program that saves by itself: `rally/platform/earlier-copies` keeps one a minute for the last hour, then fewer the older they are.

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.69"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.69"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.68.
- **Speed and memory** beside 0.68, headless on Linux: nothing changed. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).
- **Undo's steps in a file**: 60 random runs of changes, Undo, Redo and steps taken back, each written, read and undone to the start. 10,000 steps are written in 50 ms.

Not tried: by a person, in a real program over days. Then all that 0.68 and the versions before it list as not tried.

## 0.68, beta (30 December 2026)

**Less waiting in long texts with lists and with assistive technology, and less memory at rest.** No program has to change anything.

- **A letter in a text with many list items no longer goes over all of them** (#710). With 720 items in 237,000 characters, the work for a key falls from 3.9 to 1.9 ms on pages, and from 3.3 to 1.5 without. A new line still counts them all (#728).
- **On Linux with assistive technology switched on, a letter shows sooner** (#725). In a window of 1270 x 1000 pixels it takes 7.7 ms in a text of 390 KB, and took 10.3; in one of 180 KB it takes 16, and took 19. The shorter text is slower because all of it is told to the screen reader (#729).
- A program at rest takes less memory: a small window 205 MB for 217 on Linux and 216 for 236 on a Mac, where it had taken more since 0.54, and the gallery 295 for 330 on Linux. What a start leaves behind is now collected twice, in two pauses (#702).

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.68"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.68"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.67.
- **From key to screen on Linux** with assistive technology on and off, beside 0.66, three rounds each.
- **Memory at rest** beside 0.66: six launches each on a Mac, four and two on Linux.
- **3,000 letters without a pause**, started before the second collection and after it: no full collection came while typing.
- **Speed and memory** beside 0.67, headless on Linux. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).

Not tried: the memory on Windows, and a very large program, where the second collection is one more pause as long as the first. Then all that 0.67 and the versions before it list as not tried.

## 0.67, beta (30 December 2026)

**One correction of 0.66: a screen reader hears the number or bullet that is shown.** No program has to change anything.

- Where a program puts a prefix of its own before a list's item, with a `line-decoration`, a screen reader hears that prefix. 0.66 told it the marker that the prefix had replaced, so a line that showed "2." was read as "Bullet" (#727). A sign, or a lone "o" as word processors use it, is still read as "Bullet".
- A prefix before a line that is no item of a list is not read, as before: saying it is up to the program.

A program that announces the numbers of its items itself should stop, or they are heard twice.

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.67"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.67"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.66.
- **Real screen readers**, VoiceOver on macOS, NVDA on Windows and Orca on Linux, on items with Rally's numbers and one with a program's prefix, and on a line that is no item.

Speed and memory were not measured: the correction reads one line that is laid out already, and only in a list. Not tried: all that 0.66 and the versions before it list as not tried.

## 0.66, beta (30 December 2026)

**Corrections for people who use a screen reader, the keyboard alone or larger text.** No program has to change anything.

- **A screen reader hears what a line of a text is** as the caret comes to it: "Heading 2", or an item's number or "Bullet, level 2". This is on all three systems. A program that announced it itself can stop (#717).
- **VoiceOver on macOS reads what the caret or the focus came to before it says an announcement** made at the same moment. The announcement had made it leave the first out, so the cells of a table in a text lost their words. It also says the new name of a control that has the focus and is renamed (#716).
- **On macOS the keyboard goes on when a window closes**: to its owner, or else to the program's window used last. Before, no window had it until one was clicked (#723).
- A list or a grid with no rows tells a screen reader its `#:empty` text, and the strip of a dock's tabs has a name (#718).
- **With larger text**, the icons of buttons, lists, tabs and toolbars, check boxes, radio buttons, switches and sliders grow with it. Tabs are measured again, and a menu bar whose titles have no room goes on in a second line, also in a narrow window (#719).
- New: `#:size #f` for `image` and `icon`, which are then as large as the theme's new metric `'icon-size`. Without a size they stay at 16, whatever the text's size (#719).
- What is in a pane of a `split-pane` can be dragged, and a key that it leaves unused does not move the divider (#722).
- `default-theme` has every colour of `semantic-roles`. An element with a colour that it lacked failed when it was used before it was in a window (#720).
- A text with the focus that another one replaces raises no error (#715).

A screen reader can't go from heading to heading inside a text yet (#721).

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.66"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.66"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.65.
- **Real screen readers** read two windows before 0.65 was taken in: VoiceOver on macOS, NVDA on Windows and Orca on Linux. What they said was read from their transcripts: headings, items, the cells of a table in a text, a renamed button and an empty list.
- **The keyboard after a window closes**, with real windows on macOS, without the correction, where it failed, and with it.
- **Text at 100% and 200%** in pictures of a small window, light and dark.
- **Speed and memory** beside 0.64 on one Linux machine, before 0.65 was taken in: typing goes as fast, and 0.1 MB more is in use at rest. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).

Not tried: a person who works with a screen reader, Narrator, and a menu bar in two lines on Windows. Then all that 0.65 and the versions before it list as not tried.

## 0.65, beta (30 December 2026)

**Typing is smoother, most of all on Linux and in large documents.** No program has to change anything.

- **No pause of half a second in the middle of a word** (#712). Racket cleans up all of a program's memory from time to time, and in a large document that stopped a letter for 0.4 to 0.7 seconds. Rally now has it wait for the next pause in typing, of a second. How long it can wait is bounded by the memory that has piled up. This holds on macOS, Windows and Linux.
- **On Linux a window draws again only the part that changed** (#709). GTK drew the whole window for every letter. In a window of 1270 x 1000 pixels a letter of our notepad now reaches the screen in 7 ms, and took 14 with 0.64; in one of 700 x 500 in 5 ms, and took 7.
- In a document on pages with a long table, a letter no longer looks for the table once for every page that it is on (#711).
- Corrected: the pictures of a document that was closed stayed in memory until something new was drawn. They now go in the next pause (#712).

With assistive technology switched on in Linux, a letter in a long text still takes about 4 ms more (#725). In a large document with many lists, every letter still reads all of them (#710).

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.65"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.65"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.64.
- **Typing without a pause in a long Word file in Rackmac**, on Linux, with keys that the X server sent: three rounds of 1,200 letters each with 0.62 and with this code. With 0.62 there were 11 full collections while typing, and the longest letters took 0.49 to 0.73 s. With this code there was none, the longest letter took 0.14 to
  0.31 s, and the peak of memory was 14 to 132 MB lower. That was measured before 0.63 and 0.64 were merged into it, and before the last change to how GTK draws.
- **From key to screen on Linux** beside 0.64, and the start and the memory. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).
- **A window at a scale of 1, 1.25, 1.5 and 2** on X11 and Wayland, drawn, scrolled and resized; pictures at 1.25 and 1.5 were looked at.

Not tried: how rarely the collection now comes on a Mac and on Windows with a large document, a real Linux desktop with a graphics card, and GTK with its other renderers. Then all that 0.64 and the versions before it list as not tried.

## 0.64, beta (30 December 2026)

**A command is declared once, and menus, linked things, scripts and assistants all use that one declaration.** Little can break; [docs/MIGRATION.md](docs/MIGRATION.md) has it.

- **A command is declared once and works everywhere** (#706). What `command` makes goes in menus, buttons, toolbars and palettes, on things that are shown, in the scripting prompt and at the door. `#:help` says what it does and `#:gives` of which kind its result is. A script calls it with keys, as `(send 1042)`, and a door's client gets a tool from `command-door-tool`.
- **Kinds of things** (#706): `kind` says once how to tell an invoice, what to call it, and how to write one down and find it again. A command looks its things up again before it runs, so it never works on an old copy, and says so when one is gone.
- `value-need` asks for one value, as `record-need` does for a record. `command-inputs` and `command-run-with` reach a command by keys and values.
- **Who made a change is known** (#700): `(current-author)` in the program's code, `history-node-author` in a text's history, and the client's name in `history-list`. The person's Undo takes such a change back, as before.
- Changed: `command-run-on` answers an `off-because` where a command is off, and raised before (#706).
- Rally is tested with Racket 9.4 on macOS, Linux and Windows, and with 9.0, the oldest it works with, on Linux in every full round. Before, all tests ran on 9.3.

`action` stays the short way for what works on nothing in particular. A recognizer takes procedures and no kind yet (#714).

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.64"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.64"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux with Racket 9.4, on Linux also with Racket 9.0, with all of Rally's internal checks on, and with Rhombus installed. In its first run one check failed on Linux with Racket 9.0: Escape did not close the last of 300 menus. The test had left the
  keyboard to no window of its own. It now takes the keyboard first, and all of Linux passed when it ran again. That this was the cause is likely but not proven: the failure could not be brought about on another machine, in over 2,700 tries.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.63.
- **One command in a menu, on a thing, in a script and at the door**, with the thing gone, a wrong one and a command that is off, on all three systems, by the tests.
- **Speed and memory** beside 0.63 on one Linux machine: typing goes as fast, and 0.5 MB more is in use at rest. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).

Not tried: an assistant that a person really works with, using a command at the door. Then all that 0.63, 0.62, 0.60, 0.59, 0.58, 0.57, 0.56, 0.55, 0.54, 0.53, 0.52, 0.51, 0.50, 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.63, beta (29 December 2026)

**Names in a text become the things they stand for.** No program has to change anything.

- **New in `rally/objects`: `recognizer`, and `#:recognizers` on every element.** The program says which names it knows, or what a number of its own looks like, and every `text-view` and `text-area` in the element finds them in what is typed, pasted or read from a file. Such a name gets a quiet dotted line,
  and the thing's commands are in its menu, on their shortcuts and on a click with a key held down. A plain click or key stays the text's, unless the text is only read (#698).
- A name is looked for after a pause in typing, in what is in sight, on a thread of its own. It is no part of the document: it isn't saved, copied, undone or reported as a change. "Don't Link" in the menu refuses one, for as long as the view is there (#698).
- The recognizers of a program don't look into the texts of an extension, nor those of an extension into the program's (#698).
- A screen reader is told that a name is linked when the caret comes onto it (#698).
- New: the text commands `'dont-link` and `'link-again`, the style `'recognized` of a theme, and `'dotted` for the underline of a `text-style` (#698).
- The gallery has a page "Names as you type".

Fields of one line and cells of a grid recognize nothing. The program can't be told which of two people of the same name is meant: a pick by typing @ is planned (#708).

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.63"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.63"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on, and with Rhombus installed. On Windows one test of the web page window failed the first time, where the machine stood still for 0.8 s; the test now bears that, and all of Windows passed after it.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.62.
- **Names in texts**, typed, pasted, changed, refused and scrolled to, with pointer and key events made by the tests, on all three systems; and pictures of them looked at, light and dark. What a screen reader is told was read from the accessibility tree, and not heard from a real screen reader.
- **Speed and memory** beside 0.62 on one Linux machine: typing and starting go as fast, and 0.2 MB more is in use at rest. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).

## 0.62, beta (29 December 2026)

**The names that nearly every program uses are now stable, and a command that is off can say why.** There is no 0.61: its stable names came out with this version. Three changes may need a change in a program; [docs/MIGRATION.md](docs/MIGRATION.md) has them.

### Stable names

**130 names are now stable: a program that uses only these, as the manual describes them, keeps working with later versions** (#699). They are signals, windows, layout, the usual controls, lists, drawing and tests. The manual has the list under
"Stable names", with the options that are promised, and says in each section which names are stable. One is taken back only when Rally's owner decides so for that name, and the old way then works for at least a year; a fault in security is the one exception.
Everything else may still change. Nothing is called "settled" any more. Three things are put right before the promise begins, so a program that uses them has to change once:

- `choice` and `radio-group` take any values, with `#:label` for what each is shown as, and tell the value that was chosen and not its position. `#:selection` is now `#:selected`. So choices can be put in another order without a program taking the wrong one. `segmented`, of rally-kit, does the same (#699).
- `fluent-theme` is now `rally-theme`, since it makes Rally's own look, and `headless-picture` is now `window-picture`, since it also takes an open window (#699).
- A `choice` with nothing chosen goes to its first item on Down and to its last on Up. Down went to the second (#699).

### Commands that say why they are off

- **A command that is off can say why.** `#:enabled?` takes `(off-because "This invoice is already sent" #:offer reopen)` where it took `#f`: on an action, a command on things, any element, a submenu and a row of a list. The reason shows
  for a resting pointer, at a press, when the keyboard gets there, beside the row of a menu, at the caret for a shortcut, in the command palette, to a screen reader, at the door and in the scripting prompt, with a button for the step
  that would allow it. The macOS menu bar shows the reason alone, as the item's tooltip. Programs that give only a boolean go on as before. `rally` has `off-because` and its parts, `rally/element` has `element-off-because` (#697).
- A command's `#:enabled?` may be a procedure of the thing it is asked for (#697).
- The scripting prompt takes `action`s among its commands (#697).
- A long tooltip goes on in further lines, and tooltips show in dialogs too (#697).
- A list row's long detail no longer covers the label (#697).
- Changed: `text-view-refusal` answers an `off-because`, not a string (#697).

The macOS menu bar can't show the offered step, a tray menu shows no reason, and the arrow keys of a plain list pass over the rows that are off. A shortcut of several keys, such as Ctrl-X Ctrl-S, whose command is off says nothing (#713).

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.62"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.62"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on, and with Rhombus installed. All of it passed the first time.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.60.
- **Why a command is off** in menus, buttons, lists, shortcuts, the command palette and dialogs, with pointer and key events made by the tests, on all three systems; and pictures of it looked at, light and dark.
- **Speed and memory** beside 0.60 on one Linux machine: typing goes as fast, and 0.6 MB more is in use at rest. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).

Not tried: a person using a screen reader on the reasons, and the tooltip of the macOS menu bar under a real pointer. Then all that 0.60, 0.59, 0.58, 0.57, 0.56, 0.55, 0.54, 0.53, 0.52, 0.51, 0.50, 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.60, beta (29 December 2026)

**Two slowdowns are corrected: a large table whose cells all change at once, since 0.58, and typing in a long table in a text, since 0.55. So is a rare crash on Linux.** Nothing breaks.
Please update: this version also closes the rest of a gap on macOS, which the next paragraph describes.

**On macOS a program could still load a library from the folder it was started in. All versions before this one have the fault**, 0.1 to 0.59. 0.57 corrected it for the libraries that Rally itself asks the system for, and its text here said too little about macOS: one of Racket's own modules,
`ffi/unsafe/objc`, which every program made with Rally loads on a Mac, asks for a library by a name that no Mac has, and that is looked for in the current folder too. So someone who could put a file into a folder could have their code run by whoever started a program made with Rally
from there, in Terminal for example. A program opened from the Finder or the Dock starts in the system's own folder, where nobody can do that. Windows and Linux are not affected. Rally now loads that module from the system's folder, a packaged program does so before anything else, and a
test on all three systems starts programs in a folder with a library under each name that was not found. What to do: update Rally, and package programs you give to others again. A program that you run from its source and that requires `ffi/unsafe/objc`, `racket/gui` or `racket/draw` itself should
require `rally` before them.

- Corrected: a key in a cell of a long table read the whole table again, to tell a screen reader where the caret is. The words are the same, and are taken from the table as it is laid out (#694). In a table of 500 rows a key takes 5.2 ms on a Linux machine in the
  cloud, where 0.59 took 7.6.
- Corrected: many places that change at once are drawn again fast. In 0.58 and 0.59, changing every cell in sight of a scrolled table of 100 rows and 12 texts took 2.4 s on a Linux machine in the cloud, so a program with such a table stood still. It took 18 ms in 0.57
  and does again, and changing all of a list of 300 rows takes 6.3 ms for 0.57's 9.2 (#704).
- Corrected, Linux: a program could end with "invalid memory reference", very rarely, when Racket collected memory just while a window's frame was copied for GTK. Racket before 9.4 moves large memory that should stay where it is, and Rally now copies the frame in a
  way that allows for it (#696).
- A report that a grid paints rows again when it is scrolled was looked at, and there is nothing to correct: a scroll by two rows paints two. A jump of nearly a whole view takes 13 to 30% more memory than in 0.52, in the same time, as each new row's drawing is kept for the next step. A test now
  watches it (#695).

- Corrected: on Racket 9.0, 9.1 and 9.2 the install command reported an error and left out the manual. Rally itself was installed and worked (#705).

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.60"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.60"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on, and with Rhombus installed. In its first run three new files of the correction for macOS failed when each was loaded by itself, as no program does; that is corrected, and the whole
  round passed when it ran again.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.59.
- **The gap on macOS**: on a Mac, Racket's module took a library that was put into the folder. A program run from its source, a packaged one and the program it starts to decode pictures took none.
- **Speed and memory** beside 0.59 on one Linux machine, before #704 and the correction for macOS were in: a program starts as fast and takes the same memory. The figures are in [docs/BENCHMARKS.md](docs/BENCHMARKS.md).

Not tried: a packaged program of an earlier version on macOS in such a folder. Then all that 0.59, 0.58, 0.57, 0.56, 0.55, 0.54, 0.53, 0.52, 0.51, 0.50, 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.59, beta (29 December 2026)

**A program can switch to the shortcuts of Emacs, and a shortcut can be keys pressed one after the other.** The usual shortcuts of each system stay the default, and little can break; [docs/MIGRATION.md](docs/MIGRATION.md) has it.

- One switch changes the shortcuts of a whole program (#691): `(set-key-profile! emacs-key-profile)`. The system's own stay the default. The Emacs profile covers moving, the mark, cutting and pasting with the earlier cuts, undo, and Ctrl-X Ctrl-S and the like for the program's commands; menus show the keys in use. A program adds a profile of its own with `key-profile`.
- A shortcut may be keys pressed one after the other, `'(sequence (control #\x) (control #\s))`, wherever keys go: an action, an element's `#:keys`, a text's keymap. The window shows what it waits for, and Escape ends it (#691).
- `rally-kit/key-profile-picker` lets a person choose. The gallery has it on the page "Kit: pickers" (#691).
- macOS: a frame no longer waits for the graphics card to finish (#432). The program gets that time back in every frame, about 2 ms on GitHub's Macs. There, letters came to the screen no sooner. On a real graphics card it wasn't measured.

What the Emacs profile doesn't have: commands typed by name (Alt-X) and Emacs's own language. On a Mac, Option with a later key of a sequence is typed as a character. A menu's shortcut runs without ending the edit of a grid's cell, as before.

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.59"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.59"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on, and with Rhombus installed. Its first run found that Rally did not compile with those checks on, and that a check on Windows gave up when Windows ended the sizing of a window by itself.
  Both are corrected, and the whole round passed when it ran again.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.58.
- **The keys of the Emacs profile** in text views, fields, cells and menus, with key events made by the tests, on all three systems.
- **Speed and memory** beside 0.58 on one Linux machine: a program starts and typing goes as fast, and 0.8 MB more is in use at rest, for the profiles.

Not tried: a person who is used to Emacs working with the profile for a while, keyboards other than the US one with it, and #432 on a Mac with a graphics card of its own. Then all that 0.58, 0.57, 0.56, 0.55, 0.54, 0.53, 0.52, 0.51, 0.50, 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.58, beta (29 December 2026)

**One change in a long list costs a fraction of what it did.** Nothing breaks; [docs/MIGRATION.md](docs/MIGRATION.md) has two things that a program may notice.

- A scroll area with a bar laid out all that it holds twice at any change in it, and painted all of it again. Now the row that changed is laid out and painted, and no other (#686). One change and its frame, on a Linux machine in the cloud, beside 0.57:
  in a `keyed-view` of 300 rows 1.5 ms in place of 5.9, of 3,000 rows 7.7 in place of 51, of 10,000 rows 29 in place of 172. The `each` of Rally's language takes 2.0, 15 and 61 ms, in place of 6.9, 63 and 249. Where every row changes
  it takes a quarter to a third less.
- `keyed-view` and `each` look only at the items that changed when a list has the same keys in the same order, and `each` no longer makes its index anew at every change (#686).
- Corrected: a text that stood on half a pixel could get a box one pixel too narrow, and leave a faint edge behind when it moved. A half now always goes the same way. Sliders can stand a pixel higher than before (#688).
- Corrected: in a box too narrow for them, a letter, the "…" of a cut text and a scroll bar were drawn past its edge, and could stay there (#689, #688).
- Corrected: a part of a `grid` that grows kept its old height when what it holds got taller, where the row takes its height from its content (#688).
- Corrected: a line that an extension writes to its error output could come into the application's log in pieces, each as a message of its own (#692).

The filter of a large table was looked at too, and Rally has nothing to correct there: five letters over 20,000 rows take about 95 ms in plain Rally and in the language, and three quarters of that is the program's own comparison of texts.

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.58"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.58"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on, and with Rhombus installed. Its first run found the fault in the log (#692), and the round ran again with the correction. macOS and Windows passed. On Linux one test gave a menu too little time
  to close; the test is corrected, and the Linux part passed when it ran again.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.57.
- **Random layouts**, 4,000 to 16,000 after each step of the work: changed bit by bit, and compared with the same made anew, by places and by pixels. Every place was right. One picture in 6,000 differs still, by a few pixels above a text in a box of 5 pixels (#689).
- **The gallery's pages**, driven step by step beside 0.57: they draw the same but for what is named above, and less of it again. The page of Rally's language could not be compared so.
- **Speed and memory** beside 0.57 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): 0.04 MB more at rest, and two figures of memory that are higher, with their cause.

Not tried: how the faster lists feel on a person's own computer, and their speed on macOS and Windows. Then all that 0.57, 0.56, 0.55, 0.54, 0.53, 0.52, 0.51, 0.50, 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.57, beta (29 December 2026)

**A program made by `raco rally-bundle` starts sooner and takes less memory, and there is a table of records that people sort and edit.** Little can break; [docs/MIGRATION.md](docs/MIGRATION.md) has it.
Please update: this version also closes a gap that earlier ones have, which the next paragraph describes.

**A program could load a library from the folder it was started in. All versions before this one have the fault**, 0.1 to 0.56. Rally asks the system for libraries such as ICU, Enchant, libsecret and CUPS by name. Racket goes on, where the system has none of that name, to a file of that name in the
current folder. So someone who could put a file into a folder, such as a shared or a downloaded one, could have their code run by whoever started a program made with Rally from there, in a terminal for example. On Linux this held from 0.6 on for ICU even where it is
installed, as soon as a program wrote a number or a date, and for the check for a new release; for the others only where the system lacks them. On macOS, from reading the code and not from a trial, it held for ICU. (Added with 0.60: on macOS it also held for a library that one of Racket's own modules asks for, and 0.57 to 0.59 did not close that.) On Windows we know of no such case, since the system's own folder comes
first there. Rally now looks only where the system and Racket keep libraries, and a test holds that on all three systems. What to do: update Rally, and package programs you give to others again. `ffi-lib` is documented to do
this, so a program that calls it itself with a bare name should check that too.

- An application made by `raco rally-bundle` has its modules as compiled files in its folder, and no longer packed into its executable. On Linux a small one shows its first frame after about 0.55 s in place of 1.0, and takes 186 MB at rest in place of 248 (#652).
  A module that is required late, by `lazy-require` or `define-runtime-module-path-index`, is read when it is needed.
- What `(extensions #t)` adds to an application is about 55 MB on disk in place of 75, and 10 MB in a download in place of 25. An extension can now read the compiled modules of the packages that the application uses (#652).
- macOS: a window that is minimized, covered or in another space keeps only the copy of what it shows that is on the screen, and is not painted until it can be seen (#430). On GitHub's Mac that gave back 2.4 MB for a window of 1500 x 900.
- New in `rally/grid`: `record-table`, a table of records that a person sorts and edits. It takes a `define-record` declaration and a list of records, or a signal of one. A press on a heading sorts, a text that is no right value stays in its cell with what is
  wrong, a choice is picked from a menu, and `#:on-change` is told the record before and after (#678).
- `grid-view` and `data-grid` have `#:sorted` and `#:on-sort`, as `list-view` has them; `#:check-edit`, which says what is wrong with a typed text before it is an edit; and `#:choices`, for a cell that takes one of some texts. Without them nothing changes. `grid-view-commit!` now answers whether the edit is over (#678).
- Corrected: a grid's scroll thumbs could hardly be seen in the new look. They have the contrast of the other controls now, in every theme.
- The manual says that a program made with `raco exe` alone is for the computer it was made on, until `raco distribute` has put it in a folder with its libraries (#652).

The native libraries are those of 0.56, set 20.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.57"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.57"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on, and with Rhombus installed. All of it passed.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.56.
- **Speed and memory** beside 0.56 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): nothing measurably slower, and 0.1 MB more at rest.

Not tried: a packaged program on a person's own computer, on any system, and how much memory a hidden window gives back on a Mac that a person uses. Then all that 0.56, 0.55, 0.54, 0.53, 0.52, 0.51, 0.50, 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.56, beta (29 December 2026)

**A web page in a window of its own, pages side by side, and fills that only pictures had before.** Two releases of the plan that were ready together. Little can break.

- `rally/web-page`, a new module, shows a web page in a window of its own with the system's web view (#673): `open-web-page` an address, and `open-web-text` a page that the program has, such as its help. The program names the sites that the window may
  go to and hears of the others. The page has no way into the program, keeps nothing, and is held by the web view's sandbox; where a system can't show or hold it, the person's browser opens the address. A program that shows no page loads
  nothing for it. The gallery's page "A web page" shows both. This needs the new native libraries, which now have a file for it on macOS too.
- A `.deb` of a program that shows web pages asks for WebKitGTK, and brings the rule without which Ubuntu 24.04 and later let no page be held.
- **Fills and masks** (#658). A `path` can be filled by the evenodd rule (`#:rule`). A `linear-gradient` goes between any two points (`#:from`, `#:to`), a `radial-gradient` can be
  an oval, turned, with a focus (`#:radius`, `#:rotate`, `#:focus`), and both can repeat or go there and back past their ends (`#:spread`). `call-with-mask` lets a drawing show through another, by its alpha or its
  lightness. PDFs and pages printed on Windows have the same. The gallery has a page, "Fills and masks".
- **Pages side by side** (#521). A text view with `#:pages` takes `#:pages-across`: how many sheets stand in a row, or `'fit` for as many as there is room for.
- Corrected: where a row of a table is higher than a page, an edit elsewhere could move the view by up to a page (#521).

The native libraries are new, set 20, in the release `rally-native-0.56`. On Linux a program that shows web pages needs WebKitGTK, `libwebkit2gtk-4.1-0` on Ubuntu; no other program does. [docs/MIGRATION.md](docs/MIGRATION.md) has what a program may have to change.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.56"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.56"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on, and with Rhombus installed. macOS and Windows passed. On Linux two things failed that were faults of the tests and not of Rally,
  and the Linux part passed when it ran again.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.55, with the new native libraries.
- **A second reading for security** of the web page's window, with pages made to break out of it. What it found is corrected.
- **Speed and memory** beside 0.55 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): nothing measurably slower, and 0.1 MB more at rest.

Not tried: a web page's window on a person's own screen, with a screen reader or in a Flatpak, and masks on a real printer on Windows. Then all that 0.55, 0.54, 0.53, 0.52, 0.51, 0.50, 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.55, beta (29 December 2026)

**Rally has a look of its own, and six more themes to choose from** (#684). Every program looks different with it. Marc Jones chose the look from pictures of three. If you give packaged programs to others, read the next paragraph too.

**A packaged program could load a library from outside its own folder.** A program made with `raco exe` or `raco rally-bundle` and an installed Rally looked for Rally's drawing, accessibility, search and sandbox files first where they would have been on the computer it was made on. On a shared computer, another user who could create that folder could have their code run by whoever started the program. By default Windows lets users create folders in `C:\`, so it matters most there. It now uses only files that it carries or that are installed. Package your programs again with this version and give people the new ones; a computer with one user was not at risk from this. Rally run from its source is not affected.

- **The new default look:** buttons and choices are filled and have no outline, corners are rounder, and the colours are cool greys with an indigo. What is selected or switched on has a pale ground, so that only the main button is loud.
- **The person's accent colour is used only when a program asks for it**, as the look has a colour of its own: `(system-theme look #:accent (system-look-accent look))`. `#:accent` is new there.
- **Six more themes**, each light and dark: Paper, Forest, Harbor, Graphite, Berry and Classic. `fluent-theme` and `system-theme` take one as `#:family`, and `theme-families` lists them. High contrast is the same in all of them.
- **A theme of your own is a few colours.** `theme-family` takes the window, the surface, the text and an accent, for light and for dark. Rally works out the rest and moves the colours of text until they can be read (WCAG AA).
- `rally-kit/theme-picker` lets a person choose a theme from small previews. The gallery has all of them on the page "Themes" and in its View menu.
- Corrected in the look: a plain or subtle button that is switched on looks so, such as the chosen swatch of a colour picker; the highlight in a menu can be seen in dark; a button's face is as high as the button when it is stretched;
  and the scroll thumb beside a tab strip, the gap above a status bar and a toolbar's separators are drawn right.

What screen readers and live reloading still missed:

- A screen reader hears how large a table in a text is as the caret comes into it, and the row and column of each cell (#679).
- VoiceOver and NVDA hear what is wrong with a field just after one leaves it, and not only when one comes back (#679).
- VoiceOver hears a progress bar move: every tenth at most, five seconds apart, and its end (#679).
- What a person typed in a `text-view` whose `text-document` is made in the code stays when the code is loaded again, with its undo. It was lost (#659). `editor-state-extensions`, new in rally-text, gives the extensions that a state has.

Programs start:

- A program that loads Rally more than once in one process, in places or in a second namespace, could end with "cannot return to the collect-request-handler" in 0.54. A program that loads Rally once was not affected (#685).
- A program in `#lang rally` or `#lang rally/rhombus` has `rally/startup` before the rest of it is read, without a line of its own, and opens its window about a tenth of a second sooner. One that has a `configure-runtime`, in Rhombus
  `module configure_runtime ~lang ...`, keeps that instead (#681, #597).

The native libraries are those of 0.52, set 19. [docs/MIGRATION.md](docs/MIGRATION.md) has what a program may have to change.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.55"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.55"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on, and with Rhombus installed. All of it passed.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.54.
- **Real screen readers**, NVDA on Windows and VoiceOver on macOS, on the corrections for them, before they were put together with the rest.
- **Contrast** of every theme, light and dark: 53,424 pairs of a text and its ground, none below WCAG AA.
- **Speed and memory** beside 0.54 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): 2.3 MB more allocated until the first frame, as a theme works out its colours, and nothing measurably slower.

Not tried: the themes on a person's own screen, on any system. Then all that 0.54, 0.53, 0.52, 0.51, 0.50, 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.54, beta (29 December 2026)

**Large texts, tables, diagrams and pictures stay smooth, and programs start sooner.** It also corrects a crash.

- `items-move!` could end a program with "invalid memory reference" in a `mutable-items` of more than 1,024 items from which some had been taken out before: 30 of 300 random tries in 0.52 (#680). The fault is in Racket's own treelist, 9.3 and 9.4,
  so `mutable-items` and trees no longer rest on it. `mutable-items-treelist` still gives one, made when it is asked for.
- Linux: a letter typed into a window that was still is on the screen sooner, after about 9 ms in place of 24 in the demo notepad with 390 KB of text (#677).
- A large picture that has been drawn is in memory once, and not twice: thirty photographs of 1500 x 1000 take 311 MB in a small program, where they took 513 (#675). `picture-pixels` and what else reads its pixels has them read back, which takes some 4 ms for each million.
- What a large file leaves behind is given back to the system once the program has been left alone, and not only after its first window: 250 MB in place of 306 with a text of 10 MB open (#676). On Linux that takes in what C libraries have let go of.
- A grid paints only the rows that changed: one new value among 2,400 cells takes 6 ms in place of 17, and scrolling down by a row 15 in place of 22 (#644).
- A `diagram` of more than 500 parts and lines no longer holds the window while places are found for it, which took from 0.2 to several seconds for 3,000 parts. The diagram before it stays until the new one is ready, and `diagram-part-rect` gives #f for a part that has no place yet (#665).
- Opening or closing a branch of a large tree changes only its own rows: 3 ms among 100,000 open rows in place of 25 (#449).
- Six new icons for the toolbar of a text editor: `text-font`, `text-font-size`, `text-color`, `highlight`, `text-number-list` and `text-line-spacing`. `text-number-list` and `text-bullet-list` have their numbers and dots at the right in a
  right-to-left window. All icons now come from Microsoft's npm package, with outlines rounded to a hundredth of a unit.
- Programs start sooner, large ones most: the first frame of a program of 1,300 modules came about a quarter sooner on Linux and macOS, and the gallery's after 0.9 s in place of 1.2 on Linux. Until the first window has been left alone, Racket collects only what is
  new, every 32 MB, where it copied a program's code again and again (#681).
- New: `rally/startup`, which has that begin before the rest of a program is read. Put `(module configure-runtime racket/base (require rally/startup))` into the program's main file. Programs that `raco rally-new` makes have it (#681).

The native libraries are those of 0.52, set 19. [docs/MIGRATION.md](docs/MIGRATION.md) has what a program may have to change.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.54"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.54"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on, and with Rhombus installed.
  Two tests failed, one on macOS and one on Linux, that chose a completion in a list for the first of two typed letters, when the second one's list was slow to come. They now wait for the right one, and both systems ran again in full.
- **Real windows on Linux**, under X11, Weston and Sway: before 0.53 and the faster start were taken in, not after.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.53.
- **Speed and memory** beside 0.53 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): nothing measurably slower, and 0.2 MB more at rest.

Not tried: how much sooner programs start on Windows, and how long a typed letter takes to the screen on macOS and Windows. Then all that 0.53, 0.52, 0.51, 0.50, 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.53, beta (29 December 2026)

**A shorter way to write a window: the Rally language, in Racket's notation or in Rhombus's** (#597). It is an addition; a program that doesn't use it loads none of it. One change can break an older program, and it stands first.

- **Text that Rally gives a program can no longer be changed in place.** `rope->string`, and so what a field's `#:on-change` and `#:on-enter` are given, is an immutable string. `string-set!`, `string-fill!` and `string-copy!` into it now fail;
  use `string-copy` first.
- **`#lang rally`**: a program keeps `state` and describes its window as a function of it. A control follows what it reads, and one that is given a state writes to it. `derived`, `part`, `each`, `snapshot`, `signal-of` and `in-background` are its
  other forms. A misspelt option, a control without a name for a screen reader and other mistakes are shown before the program runs. It mixes with plain Racket file by file. The manual has a chapter on it, "The language", with a small
  application in three steps, the gallery has a page, and `rally-demo/language` has more programs.
- **`#lang rally/rhombus`**: the same language in Rhombus's notation, for those who would rather write without parentheses. It needs `raco pkg install rhombus-lib`, which nothing else of Rally's does. A program in it starts about 0.2 s later,
  uses about 34 MB more and is 13 MB larger when it is bundled. Files in both notations go together in one program.
- `text-field` has `#:problem`, a text that says what is wrong with what was entered, and `#:on-leave`, called when the field loses the focus.
- `focus!` on a container, such as a row with a label and a field, gives the focus to the first control in it that takes it. It gave it to the container.
- Corrected: four links in the manual's chapter on doors led nowhere in some builds.

The language is new, so its names may still change. The native libraries are those of 0.52, set 19. [docs/MIGRATION.md](docs/MIGRATION.md) has what a program may have to change.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.53"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.53"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on, and with Rhombus installed.
  On Windows one test failed that times how much an extension slows a window. It measured a very short time once; it now measures it nine times, and Windows ran again in full.
- **The language in Rhombus's notation** also on macOS and Windows, in runs of their own while it was built. The round has it on Linux only.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.52.
- **Speed and memory** beside 0.52 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): nothing measurably slower or larger.

Not tried: the language by a person who has never seen it, and a designer that edits files in it (#657). Then all that 0.52, 0.51, 0.50, 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.52, beta (29 December 2026)

**What real screen readers say has been heard and corrected, and a packaged program can be opened by a link and sign a person in through their own browser.** Two releases of the plan that were ready together.

- **Real screen readers have read Rally on each system** (#13): VoiceOver on macOS, NVDA on Windows and Orca on Linux, on GitHub's machines. A program presses the keys in two windows with most of the controls and keeps what the reader says
  (`rally-tests/screen-readers`, the workflow "screen readers"). What they showed is corrected:
  - macOS: VoiceOver no longer calls every control "collapsed", plain buttons too. It did since 0.6.
  - macOS: what VoiceOver asks for, such as a press or another row, is done at once. It could wait until the next key or click.
  - macOS: a branch that opens, a dialog's title and the chosen row of a table are told, a tab is called a tab, and choosing another row in a list with one choice no longer chooses the old one again.
  - Linux: Orca says what a choice has chosen, and whether a choice or a branch is open, and it no longer reads every list again when a dialog closes. This needs the new native libraries.
  - Linux and Windows: a row says which of how many it is, one too high until now and without the number; NVDA says how deep a row of a tree is; a grid's cell isn't read twice.
  - Everywhere: a list with columns says all of them and not only the first, and a message from before a dialog isn't said again when the dialog closes.
- Tables and styled text go to LibreOffice and back (#433), tried with LibreOffice 24.2 itself: a text with a table, merged cells, fills, lists, links and headings, as HTML and as RTF, into Writer and back, and a grid into Calc. Headings now arrive as headings
  in RTF, a grid's fills, bold and alignment arrive in Calc, and what LibreOffice gives back has no empty paragraphs or list marks that nobody wrote.
- `ask-choice` has `#:until`, a signal or an event: when the reason for a question goes, the alert goes, and the callback gets `#f`. The question of `make-door-control` about a program goes when that program does (#669).
  In a test `current-choice-answer` may give `'waiting`.
- `door-tool` has `#:needs`: a request that only reads can be kept for clients that were let in to ask or to act (#670).
- A packaged program can have links of its own (#641). `(link "notes")` in the description that `raco rally-bundle` reads makes `notes:today` open the program, or go to the one that runs, on macOS, Windows and Linux. `run-application` takes
  the same names as `#:link-schemes` and lets only proper links of those through to `#:on-link`. Notepad opens `rally-notepad:Buy%20milk` as a new note, and the gallery goes to a page with `rally-gallery:menus`.
- `rally/sign-in`, a new module, signs a person in at a service on the web through their own browser and brings the answer back to the program (#672): OAuth for programs on a computer, with PKCE. The gallery's page "Signing in and links"
  shows it with a stand-in service.
- Windows: the published libraries and a packaged program need no runtime of Microsoft's that has to be installed (#398). A packaged Notepad opened a document in its window on a Windows machine of GitHub's from whose system folder all 26 files of that runtime
  had been taken away.

The native libraries are new, set 19 (`rally-native-0.52`): AccessKit's part for Linux changed, two marked places in one of its crates (`native/rally-accesskit/vendor/README.md`).

It adds to what there is; [docs/MIGRATION.md](docs/MIGRATION.md) has the two things that a program may notice.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.52"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.52"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.51.
- **The three screen readers** on the code of their part, before the two parts were put together.
- **Links** opened by the desktop itself with packaged programs, on all three systems.
- **Speed and memory** beside 0.51 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): nothing measurably slower or larger.

Not tried: a person using a screen reader, on any system, since the transcripts say what is said and not whether it is pleasant to use; Narrator; Microsoft Word and Excel; and signing in at a real service. Orca reads a table in a text as plain lines, and a field's mistake is
said when the person comes back to the field and not as they leave it (#679). Then all that 0.51, 0.50, 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.51, beta (29 December 2026)

**Rally is easier to learn.** Three programs were built from the manual alone by AI assistants that had never seen Rally's sources, and what tripped them is corrected (#674).

- `raco rally-new NAME` makes the folder of a new program that works, with a test, a package description and what `raco rally-bundle` needs.
- The manual: the programs of "Getting started" say `(require rally)`, which is what a program of your own has to say. There are recipes for finding in a text, for a switch between light and dark, and for work that can be
  cancelled; a list of the theme's colours; and what the assistants had to find out by trying, such as that a field left empty is not checked by itself.
- `headless-picture` takes an open window of a test too.
- An element that is given a colour that its theme lacks raises an error that names the element, the option, the colours there are and the one that was probably meant. It failed inside Rally before.
- A role that no element has, given to `find`, is answered with the list of roles and the nearest one.
- Corrected: a text that had been shown in one window could not be shown in another after the first was closed.

It adds a command and removes nothing. The native libraries are those of 0.48, set 18.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.51"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.51"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. What a program written for 0.50 may have to change is there too.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.50.
- **Speed and memory** beside 0.50 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): nothing measurably slower or larger.

Not tried: the corrected manual with new authors, and the three programs by a person. The authors who built from the manual were AI assistants and not people. Then all that 0.50, 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.50, beta (29 December 2026)

**A program can run extensions that nobody vouches for.** Each runs in a program of its own in the system's sandbox. It adds two modules and one clause of `raco rally-bundle`, and removes nothing. The native libraries are those of 0.48, set 18.

- Extensions that nobody vouches for (#503). `rally/extensions` runs each in a program of its own in the system's sandbox: it has no files, no network and no other program. It shows views as data, adds commands to the menus of the
  application's linked things, and asks for what the application offers, with the requests that a door has (`door-operation`). One that hangs, floods or crashes holds up no window. `rally/extension-program` is the extension's side, and
  `rally-kit/extension-control` the person's: a switch that asks first, and a frame that says whose view it is. On Linux each extension takes about 130 MB of memory, and half a second
  to a second to start. Its memory is limited, its use of the processor isn't. The gallery's page "Extensions
  apart" shows it.
- An application made by `raco rally-bundle` can start extensions when its description says `(extensions #t)` (#668). It then carries a small Racket for them: 75 MB more on disk with Linux, 25 MB in a download. The operations' names, such as
  `door-operation`, are in `rally/extensions` as well as in `rally/door`, so that such a program needs no door.
- `raco rally-bundle` packages a program that requires Rally by its plain name, as in `(require rally)`; it had stopped with an error, in 0.49 too (#668).
- Text in which many styles overlap is put together faster.
- A view that an extension shows has at most 1,000 parts and 50,000 letters outside of its rows and editors, and its questions have to follow something that the person did. The manual's section on extensions has all limits.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.50"`. To go to it from 0.14 or later: `raco pkg update --auto "https://github.com/marctjones/rally.git#v0.50"`. From 0.13 or earlier with
`rally-platform` installed, use the command in [docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. A program written for 0.49 needs no change.

What was run on this version's code. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on. On macOS one thing failed: an extension of a packaged program did not start where Racket is installed as well. That is one line, corrected
  after the round, and the tests of packaged extensions passed on all three systems with it.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.49.
- **A packaged program with an extension**, by hand on Linux with neither Racket nor Rally to be found.
- **Pictures** of the gallery's new page, light and dark.
- **Speed and memory** beside 0.49 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): the same for a program without extensions.

Not tried: an extension used by a person or with a screen reader; what an extension costs on macOS and Windows; and all that 0.49, 0.48, 0.47, 0.44 and 0.12 list as not tried. An extension on Linux that opens a network
connection, which the system refuses, ends by itself, since Racket 9.3 fails at it.

## 0.49, beta (29 December 2026)

**An error says where in the program its cause is, and whose code was at fault.** It adds four names and removes none. The native libraries are those of 0.48, set 18.

- When a constructor refuses a value, the error says the line that called it: `called at: notes.rkt:14:2`. Every element remembers that line, so a later error about it says `made at`, and so do the report of a callback that
  failed and `element-sources`, also in a program that is not loaded for development. A control that is called with a wrong number of arguments says so by its name.
- The report of a failed call says at whose code the fault lies when that isn't the code that was called. A value that a control refuses, from a signal, is the fault of the code that set the signal. `fault-owner` and `failure-fault` give the
  answer to a program, and the bar and `look-inside` of `rally-kit` show it.
- `value-for-owner` and `value-from-owner` of `rally/owners` put a value between the program and an extension under a contract, and an error names the side that broke it.
- What it can't tell: a value that another thread posted to a signal counts as the program's. And what a program's procedure raises while an extension calls it counts as the extension's, unless there is such a contract between them.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.49"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.49"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. A program written for 0.48 needs no change, unless it counts on what [docs/MIGRATION.md](docs/MIGRATION.md) lists.

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.47, since 0.48 was not out yet.
- **Pictures** of the gallery's new example, light and dark.
- **Speed and memory** beside 0.48 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): the start and typing take as long, with 0.7 MB more allocated until the first frame and 0.2 MB more at rest.

Not tried: the update from 0.48; the new lines of a report read by a person in a large program or with a screen reader; and all that 0.48, 0.47, 0.44 and 0.12 list as not tried.

## 0.48, beta (29 December 2026)

**Step back through what a program did, and four corrections.** The inspector lists each step, says why an element changed, and shows an earlier state. A live code change can be undone. Long documents with pictures print without
filling the memory. It adds names and breaks almost nothing. The native libraries are new, set 18.

For a program that is being written:

- The inspector's new page "Changes" lists what a program did, step by step: what was called, each signal's value before and after, and the elements that followed. Back and Forward show an earlier state and return
  to the later one; nothing is lost by going back. The page "Why" says for an element which changes reached it. `rally/live` records from the start, and `record-changes!` in `rally/dev` does so for another program (#643).
- A live code change can be undone and done again, with `undo-code-change!`, `redo-code-change!` and `code-changes` in `rally/dev`, or in the inspector. The files stay as they are (#643).

Printing and PDF:

- `pages->pdf-soon` of `rally/print` writes a PDF a page at a time while the windows go on, says how far it is and can be stopped. `print-pages!` makes its file that way on macOS and Linux, and the dialog comes when the file is whole. No more than
  one page's pictures are held, with `pages->pdf` and `write-pdf` too: 200 pages with a picture of 1275 x 1650 each take 490 MB at most, as 10 do. When a page's drawing raises, `print-pages!` no longer raises it there: `then` is called with
  `#f`, and the error is reported (#661). The gallery's page "Pages" makes a PDF so.
- `print-pages!` has `#:on-progress`: how much of the pages is drawn, for a program to show, as on macOS and Linux the dialog comes only once all are (#661).

Corrected:

- On Linux without systemd `#:memory-limit` of a worker counts the memory in use and no longer what is only reserved, and `worker-memory-limited?` says when that is what ended it (#660).
- A table that starts before the text (`'table-indent` below 0) is drawn whole (#663).
- A click between letters of two runs that overlap finds the caret that shows there (#662).
- A part of a diagram that is moved by the keys stays on its line. One of an odd height moved half a unit off at the first press (#642).

**What 0.47 corrected in the door.** 0.47 said only that the door's question to the person was made more robust. These are the faults, which a second reading of the code found. Every client needed the door's token, and none got a right that the person had refused:

- In 0.44, a client that kept saying hello and hanging up could make the question come back without end. The door now asks no more after ten in a row, and leaves half a second between two questions.
- In 0.44, a client that had sent more than 1 MB ahead was not noticed when it left: its question stayed, and others waited behind it.
- From 0.25 to 0.44, the name that a client gives itself could hold letters that nobody sees, and quotation marks, and so look like another's name or like words of the question.

A program that opens a door and asks the person should go to 0.47 or later.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.48"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.48"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. A program written for 0.47 needs no change, unless it counts on what [docs/MIGRATION.md](docs/MIGRATION.md) lists.

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on. An earlier run of the affected tests on Windows had one failure: the file for a PDF was to get Unix permissions, which Windows does not have. It is corrected.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.47.
- **The native libraries** built and loaded on all six kinds of computer.
- **Pictures** of the inspector's new pages and of the gallery's page "Pages".
- **Speed and memory** beside 0.47 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): typing takes as long, with 0.5 MB more allocated until the first frame and 0.2 MB more at rest.

Not tried: a long document printed through the system's own dialog on macOS or Linux; the inspector's two new pages by a person or with a screen reader; undoing a code change in a large program; and all that 0.47, 0.44 and 0.12 list as not tried.

## 0.47, beta (29 December 2026)

**Pictures that a text goes round, forms from one declaration, diagrams, and a running program that its developer can look into.** Three steps of the roadmap, 0.45 to 0.47, came out as one. It adds names and breaks
almost nothing. The native libraries are those of 0.44, set 17.

Documents, grids and lists:

- A picture or an element can stand at a place of its own while the text goes round it, stops above it and goes on below, or runs over or under it (#537). The character property `'floating` names it, and a text view's `#:floating` answers with a
  `floating` of `rally/editor`. It stands by its paragraph, its line, or the text or the paper of its page. In print it stands the same way: `paginate-text` and `paginate-text-soon` take `#:floating` too, and so do headers, footers and
  texts at the foot. The gallery's page "Pictures beside text" shows it.
- A grid's cell can draw what the program wants in it, such as a bar, a small chart or a colour scale behind or in place of the text (#639): `#:cell-drawing` of a grid's source, which answers with a `cell-drawing` of `rally/grid`. What is
  copied and read aloud is still the cell's text. The gallery's page "Drawings in cells" shows it.
- A list shows its items as tiles (#640): `#:tile-size` of `list-view`, a width and a height, or a signal that changes between rows and tiles. Selection, drag and drop, type-ahead and Copy work as in rows, and only the tiles in sight are
  made. The gallery's page "Tiles" shows it.

Forms and dialogs:

- `rally/records`: a record is declared once with `define-record`, which gives its struct, its checks, and the label, default and help that a person reads. The constructor refuses a value that is not right and
  names the part. `hash->record` makes one from a hash, or says what is wrong. The module loads nothing that draws (#595).
- `record-form` takes such a declaration in place of a list of fields, and shows a part's help below its control. It no longer reports a declared part's wrong value, whichever control it came from (#595).
- `ask-for-record!` asks for a record in a dialog, and `record-need` makes that something a command takes: the person points at what is on the screen, and fills in the rest (#595).
- A `number-field` may be empty: its value is `#f` until a number is typed.

Diagrams:

- Diagrams, in the new module `rally/diagram`: a program gives its things and what each leads to, and `diagram` lays them out as a graph, with lines between them, labels on the lines, four shapes and colors. A person
  chooses a part by pointer or by keys, opens its menu, and moves it; where it was put is data for the program to keep. Parts are linked to their things, so commands work on them and one can be joined to another
  by pointing. It zooms, prints, and tells a screen reader what joins a part to others. The gallery's page "Diagrams" has three (#642).

For a program that is being written:

- `value-view` of `rally-kit` shows any Racket value as a tree that opens part by part: lists, hashes, structs with their fields' names, and the program's own signals and elements (#594).
- `prompt-window` of `rally-kit` is a window beside the program with a place for Racket expressions, which run in the program while it runs, and shows each result as such a tree. `racket -l- rally-kit/prompt-window app.rkt` starts a program with one.
  `rally/prompt` is the same without a window (#474).
- When code of the program fails in a callback, `make-failure-log` keeps the failure and the program goes on. `failure-bar` of `rally-kit` tells the person, who can try again, leave it, or look inside: `look-inside` shows what failed, and the inspector
  opens on the element it came from (#656). `open-inspector` takes `#:at` for that, and `run-live` takes `#:loaded`.
- The gallery's page "Looking inside" shows the three.

For scripts and assistants:

- A program can offer requests of its own at its door, with `#:operations` of `open-door` and `door-operation`: each has a name, a description, and inputs that are checked before its code runs, given as a JSON schema or as a declared record.
  `#:without` leaves out requests of Rally's (#649).
- There is a third thing a person can allow a client, between reading and acting: to ask. Such a request puts its question to the person, and hears when the client has gone. `make-door-control` of `rally-kit` offers it.
- `serve-door` gives a model the program's own tools, with `#:tools` from `rally/door-tools`, and can have a name, a version and instructions of the program's (#649). `command-run-on` runs a declared command for such a request.
- The door's question to the person was made more robust (#649).

Not there: text on both sides of one box, text along a picture's outline, moving a box with the pointer, and room for a box in a table's cell; in diagrams, closing a branch and choosing several parts.

**For a program that uses Rally's private modules**, as Rackmac does with the door: `door-tools` in `base/door-tools.rkt` takes `#:own` and `#:without` in place of `#:act?`; the capability of an `operation` may be `'ask` too, and `visit` takes keywords.
`open-door/table` and `base/mcp.rkt` keep their form. What they were needed for is now public, in `rally/door`, `rally/door-tools` and `rally/door-mcp`.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.47"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.47"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. A program written for 0.44 needs no change, unless it has names of its own like the new ones ([docs/MIGRATION.md](docs/MIGRATION.md)).

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on. A first run of the affected tests on Windows had one failure, in a test of a diagram that expected the height of another system's
  letters. The test is corrected, and nothing else changed after the rounds on macOS and Linux.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.44.
- **Pictures** of the gallery's new pages, light and dark.
- **Speed and memory** beside 0.44 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): 0.7 MB more at rest, most of it for pictures beside text, and typing takes as long. With 150 pictures that the text goes round in 1,500 paragraphs, a key takes 1.5 to 1.8 times as long as without them.

Not tried: a printed page with pictures beside its text on paper; a screen reader with a real person on tiles, drawings or a diagram; an assistant other than the tests with a program's own tools; and all that 0.44 and 0.12 list as not tried.

## 0.44, beta (29 December 2026)

**What programs with documents need: notes at the foot of a page, headers edited in their place, many small gaps closed, and printing with real text on Windows.** Three releases of the roadmap came out as one. It adds
names and breaks nothing. The native libraries are new: set 17.

Pages:

- A text can stand at the foot of the page that a place in the document is on, and goes with that place to another page (#520). The property `'foot` on a character names it, and `page-setup` says with `#:foot`
  what stands there and with `#:foot-separator` what is above it. What does not fit goes on at the foot of the next page. What a footnote is, and its number, is the program's.
- A header, a footer or a text at the foot is edited where it stands, when the setup answers with a `margin-text` (#622): a double click on a header or a footer, a click at the foot, and Escape to go back.
  `text-view-edit-margin!`, `text-view-margin-view`, `text-view-close-margin!` and the view's `#:on-margin` are for the program. The gallery's page "Notes on pages" has both.
- Corrected: when a row that heads a table changed its height, later pages kept the old room for it; and in rare cases a page stayed empty, before a cell that two rows share and before a paragraph that is kept together.

Small gaps:

- `#:lines 'all` makes a text view as high as its text, and higher or lower as the text changes, up to its `#:max-height` (#582).
- `font-picker` of `rally-kit` chooses a size, a weight and a slant as well, when its value is a font (#588).
- A `completion` can run a procedure in place of putting text in, for a choice that asks something first (#625).
- `check-spelling` takes `#:suggestions? #f`, for a text that is only marked. On Linux 200 lines with mistakes took 11 ms in place of 617 (#518).
- The door notices when a client has gone while its request runs, and gives the request up. An `#:ask` that takes a third argument hears it too, and can take its question away. And `rally/door-mcp` can serve a model without the tool `act`, with `--read-only` or
  `#:act? #f` (#650).
- `document-stamp` says what a document's file was when it was opened or saved (#581). `document-moved!` tells a document that its file has another name now, and `document-set-close!` takes `#:ask? #f` (#482).
- `wrap-under` lets the further rows of a line start under a place in it, such as the first word of a list's item (#571).
- `element-text-range` says where in a text an element shown in it stands (#584), and `inputs-with-key` is public (#566).
- `pixels->picture` takes under half the time: 43 ms in place of 98 for 2048 by 2048 pixels on a cloud machine. With `#:stored?` it takes pixels in the form that a picture keeps, at once when the bytes are immutable (#586).
- `clipboard` of `rally/transfer` makes a clipboard of the program's own, such as one that sees each clip that is copied in the program (#517).
- The gallery's page "Text: notes" shows a note that grows, lists as they are typed, choices that act, and what was copied.

On macOS:

- Corrected: macOS could end a program that checked spelling, formatted by the person's locale or moved a file to the trash while another of its threads ran, with "Invalid or prematurely-freed autorelease
  pool" or a fault in memory (#664). Versions up to 0.43 have the fault. 0.41.2, which stands beside the main line, is 0.41.1 with only this correction.

On Windows and Linux:

- Windows prints text as text (#557): pages go to the printer as an XPS document, in the text's own fonts, so a PDF printed with "Microsoft Print to PDF" can be searched. They went as pictures of
  300 dots to the inch. A page is made and sent at a time. A font whose licence keeps it out of documents goes as outlines, and blurred shadows, letters in colours and
  shapes that are see-through together as pictures. Where Windows takes no such document, pages go as pictures, as before. The native libraries are new: set 17.
- On Windows a drop takes files that another program only promises, such as an attachment out of Outlook (#577). `drag-data-files` gives them as files, as it does on macOS.
- Notifications work from inside a Flatpak, through the desktop's portal and with no permission of their own (#570).
- `#:cursor 'none` hides the pointer over an element, for a film or a full-screen show. It is back outside the element, and under an open menu or modal window (#493).
- `keep-awake!` and `let-sleep!` in `rally/system` keep the display on, or with `#:display? #f` only the computer awake, while a program shows slides or works for long (#494). It answers `#f` on a
  desktop that has no way to do it. `(host-offers? 'keep-awake)` says so beforehand, and `headless-kept-awake` in `rally/test` tells a test what is held. The gallery's page "A show" has both.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.44"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.44"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. A program written for 0.43 needs no change, unless it reads completions or line decorations that others made ([docs/MIGRATION.md](docs/MIGRATION.md)).

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on. All of it passed.
- **The native libraries** of set 17, built and loaded on macOS (Apple silicon and Intel), Windows and Linux (both on x86-64 and ARM).
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.43.
- **Pictures** of the gallery's pages with notes, a show and the font picker, light and dark.
- **Speed and memory** beside 0.43 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): 0.9 MB more at rest, and typing takes as long. With 375 notes on 300 pages a key takes 3.3 ms in place of 2.4.

Not tried: a screen reader or an input method in a text at the edge of a page; a mail or an attachment dropped from Outlook itself, a page on paper from a Windows printer, a notification from a real Flatpak, and a display that stays on past its own timer; and all that 0.12 lists as not tried.

## 0.43, beta (29 December 2026)

**A name on the screen stays linked to the thing it stands for, and a command is declared once.** This version adds and breaks nothing. The native libraries are those of 0.42, set 16. Everything below is in the module
`rally/objects`, and the gallery's page "Linked names" shows it.

- `rally/objects`: the name of something a program works on stays linked to it wherever it shows. `#:objects` says what a text or a canvas shows, `#:object-menu` gives a right click
  what can be done with the thing under the pointer, and `ask-for-object!` lights up every one that fits, so that a person points at one. An extension may ask only for what the program
  lets it, and gets only what was chosen (#647).
- A command is declared once, with `command`: what it is called, what it takes and what it does. `#:commands`, on any element, puts it in the menu of the things it works on, on its keys and on a click;
  `command-action` makes the action for a menu bar or a palette. What it still needs, the person points at (#653).
- Where a command asks for one thing, the person may point at another that leads to it, such as an invoice for its client: `conversion` (#654).
- `hint-line` says what a click and the keys will do on what is under the pointer or has the focus. A screen reader hears the same after the name of what has the focus (#655).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.43"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.43"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. A program written for 0.42 needs no change.

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **A full round** on macOS, Windows and Linux, on Linux also with all of Rally's internal checks on. One test failed, on each system: the manual lacked an entry
  for a new internal name. With the entry written, that test ran again on all three and passed. An earlier Linux round had found a command's click handled as if it were
  a key, which is corrected.
- **The install trial** on macOS and Linux: installed as the README says, and updated from 0.42.
- **Pictures** of the gallery's page with its menu, question and list of commands, light and dark.
- **Speed and memory** beside 0.42 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): 0.3 MB more at rest, and typing takes no longer. In a grid with 2,400 linked cells in sight a `hint-line` adds 5 ms to a move of the pointer.

Not tried: a screen reader with a real person, on any system; pointing at things on a touch screen; and all that 0.12 lists as not tried.

## 0.42, beta (29 December 2026)

**This version breaks programs once, and a tool makes most of the change.** `rally` had grown to 701 names; it has 369 now, and the rest are in modules named for what they do. Besides that, some
controls went that were no part of a toolkit, and a window in use takes much less memory. The native libraries are new: set 16.

- **`rally` is smaller: 330 names moved to eight modules** (#472): `rally/grid`, `rally/dock`, `rally/documents`, `rally/print`, `rally/forms`, `rally/transfer`, `rally/system` and `rally/owners`.
  This breaks programs once. [docs/MIGRATION.md](docs/MIGRATION.md) says what is where, and `rally-tools/split-requires.rkt` changes a program's requires.
- What went, for it was no part of a toolkit or did not do what it said (#635): `#:overview?` of a text view, which read every line at each drawing; the link and heading entries in the menu of a
  styled text, with their commands; and eight names that check or show how Rally stores a text, which are in `rally-text/main`. `star-rating`, focus mode, `accent-picker` and
  `history-slider` of `rally-kit` are examples now, in `rally-demo/controls`, each a file to copy.
- An element with `#:page-break-before? #t` is the first on its page in `paginate`. The element `page-break`, which also drew a line in the window, is gone (#637).
- `time-picker` of `rally-kit` asks for the hour as the person's locale writes it: 0 to 23, or 1 to 12 with a choice of AM and PM in the locale's words (#636).
- The guide for programs that come from `racket/gui` said that the tray, notifications and printing were missing. Rally has all three, and the guide now says how each is reached (#638).
- An element made from `inputs` belongs to the owner whose code made the inputs, and no longer to whoever shows it (#645). What an extension put in another
  view's text, such as a field or a button, ran as that view's owner, or as the program where the program's own text showed it. So the paste check was told the
  wrong owner, and closing the extension did not end its callbacks. `same-inputs?` and `update-element!` tell the inputs of two owners apart.
- `choose-file` and `document` take `#:add-ending?`, which decides whether a name typed without an ending gets one (#646). Since 0.36 every such name did, so an
  editor of plain text could not save a `Makefile`. `#f` leaves names as they are typed, and a procedure is asked about each. Without it nothing changes.
- `raco rally-bundle` and `write-program-notices!` add the licence texts of the sandbox's program also when it is carried under its own name, `rally_sandbox` or
  `rally_sandbox.exe`, as one built by cargo in Rally's folder is; they were left out. A library copied from an installed package under a name without its number has the
  texts of that package, so putting a program together no longer needs Rust for it (#648).
- A window in use takes far less memory. Shaped text kept Skia's whole paragraph and the place of every letter for as long as a layout was cached; now it keeps the glyphs it
  draws, and works out the rest again when a caret or the pointer asks. After 250 screens of a large grid a window takes 365 MB on Linux in place of 562, 347 on macOS in place of 412, and 328 on Windows in place of 399 (#651). The native libraries are new: set 16.
- A program that requires `rally` alone loads less: 334 MB allocated until the first frame in place of 357, and 130 MB held by Racket at rest in place of 137. Typing takes as long as in 0.41.1 or a little less.
- On Linux GTK no longer loads OpenGL, which Rally does not use there: a small window takes 185 MB at rest in place of 225, on a machine of GitHub's. `GSK_RENDERER`, set before the program starts, still
  chooses another renderer, and then GTK loads what that one needs.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.42"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.42"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application, with the licence texts it carries. On Linux the suite once more on Rally compiled with contracts between its own modules (`RALLY_CHECKS=on`).
- The **native libraries** that are published: built and loaded on macOS, Linux and Windows, on both kinds of processor each.
- **Installing** into an empty folder and **updating** from 0.41.1, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind.
- **`split-requires.rkt`** on a copy of Rackmac's source: it changed 90 files, and all 269 that use Rally compiled. Rackmac's tests were not run.
- **Speed and memory** beside 0.41.1 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): 7 MB less at rest, and typing takes no longer.

Not tried: installing and updating on Windows; typing speed in real windows; OpenGL left out on a desktop with a graphics card; and all that 0.12 lists as not tried.

## 0.41.1, beta (29 December 2026)

**A security correction for programs with a door that asks the person** (`open-door` with `#:ask`, and `rally-kit/door-control`). Versions 0.25 to 0.41 have the fault, and updating is advised.
A program that opens no door, or one without `#:ask`, is not affected. Nothing else differs from 0.41, and the native libraries are the same, set 15.

- The person's answer was not tied firmly enough to the client it was given to. Now the door gives a client that is let in a pass, with which it comes again without a question, and any other client is asked
  about. A client still needs the door's token, which only programs of the same person can read.
- All connections that one process makes to a door under one name are one client, and lead to one question, also when they are made at the same time.

What to do: update. A program that connects with `rally/door-client` or `rally/door-mcp` changes nothing. A client that you wrote yourself takes `"pass"` from the reply to its hello and sends it in its next
hello; without it the person is asked again. The manual's section on the door says how.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.41.1"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.41.1"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number.

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs:

- On **macOS**, **Linux** and **Windows**: the full round that every release has. On Linux also with contracts between Rally's own modules (`RALLY_CHECKS=on`).
- **Installing** into an empty folder and **updating** from 0.40, on macOS and on Linux.

Not tried: an update from 0.41, which came out at the same time; an assistant's client other than Rally's own. Speed and memory were not measured again.

## 0.41, beta (29 December 2026)

Three additions: pages of one document that differ, tables closer to those of a word processor and a workbook, and more in lines and lettering. The native libraries are new: set 15.
No public name went. The style `error` looks different; [docs/MIGRATION.md](docs/MIGRATION.md) says what to look at.

- Pages that differ. A paragraph with the attribute `'section` starts a section, and `page-setup`'s `#:sections` gives each one paper, margins, a header, a footer and page numbers of its own, so
  an annex can lie on its side in the middle of a letter. `text-view-page-info` says what a page is, and a header or a footer that takes three arguments is given the same (#621).
  Windows prints a page that lies on its side turned, where the others stand; before, it made it smaller.
- A header or a footer higher than its margin moves the text of its own page and of no other, with `page-setup`'s `#:header-distance` and `#:footer-distance` (#629). Without them it is cut, as before.
  The gallery's page "Pages that differ" shows both.
- Grid cells have an indent, `#:indent` of `cell-style`, and with `#:whole?` a text that does not fit is shown as `###` and not in part, so that a number that is cut off
  does not read as another (#515).
- A grid's cell can have a mark in its corner, `cell-mark`, as one with a comment has. What it says is shown when the pointer rests on the cell, and a screen reader says it (#500).
- `cell-line` has the kind `'double` (#623).
- Cells copied from a grid are on the clipboard as an HTML table too, with their looks and merged cells, for word processors and spreadsheets. More than
  20,000 cells are copied as text only (#540).
- Tables in a text (#628): a row may say how high it is, at least or exactly (`'row-height`); a cell where its words stand (`'vertical-align`) and margins of its own; the table how far in it
  starts, or that it stands in the middle or at the end (`'table-indent`, `'table-align`); and its lines may be double, dashed or dotted. They are read from HTML and RTF and written to both.
  `table-text` takes `#:row-heights`, `#:indent` and `#:align`. The gallery's page "Tables in text" shows them.
- The faint lines that show where the cells of a table without lines are have a style of their own, the part `table-guide` of a `text-view`, in place of a share of `table-line`. They are no
  longer drawn in headers and footers (#628).
- Drawing: `stroke-path!` and `stroke-line!` take `#:dash`, `#:dash-offset` and `#:cap`, and `stroke-path!` also `#:join` and `#:miter-limit`: dashes, dots, and round, square or cut
  ends and corners, the same on the screen, in pictures and in PDFs (#491). The gallery's new page "Lines and lettering" shows them.
- Text in a drawing: a `styled-run` can be struck (`#:strike?`), raised or lowered (`#:baseline`), and underlined with a wave (`#:underline 'wavy`) in a colour of its own (`#:underline-ink`) (#492).
- `text-style` has `#:underline-color`. The style `error` is now a red wave under a word that keeps its colour, and no longer red letters, so a link or a heading with a mistake
  in it stays what it is (#519). A label and a grid's cell show a wave as a wave; it was a straight line there.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.41"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.41"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are new, set 15 (release `rally-native-0.41`).

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application, with the licence texts it carries. On Linux the suite once more on Rally compiled with contracts between its own modules (`RALLY_CHECKS=on`).
- The **native libraries** that are published: built and loaded on macOS, Linux and Windows, on both kinds of processor each.
- **Installing** into an empty folder and **updating** from 0.40, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind.
- **Page breaks**: four documents of 1,158 pages in all, with one kind of page, break where they did in 0.40, before and after typing.
- **Speed and memory** beside 0.40 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): 0.7 MB more at rest, and a key in a long document on pages takes 1 to 4% longer.

Not tried: a page on its side out of a real printer, on any system; pasting a grid's cells or a table into a word processor or a spreadsheet by a person; installing and updating on Windows; typing speed in real windows; and all that 0.12 lists as not tried.

## 0.40, beta (29 December 2026)

One addition, for programs that show views made by other code.

- `set-paste-check!`: a program that shows views made by other code decides which pastes an element takes. The check gets the element, and whether
  the person asked, by the system's key or an entry called Paste, or code did. A paste that it refuses does not read the clipboard. Without a check
  every paste is done, as before (#634, the second point of #503). The gallery's page "Views from other code" shows it.
  It asks only about pastes into elements: code that calls `request-clipboard-text` and the like reads the clipboard as before. Like owners, it guards
  against mistakes and does not stop an attacker.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.40"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.40"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.36, set 14.

What was run on this version's code; the commits after it changed only text and one check for Windows. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application, with the licence texts it carries. On Linux the suite once more on Rally compiled with contracts between its own modules (`RALLY_CHECKS=on`).
  On Windows the checks in real windows hung once, for they waited only ten seconds for the first file dialog, and passed when run again. They wait a minute now, and passed with that too (#523).
- **Installing** into an empty folder and **updating** from 0.39, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind.
- **Speed and memory** beside 0.38 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): 0.1 MB more at rest.

Not tried: a paste by a person in a real window; and all that 0.39 lists as not tried.

## 0.39, beta (29 December 2026)

One fault of 0.38. Whoever starts programs with `launch-worker` on Windows should go to this version.

- Windows: a worker's exit code is always its own. In 0.38 a worker that ended well was now and then reported with exit code 1, 5 of 400 in a test (#633).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.39"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.39"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.36, set 14.

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application, with the licence texts it carries. On Linux the suite once more on Rally compiled with contracts between its own modules (`RALLY_CHECKS=on`).
- The correction on **Windows**: 6,000 workers that end with 7, half of them with a memory limit, and each was reported with 7. That ran on a commit with the same code for workers.
- **Installing** into an empty folder and **updating** from 0.38, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind.

Speed and memory were not measured again: the change is in one function that only Windows runs, once for each worker.

Not tried: installing and updating on Windows, and all that 0.38 lists as not tried.

## 0.38, beta (28 December 2026)

Four faults: what a worker starts, long documents for the printer, tall menus on Linux, and names pushed out by fixed columns.

- Windows: what a worker of `launch-worker` started ends with the worker, however it ended. It went on before, and a program had no way to end it (#626).
- macOS: a worker keeps its memory limit when the custodian that was current at its start is shut down and the worker goes on (#626).
- Windows: a worker with a memory limit that ends at once, before it could join its Job Object, no longer makes `launch-worker` raise (#626).
- `paginate-text-soon` makes the pages of a document while the program's windows go on, says how far it is, and can be stopped. `paginate-text` holds the window until all pages are made, 1.8 s for 359 pages (#630).
- On Linux a menu that is higher than the room below its title and the room above it opens, and moves up as far as it has to. It closed at once
  before, or flickered. No popup there is higher than nine tenths of the display, for the desktop's panels (#631).
- A column of a list or tree without a width keeps 80 points, 120 in a tree, or the list's whole width where that is less. Fixed columns wider than the list left it nothing, so that no names showed; now the last ones run past the list's end (#632).
- The file manager demo's folders have their names again, and no size and date, which the list beside them shows (#632).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.38"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.38"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.36, set 14.

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application, with the licence texts it carries. On Linux the suite once more on Rally compiled with contracts between its own modules (`RALLY_CHECKS=on`).
- **Installing** into an empty folder and **updating** from 0.34, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind.
- **Speed and memory** beside 0.37 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): 0.1 MB more at rest.

Not tried: printing a long document on a real printer; a tall menu on a Linux desktop that has a panel; installing and updating on Windows; typing speed in real windows; and all that 0.12 lists as not tried.

## 0.37, beta (28 December 2026)

Smaller faults in controls. No public name went or changed; [docs/MIGRATION.md](docs/MIGRATION.md) says what to look at.

- A drag of text held at the edge of a grid's cell editor scrolls the editor's text there, as it does in a text field, and so does a sideways wheel. Only what was in sight could be reached before (#548).
- With several selections in a text view, macOS tells assistive technology each of them (`AXSelectedTextRanges`), and not only the main one. On Windows and Linux AccessKit takes one, so there it is still the main one, with
  how many there are (#563).
- A context menu that a key opened underlines the letters that choose its items, and so do its submenus (#555).
- Under the density `'touch` the two halves of a stepper stand side by side, and each is at least 40 wide and high, as are a tree's chevron and a tab's close button to press. A dock's dividers are as wide as a split pane's.
  The new metric `'touch-size` in a theme says how large (#554).
- The divider of a split pane and of a dock is one pixel wider, 7 and no longer 6: its line, and three on each side. So the box of its focus ring has a width, and a theme that draws the ring by filling its box shows it (#576).
- `text-view` takes `#:line-after-table? #f`: where the text ends with a table, the empty line below it does not show, and the caret stays in the table (#583).
- The inspector counts what a window's own frame laid out and painted, and no longer what another window did between the two (#490).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.37"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.37"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.36, set 14.

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application, with the licence texts it carries. On Linux the suite once more on Rally compiled with contracts between its own modules (`RALLY_CHECKS=on`).
- **Installing** into an empty folder and **updating** from 0.34, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind.
- The **gallery's pages** beside 0.36, 22,303 steps on 47 pages: only the pages with a divider and the one with the new checkbox differ, apart from three that differ from run to run.
- **Speed and memory** beside 0.36 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): 0.1 MB more at rest.

Not tried: the larger targets with a finger, on a real touch screen; several selections with a screen reader, on macOS; installing and updating on Windows; typing speed in real windows; and all that 0.12 lists as not tried.

## 0.36, beta (28 December 2026)

Faults in text and drawing, corrected in the native library, which is new: set 14. And faults of one system each: Windows, macOS or Linux. The first were to be 0.35; both were ready together, so there is no version 0.35.
No public name went or changed; [docs/MIGRATION.md](docs/MIGRATION.md) says what to look at.

- Signs that are both text and emoji, such as ♦ ☎ ✉ ✂ ▶ and ↔, are drawn as text in the text's own colour, unless U+FE0F follows. Before, they came out as coloured pictures when the text's font did not have them.
  U+FE0E asks for the text form of any emoji for which the system has one (#534).
- A line that begins with a tab ends inside the width it was laid out in, and `layout-line-x` says where it starts. Its text was drawn too far to the right by half of the tab (#533).
- `call-with-clip` inside a turned drawing cuts at the turned rectangle and no longer at the upright box round it (#624).
- A line that ends in tens of thousands of spaces is laid out in time that grows with their number and no longer with its square: on one cloud machine 16,000 take 6 ms, where they took 256 (#510).
- Registering a font no longer makes a new font manager each time (#488).
- The licence texts of Skia are those of what each system's library holds, with a list of it (#574).
- A packaged program also carries the notices that Racket 9.3's own licence files leave out of what is in its program: Chez Scheme's, LZ4's, Nanopass's, zlib's, DecInt's and Unicode's, and those that stand in single files. On macOS it has the licence of the small font in Skia too (#627).
- A file to save gets the ending of the name that was offered, or of the filter, when the person types a name without one, on every system. If a file of that name is there already, the person is asked first (#620).
- Printed pages can be laid out again for other paper that the person chose in the print dialog, on Windows and Linux: `print-pages!` takes `#:for-paper`. Without it they are made smaller, as before (#558).
- A window's title bar is dark with a dark theme and light with a light one, also where the system's look is the other (#575).
- Windows: a window goes on while pages are sent to the printer. A program that ends meanwhile sends the rest first (#559).
- Windows: `ask-choice` without a title shows the application's name, and no longer the name of the program's file (#585).
- Windows: a window that is opened while progress shows on the taskbar shows it too (#569).
- macOS: a file that is opened with a second copy of an application, such as the one on its disk image, is opened in the copy that runs. It was lost (#580).
- macOS: `RALLY_HIDDEN=1` keeps the print dialog off the screen too. `print-pages!` then answers as when the person cancels (#560).
- Linux: a tray icon given by name is drawn again when the desktop turns dark or light (#568).
- Linux: asking for the paper's size leaves the locale of the process alone (#95).
- The test of saved passwords uses a keychain of its own on macOS, and no longer the person's default one (#114).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.36"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.36"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are new, set 14 (release `rally-native-0.35`).

What was run on this version's code. After that only text changed, and one test file of packaging became two; all of Linux and Windows ran again with them. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application, with the licence texts it carries. On Linux the suite once more on Rally compiled with contracts between its own modules (`RALLY_CHECKS=on`).
- The **native libraries** that are published: built and loaded on macOS, Linux and Windows, on both kinds of processor each.
- **Installing** into an empty folder and **updating** from 0.34, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind.
- **Speed and memory** beside 0.34 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): 0.2 MB more at rest.

Not tried: a print dialog with somebody at it, on any system; the taskbar and the title bar looked at by a person on Windows; installing and updating on Windows; typing speed in real windows; and all that 0.12 lists as not tried.

## 0.34, beta (28 December 2026)

What a packaged program ships with, and what the documents said wrong. A packaged program that has a door needs one more line in its description; [docs/MIGRATION.md](docs/MIGRATION.md) says which.

- An application made by `raco rally-bundle` carries the licence texts of Rally, Racket and everything that is linked into Rally's native libraries, with a list of them: in `share/doc` on Linux, in the
  application's `licenses` folder on Windows and in its `Resources` on macOS. Before, it had only the Inter font's. A program that was packaged with an earlier version and given to others should be packaged again. `rally-bundle/notices` writes them for a program that is packaged in another way (#508).
- `raco rally-bundle` packs a program that can open a door only when its description says `(door #t)`, as it already did for a scripting prompt. So no application has a door that its author does not know of (#527).
- `door-read-only` is in `rally/element` as well as `rally/door`, and a program with a scripting prompt no longer loads the door (#527).
- `rally-tools/surface.rkt rewrite` keeps the form of a program's requires: what took some names of a module still takes those alone, under the names it gave them, and no require is lost (#501).
- The manuals show Rally's version and no longer Racket's (#578).
- [docs/MIGRATION.md](docs/MIGRATION.md) names the text model's old names, from before 0.1, and the new ones (#579). Comments and the design no longer point to a document that is not there (#542).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.34"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.34"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.32, set 13.

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application, with the licence texts it carries. On Linux the suite once more on Rally compiled with contracts between its own modules (`RALLY_CHECKS=on`).
- **Installing** into an empty folder and **updating** from 0.33, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind.
- **Speed and memory** beside 0.33 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): the same.

Not tried: installing and updating on Windows; typing speed in real windows; and all that 0.12 lists as not tried.

## 0.33, beta (28 December 2026)

Seven faults, of which the first lost what a person had chosen. No public name went or changed; [docs/MIGRATION.md](docs/MIGRATION.md) says what to look at.

- A settings file that cannot be read, because it was cut off or edited by hand, is kept as `settings-unread.rktd` beside the new one. Before, the next change wrote over it, and every other setting in it was lost (#489).
- `paginate-text` no longer draws the text view's scroll bar at the right edge of each page (#610).
- A selection whose text is replaced has the new text selected, as after changing the case of what is selected. Before, only a caret was left (#516).
- A grid leaves Alt with an arrow key to `#:on-key` and the program's shortcuts, as for opening a cell's list. It moved the selection (#502).
- A console that showed the end of its output goes on showing it when it is made smaller (#565).
- A door answers with the failure `too-large` when a reply would be longer than the 4 MB that a client reads of a line. Before, the client got a line that it could not read (#562).
- An error about a wrong argument of `column`, `row`, `font`, `drag-data`, `completion` or `completions` names what was called, and no longer `stack`, `new-font` or `make-completion` (#404).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.33"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.33"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.32, set 13.

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application. On Linux the suite once more on Rally compiled with contracts between its own modules (`RALLY_CHECKS=on`).
- **Installing** into an empty folder and **updating** from 0.32, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind.
- **Speed and memory** beside 0.32 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): the same, within what runs differ by.

Not tried: installing and updating on Windows; typing speed in real windows; and all that 0.12 lists as not tried.

## 0.32, beta (28 December 2026)

Faults that Rackmac found, and what it needs of pages for word processing. No public name went; [docs/MIGRATION.md](docs/MIGRATION.md) says what else to look at.

- In a text on pages, a key or a paste no longer fails with "the position is not inside the document" after a change that took text away in two paragraphs side by side, such as striking words with changes tracked (#616).
- In a table's cell that starts with a hint or an element as wide as the cell, its row is shown again, and a step up to it no longer fails with "cdr: contract violation" (#619).
- A picture from the clipboard or a drag has the scale that its bytes say, so a screenshot of a Retina screen is pasted at the size it was seen. `read-picture` and `request-picture` read it with `#:scale 'file`, and
  `write-picture` writes it (#614).
- `text-view` and `paginate-text` take `#:paragraph-space 'larger`: between two paragraphs is the larger of the space after the one and the space before the other, as Word has it, and no longer both. Two faults went with it:
  an empty line is as high as the style of its break says, and a cell's first row is no lower than its text (#531).
- `page-setup` takes `#:scale`, how many pixels of a view a point of the paper is. With 4/3 a text whose sizes are 96 to the inch, as in a word processor, is printed and made a PDF at the paper's true size, on the pages that the
  view shows (#524).
- With `#:pages`, a text view's `#:zoom` draws the sheets larger or smaller with all that is on them, and every line and page ends where it does at 1. It did nothing there before (#521).
- A table in a text can say which lines it has, how wide and in which color, and the margins in its cells: `'table-lines` and `'cell-margins` on the table's break, the four sides on a cell's, and `#:lines`, `#:margins` and
  `#:heading-rows` of `table-text`. They are drawn in the view and on pages, and go with a copy as HTML and RTF, from and to Word too. Before, every table had thin lines around each cell (#532).
- On pages, the rows that head a table (`'heading-row`) stand again at the top of each page that it goes on to, a row starts a page when its first paragraph has `'page-break-before`, and a line closes a table where a page ends in it (#521).
- A header or a footer may be a `page-line`, with a part at the left, in the middle and at the right, and an editor state, which is shown with the fonts, colors and pictures that its extensions give it (#521).
- A character with the property `'page-break` is a page break inside a paragraph: the text behind it goes on at the top of the next page, in the same paragraph, in `text-view` and `paginate-text` (#611).
- A text view as high as its text, in a scroll area or inside another text, paints and tells a screen reader of only the rows in sight, and more as it is scrolled. A key in a table of 3,000 cells shown that way takes 47 ms where it
  took 198 (#615).
- A long line with signs that are not ASCII, as the line breaks that a grid's cell editor shows, no longer takes four times as long for twice the length: pasting 12,800 lines into a cell takes 0.4 s where it took 2.2. This is in the
  native libraries, of which there is a new set, 13 (#618).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.32"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.32"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are new, set 13.

What was run on this version's code; the commit after it changed one line of a test, for which Linux ran again, and text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application. On Linux the suite once more on Rally compiled with contracts between its own modules (`RALLY_CHECKS=on`).
- **Installing** into an empty folder and **updating** from 0.31, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind. The native libraries were
  the files that are published with this version, taken before they were.
- **Speed and memory** beside 0.31 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): a window at rest holds 0.4 MB more, 1.5 MB more is allocated until the first frame, and a change on a page of the gallery takes as long as it did, within what runs differ by.

Not tried: installing and updating on Windows; typing speed in real windows; tables, headers and page breaks taken to and from a word processor by a person; and all that 0.12 lists as not tried.

## 0.31, beta (28 December 2026)

Rally's largest modules and functions are in parts. That is for whoever reads or changes Rally's code: no public name went or changed, and a program does what it did. [docs/MIGRATION.md](docs/MIGRATION.md) names
four drawing functions of an internal module that moved.

- The element tree (#599), a text in rows, with its tables, its caret and its drawing (#600), the rows of a tree (#601), the GTK and Cocoa hosts (#602, #607, #609), reading and writing HTML and RTF (#603, #604),
  described views (#605), the usual theme (#606) and a window read as text (#608) are modules of one task each.
- The foreign calls of `rally/platform/search` and `rally/platform/disk` are in private modules, as the other services' are (#543).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.31"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.31"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.29, set 12.

What was run on this version's code; the commits after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- **Old code beside new**, on Linux (#454): the gallery's 47 pages, driven by keys, pointer and wheel, drew the same and told a screen reader the same. Three pages vary from run to run in 0.30's code too, where a worker's answer
  or the order of animations decides, and vary in the same way now. On "Spreadsheet cells" the paste of a whole grid into one cell was left out, which takes a quarter of an hour in both (#618). 3,000 random texts with tables gave the
  same rows, places and drawing, 182,700 pieces of HTML and RTF the same text, and the usual theme is the same in all its 576 variants.
- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application. On Linux the suite once more on Rally compiled with contracts between its own modules (`RALLY_CHECKS=on`).
- **Installing** into an empty folder and **updating** from 0.30, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind.
- **Speed and memory** beside 0.30 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md): a change on a page takes no longer, and a window at rest holds the same. 24 more files are loaded at the start, the
  parts of what was split, which allocates 1% more until the first frame.

Not tried: the speed of real windows on a Mac; installing and updating on Windows; typing speed; and all that 0.12 lists as not tried.

## 0.30, beta (28 December 2026)

Speed and memory. No public name went or changed; [docs/MIGRATION.md](docs/MIGRATION.md) has what to look at. On Linux a small window at rest takes 202 MB of its own, where 0.29 took 346 and `racket/gui` takes 182, and
opens in 0.86 s, where it was 1.36 ([docs/BENCHMARKS.md](docs/BENCHMARKS.md)).

- A window at rest takes less memory, and the first one opens sooner: what Rally loads late no longer brings the compile-time part of all of Rally with it. On Linux a small window takes 83 MB less and opens
  about a quarter of a second sooner (#612).
- Contracts check what a program gives Rally, and no longer what one part of Rally gives another, but for calls to native code, to windows and with what comes from outside the program. Every public name keeps
  its contract. The gallery's pages take 29% less processor time to draw on Linux, with 42% less allocated. A source's `#:label` or `#:detail` and a keyed view's `#:make` that give a wrong value are named
  in the error, with the item (#490, #612).
- On Linux GTK shows Rally's windows with Cairo and no longer with OpenGL, which takes another 59 MB less where there is no graphics card. `GSK_RENDERER` in the environment still chooses (#612).
- A key in a large text whose decorations only colour no longer compares all of them: of 300,000, 68 are looked at instead of 899,998 (#530).
- A long table is read once while a text view works out how high its text is or where its pages start, no longer again for each stretch of that work (#529).
- Buttons, check boxes, switches, radio groups, dialogs and lists take as little memory to make as in 0.25 again: a label is marked for painting once, and a list keeps the height of its rows until the font or the theme changes.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.30"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.30"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.29, set 12.

What was run on this version's code; the commits after it changed only text and the limits in one test. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application. On Linux the suite once more on Rally compiled with contracts between its own modules (`RALLY_CHECKS=on`).
- **Installing** into an empty folder and **updating** from 0.29, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind.
- **Speed and memory** beside 0.29 on one Linux machine, in [docs/BENCHMARKS.md](docs/BENCHMARKS.md). On a Mac, without a window: 341 MB allocated until the first frame, where 0.28 took 406, and 141 MB held at rest, where it was 163.
- **Pictures** of the gallery's window on Linux, and of the usual controls in light and dark, are the same as 0.29's to the pixel.

Not tried: the speed of real windows on a Mac; memory with a graphics card; installing and updating on Windows; typing speed; and all that 0.12 lists as not tried.

## 0.29, beta (28 December 2026)

Corrections to 0.28, and what was added since. No public name went; [docs/MIGRATION.md](docs/MIGRATION.md) has what to look at.

What was wrong:

- Installing or updating on a Mac ends without an error and brings the manual. Since 0.25 an example in the manual asked for the Mac's own window system, which building it cannot have (#613).
- On Linux and Windows a screen reader can choose a list's rows, and add to them where several can be chosen. 0.28 told that they could be, and AccessKit offered no way (#299).
- VoiceOver is told which row of a list or a table each is, and the row and column of a cell: 0.28 counted a list's rows from 1, a tree's among their siblings and a grid's headings as a row, gave 0 for every cell, and a long list had only the rows in view (#108, #299).
- The mark of a chosen row is clear of the row's focus ring, which ran into it on Linux and Windows (#438).
- On macOS the keyboard focus ring is 3 points wide and touches the control, as AppKit's does. It is the accent at the strength that shows at 3 to 1 or better on the window, also for a light accent such as yellow. The theme's metrics `'focus-width` and `'focus-gap` say how wide a ring is and how far outside its box it starts (#437).
- Long text over empty cells: the grid lines no longer go through it, it goes on past the frozen columns' edge and from cells that have scrolled out of view, a centered one stays over its cell,
  and it stops at a merged cell and at the one being edited. A merged cell's text stays in it. A grid of many columns looks 100 columns away at most, where it read the whole row at each paint (#485).
- A cell's border is drawn once and on whole pixels, in the grid line's place, where it was drawn twice and half a pixel off; beside a merged cell all its neighbours' lines count (#484).
- A `cell-line` that names no colour has the theme's text colour. It had that of the grid's own lines, so it could not be told from them (#484).
- A cell's or label's long text is laid out only as far as it takes to find where to cut it: 60 cells of 30,000 letters open in 44 ms, where it was 933 (#512).
- Drawing a grid with merged cells asks the source once for the rows in view. A later question about a cell in those rows uses that answer (#105).
- Limits on connections to a program's door (#545).
- A door's client can run no editing command on a part marked `door-read-only` from a button or a tool bar either, and is offered no action on the rows of a list or menu there. A mark that a program sets on its own overlay stays (#526).
- In the scripting prompt, a paste that waits while the program enters something is still asked about, tabs and wide spaces count as spaces do, and the spaces that begin a new line do not (#525).
- On macOS, `check-spelling` without a language finds out the language of each text, and uses the user's first preferred language where it cannot tell (#528).
- A scroll area places its content when it scrolls, and lays the content out again only when the view or the content changes.

New:

- A tree takes `#:columns` and `#:cells`, so a file or outline view can show columns beside each name (#587).
- A styled text view's menu and `text-view-run!` set underline, strikethrough, code, a link and a heading, as they already did bold and italic (#551).
- `rally/draw` has `register-font-file!` and `font-names`, and `rally-kit` has a `font-picker` (#522, #588).
- `page-setup-dialog` chooses the paper and the margins, and `page-break` in a tree starts a new page in `paginate` (#561).
- A time is written with `format-time` in the person's locale, and `rally-kit` has a `time-picker` (#589).
- A tab dragged to a side of a dock that has no panel makes that side (#160).
- A text view with `#:overview?` shows every line beside the scroll bar, and `#:scroll-marks` marks positions on the bar (#549).
- A canvas can stroke a path, clip to a path, and turn or scale what it draws (#491).
- A suite measures start allocation and rest memory, each control's time, allocation and held memory, and each gallery page's time and allocation, the same way every time, writes those figures with the date, commit, machine and Racket version, and fails a check only against a saved budget.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.29"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.29"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are new, set 12.

What was run on this version's code; the commit after it changed only text. All of it on machines in the cloud, the Mac's part on GitHub's Macs (Apple silicon):

- On **macOS**, **Linux** and **Windows** (x86_64): the test suite, on macOS with the budgets for start, memory and controls; the tests inside the sources, `rally/platform`'s, the manual's and the native libraries' own;
  pictures of the demos; the checks in real windows; a bundled application, on macOS with its disk image and on Windows with its installer.
- **Installing** into an empty folder and **updating** from 0.28, on macOS and on Linux, with the manual; then the gallery and the applications start, and removing Rally leaves nothing behind. The native libraries were
  the files that are published with this version, taken before they were.
- **Speed and memory** beside 0.28, on one Linux machine without a window: 412.6 MB allocated until the first frame (411.4), 157.2 MB at rest (156.8), and the same start time. A scroll area's step allocates 459 KB, where it
  was 1,572, and takes about a third of the time; a grid with long texts and borders 1,417 KB, where it was 4,097, and about half the time. The controls that were measured again take the same time within 5%.

Not tried: installing and updating on Windows; typing speed; what is new here by a person or with a screen reader; and all that 0.12 lists as not tried.

## 0.28, beta (26 December 2026)

What was planned as 0.26 to 0.28, which were ready together, so there are no versions 0.26 and 0.27. No public name went; [docs/MIGRATION.md](docs/MIGRATION.md) has what to look at.

- A grid cell whose style has `#:overflow?` and does not wrap lets long text run over empty neighbours, up to the next cell with content (#485).
- A grid cell's style can give it borders: `#:border` is a `cell-border` of `cell-line`s, whose width and colour come from the theme when they name none (#484).
- On macOS a compact control is 28 high, Apple's default, and the focus ring is the accent's (#437).
- A list or a tree has a ground and a thin border, and a line under its column headings. A disabled accent button keeps a disabled accent ground. A check box's focus ring has rounded corners, a little away from its text. The gallery's Motion page follows the window's scheme, and the Themes page shows the macOS sizes (#438).
- Cocoa tells that several rows can be chosen, reports the chosen rows, and lets assistive technology add a row or take it away (#299).
- A column heading's sort direction is told to Cocoa and to AccessKit (#287).
- Cocoa answers a table's rows, columns, those in view, their index ranges and the chosen cells (#108).
- A closable tab shows its close button to assistive technology, and Cocoa and AccessKit can ask to close it (#158).
- A list's rows take their pad from the theme's `list-row-pad`, and the list its `list-pad` (#471).
- A text field, a text view and a grid cell keep one composition on the editing core (#44, #471).
- The README names the public modules that 0.25 has, including `rally/live` (#542).
- A canvas with `#:on-pointer` opens its context menu, unless the action answers `#t` for that event (#486).
- On the headless host, `open-file`, `open-url`, `reveal!` and `trash!` raise when no stand-in is set (#487).
- A scroll area smaller than its scroll bar no longer raises in layout (#499).
- In the scripting prompt, an entry of several lines brought back from the history is asked about as a paste is; any vertical space, and a long run of spaces, counts as more than a person types at a glance; `text` shows a thing as `#<thing>` (#525).
- A context menu over a part marked `door-read-only` is read only, an action is refused when its element is gone, an Edit-menu command is refused when it would act on such a part, and a failed `rally/door-mcp` tool marks its message as data (#526).
- On macOS, `check-spelling` without a language uses the user's first preferred language (#528).
- `bytes->rope` accepts bytes whose first byte continues a character, replacing them unless `#:invalid 'error` is given (#538).
- A new Windows window that names no place is brought into its monitor's work area (#509).
- A packaged program on the windowless host writes a failed start to the error port and does not wait for a box (#539).
- A door takes 16 connections. A further client is told `refused` and runs no action (#545).
- The manual names a backend's capabilities, the test backend's `#:os` and `#:native-menu-bar?`, and marks the new grid-cell names as ones that may still change.
- A drawn menu bar takes its sizes from the theme when the theme has no rules for it, so a window whose look is not set still opens.
- A row under the pointer is told from a list's ground in a dark scheme.
- AccessKit asking for the tree no longer stops the window: that message names no node.
- An icon button is square on macOS, where a compact control is 28 high.
- A press held beside a scroll bar's thumb goes on until the thumb as drawn is under the pointer.
- A label in a button takes the button's look again after the button is let go, even when the button has moved out of sight.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.28"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.28"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.19.

What was run on the commit before the tagged one, which differs only in this section:

- On a cloud machine, Linux: the test suite, the tests inside the sources, `rally/platform`'s, the manual's, and the checks in real windows.
- On GitHub, **macOS** (Apple silicon), **Linux** and **Windows** (x86_64): the test suite, the tests inside the sources, `rally/platform`'s, the native libraries' own, and pictures of
  the demos; the checks in real windows; a bundled application, on macOS with its disk image and on Windows with its installer.
- **Installing** into an empty folder and updating from 0.25, on Linux.

Tried after the release: installing and updating from 0.25 on a Mac (Apple silicon), and the budgets for start, memory and controls there. Rally works after an install there, but unless `RALLY_HOST=headless` is set the install reports an error
and leaves the manual out (#613).

Not tried: installing and updating on Windows; typing speed; what is new here by a person, with a screen reader or with another word processor or spreadsheet; and all that 0.12 lists as not tried.

## 0.25, beta (25 December 2026)

What was planned as 0.22 to 0.25, which were ready together, so there are no versions 0.22, 0.23 and 0.24. No public name went; [docs/MIGRATION.md](docs/MIGRATION.md) has what to look at.

- **A prompt inside the running program** (#441): `racket -l- rally/live --prompt app.rkt` evaluates what you type in the terminal in the program's own module. `,tree`, `,find`, `,pick`, `,props` and `,source` show what the
  windows hold and number it, so that `$1` is an element in the next expression. Control-C ends an evaluation and not the program.
- **Tools for Claude Code and other assistants** (#441): `rally/door-mcp` starts a program that you are writing, reads its windows, takes pictures of them, uses them and finds the code of what they show. There is a plugin for Claude Code. The windows
  stay off your screen unless you ask to see them, and there is no tool that evaluates code in the program.
- **A door that people open** (#441): `rally-kit/door-control` has a switch, a question about each program that comes, and a sign that shows while the door is open. `open-door` has `#:ask`, and
  `door-clients` and `door-read-only` are new; `door-connect` has `#:as`. `rally-tools/door-mcp-program.rkt` makes the assistant's side a program for people who have no Racket.
- **A scripting prompt for an application's users** (#443): `rally-kit/scripting` is a console in which a person calls the commands that the application lists, in a small language with loops and procedures. It is off until the person says yes, a script can be
  stopped and has a limit for its memory, and it needs neither Racket nor its compiler in the packaged application.
- `raco rally-bundle` packs a scripting prompt only when the description says `(scripting #t)`, and refuses a program that would carry the developer's prompt (#443).
- `rally/live` no longer misses a file that was saved in the second in which the program started (#441).
- A callback in a tight loop, in a program run with `rally/live`, is always ended when it is told to, by the watchdog too; sometimes it went on (#441).
- Threads that need one part of Rally for the first time at the same moment load it once, also while `rally/live` is still loading the program;
  before, that sometimes ended the program with "cannot re-define a constant" (#441).
- The gallery has a page for the kit's two, "Kit: scripts and programs".
- **Lists that count** (#435): a paragraph's attributes `'list-marker`, `'list-format` and `'list-start`, beside `'list-level`, make numbered, lettered and Roman items on any level, such as "2.", "(b)" or "1.2". The numbers are
  not in the text: they follow every edit. A list can start at any number or go on after other text, `text-list-marker` says what an item shows, and a screen reader is told it.
- **Paragraphs** (#477) can have a line spacing, borders on each side, a background, and tab stops at the start, center, end or decimal sign of what stands there, with dots or a line before it. All of it works in
  pages and in print too. A text view's `#:zoom` makes indents, tab stops, borders and columns larger with the letters.
- Lists, borders, backgrounds, tab stops and line spacing are copied to other programs and pasted from them, as HTML and as RTF (#435, #477).
- A table whose first letter is read from the right has its first column at the right (#435).
- **Frozen columns** (#478): `#:frozen-columns` of a grid keeps its first columns in place while the others scroll, as `#:frozen-rows` does for rows, also in a grid that is described as data.
- The gallery has a page for lists and paragraphs, "Lists and layout", and its page "Spreadsheet cells" has a frozen column.
- **One editing core** (#469): a text field, a text view and the cell being edited in a grid take their keys, commands, undo and composed text from the same code, so they do the same. What was different and no longer is:
  - A word is the same everywhere: letters, digits, marks, `_` and the apostrophe. In a field `don't` and `snake_case` were several words for the keys that go or delete by a word.
  - Taking out a word is a step of its own to undo in a field and in a grid's cell, as it was in a text view.
  - In a cell with text in both directions the caret stands on the side where the last letter was typed.
  - On a Mac, Control-B and Control-F in a field go left and right as drawn, as the arrows do.
- An arrow in a password no longer stops inside an emoji made of several characters (#469).
- In a text view with text in both directions an arrow leaves a selection at the end that is drawn on that side (#469).
- In a text view with text in both directions, where arrows go as drawn, an arrow no longer jumps over two characters at a single one between two runs of the other direction, such as a digit in Hebrew (#469).
- **A grid scrolls smoothly** (#470): a notch of a mouse wheel is gone over a short while, as in a list, under a theme that moves things; a trackpad scrolls at once, as before. A theme of your own
  says so with `transition` of `'scroll` in the element style `'grid-view`. A list and a grid now scroll by the same code.
- In a list with `#:row-height 'content`, `list-view-row-rect` says where a row in view is also when the first one is out of view by less than half a pixel; it was off by the difference between that row's height and a usual one (#470).
- **A key in a long table** reads only the row it is in, not the whole table (#439). On a cloud machine with Linux, a key and its frame in a text view alone took 5.7 ms (median) in a table of 500 rows, 8.2 before;
  and 5.9 ms in one of 3,000 rows, 28 before.
- **Copy in a list and a grid** (#409): Copy, from a menu or the key, puts the rows or cells selected on the clipboard as text, those out of view too, with tabs between columns as spreadsheets take them.
  `#:copy` of `list-view` and `grid-view` gives something else or leaves Copy to the program.
- **A window as one text** (#446): `root->text` gives what a window says, a line for each thing, and where each thing is in it (`root-text-at`, `root-text-range`), with the rows in view or all of them.
  A password is never in it. The gallery has a page for it, "A window as text".
- **A picker** in the kit (#416): `picker` finds one of many things by typing, over a list, a signal, or rows that still arrive, with a second text beside a row, actions for the highlighted row, and questions
  in steps, where Backspace in the empty field goes back. `command-palette` is a picker now, with what it had; its list also scrolls, which it did not. The gallery has one over 100,000 files.
- **Pictures from strangers decoded apart** (#445): the new module `rally/pictures` has them decoded in a program of their own that the system holds in its sandbox, so that a file made to harm the decoder reaches
  neither the person's files nor the network. A program turns it on for what is pasted and dropped with `current-picture-worker`; `request-picture` reads a file that way without holding up the window.
  It works in an application made with `raco rally-bundle` too, without more to do.
  The gallery has a page for it, "Pictures from strangers".
- **An editor and a grid in a view described as data have what they left out** (#434). An editor's text can have properties, so formatting, paragraphs and tables cross and come back with each edit (`#:properties`,
  `#:styled?`, `rich-text-edited`), and Undo can be the author's, for one history of several things (`#:on-undo`). A grid takes merged cells, new rows, moved columns, and cells dragged and dropped
  (`#:merges`, `#:new-rows?`, `#:on-column-move`, `#:drag-cells`, `#:drop-cells`). The gallery's page "Views as data" shows them.
- `text-view` takes `#:on-undo`, with `#:can-undo?` and `#:can-redo?`: Undo and Redo are then the program's (#434).
- What a popup makes when it first shows is laid out with its style in that frame, not in the next (#416).
- The headings of a list's columns are told to screen readers in a list that isn't sorted by them too, and a row is read with all its cells (#446).
- A property says in one place, beside itself, what it is in a view described as data: `#:event` and `#:undescribed` in `properties` (#466). An element that shows some of its rows gives the texts of all
  with `#:row-texts` (#466).

Not in it: a tool with which a model evaluates code in the program; the developer's prompt in a window of its own (#474); a door that is reached from outside a Flatpak, whose files and network are its own.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.25"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.25"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.19.

What was run on the tagged commit:

- On GitHub, **macOS** (Apple silicon), **Linux** and **Windows** (x86_64): the test suite, the tests inside the sources, `rally/platform`'s, the native libraries' own, and pictures of the
  demos; the checks in real windows; a bundled application, on macOS with its disk image and on Windows with its installer.
- **Installing** into an empty folder and updating from 0.21, on Linux.

Not tried: typing speed on a Mac or on Windows; what is new here by a person, with a screen reader or with another word processor or spreadsheet; and all that 0.12 lists as not tried.

## 0.21, beta (25 December 2026)

Documents in pages, and the text layout that they need. The layout was to be 0.20; both were ready together, so there is no version 0.20. No public name changed;
[docs/MIGRATION.md](docs/MIGRATION.md) has three things to look at.

- **A document in pages** (#436): `#:pages`, a `page-setup`, shows a text view's document on sheets of paper, with its margins, headers and footers, and it is edited there as anywhere else.
  A page ends between rows, and not so that a single line of a paragraph, or a heading, is alone. `text-view-page-count`, `text-view-page-at`, `text-view-scroll-to-page!` and `#:on-pages`
  speak of the pages. The gallery has a page for it, "Pages".
- A paragraph can start a page, stay whole or stay with the next one: the attributes `'page-break-before`, `'keep-together` and `'keep-with-next`. Command-Return or Control-Enter, the command
  `'page-break`, starts a page at the caret, and `insert-page-break` does so for a program (#436).
- `paginate-text` prints a document on the same pages that the view shows (#436).
- `text-view-state-offset` can be below 0, where a view with pages starts in a page's margin (#436).
- **A text view's scroll bar goes by how high the text is** (#467), with its headings, wrapped paragraphs, spaces and tables, where it reckoned a row for each line. Its thumb moves evenly
  as the text scrolls, and dragged to the middle it shows the middle. Heights are measured a little at a time while nothing else happens, and an edit measures again only what it
  touched. In a text of more than a million characters the bar goes on with a guess for what was not shown yet. The gallery has a page for it, "Long text".
- A program that gives a text view a procedure as `#:decorations` keeps giving the same one while it says the same, and another one when it says something else about lines that did not change;
  the scroll bar goes by that. What is in view was always asked for again, and is.
- **The parts of a text view work on rows that stand at places** (#468), wherever those are, so that a page can be drawn and clicked in as a view is. This is inside Rally.
- The Left key no longer skips a character in a line of more than about 1,000, where two of its pieces meet (#498).
- A screen reader is told where a line is when the view is scrolled sideways (#468).
- A text view lays its text out once for a frame, not twice (#467).

Not in it: footnotes (#520); sections, headers edited in their place, a table's heading row repeated on each page, pages side by side and zoom (#521).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.21"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.21"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.19.

What was run, on macOS and for installing on the tagged commit, and on Linux and Windows on one before it, which differs only in four texts such as this one and in how long one test waits:

- On GitHub, **macOS** (Apple silicon), **Linux** and **Windows** (x86_64): the test suite, the tests inside the sources, `rally/platform`'s, the native libraries' own, and pictures of the
  demos; the checks in real windows; a bundled application, on macOS with its disk image and on Windows with its installer.
- **Installing** into an empty folder and updating from 0.19, on Linux.

And before 0.19's last correction was taken in:

- On a Mac, without windows: the budgets for starting and for controls, and the test suite, in which one test failed, for the fault that was then corrected (#511).
- Where pages start, kept from edit to edit, against laying the whole text out afresh, on random texts and edits, on Linux.
- The heights that the scroll bar goes by, against laying the whole text out afresh: 4,000 texts with 14 random edits each, on Linux.

Speed was measured on a cloud machine with Linux only, which is a rough measure (medians). In an editor with a text of 100,000 words a key and its frame took 15.5 ms where 0.19 took 18.1, and in 60,000 lines 31.7
where it took 31.1; this was before pages were built. In the text view alone, with 100,000 words on 384 pages of A4, they took about 4 ms, and 3.3 to 3.7 without pages.

Not tried: typing speed on a Mac or on Windows; the scroll bar by a person, with a mouse or a trackpad; pages by a person, on paper from a printer or with a screen reader; and all that 0.12 lists as not tried.

## 0.19, beta (25 December 2026)

A sandbox for work on files from strangers, and a security review of what Rally calls outside Racket. [docs/MIGRATION.md](docs/MIGRATION.md) has the little that a program may have to change.

- **A worker that the system holds to the files it is given** (#414): `launch-sandboxed-worker` of `rally/platform/processes` starts a program that reads and writes only what it was given, has no
  network, has no second process and gets none of this one's environment. Linux holds it with Landlock and seccomp, macOS with `sandbox-exec`, Windows with an AppContainer in a job. `sandbox-problem`
  says why a system cannot; then nothing is started.
- **A limit for text from other programs** (#440): a text of more than 20 million characters on the clipboard or in a drag is left out, in every form. `current-text-limit` sets another, or none.
  A picture's file, a settings file, a recovery copy's description and a message between two copies of a program are read no further than each may be long.
- On Windows, a text on the clipboard that another program put there without its last zero is read to its end and no further (#440).
- **The functions of `rally/text` and `rally/editor` that are the text model's have contracts** (#465): a wrong argument is named where it is given.
- An error inside the accessibility library no longer ends the program (#465).
- **A review of the foreign calls and the Rust libraries** (#440), whose findings are corrected. What could end the program: a tray icon's title with a zero character on Linux, a broken file list or
  bitmap from another program on Windows, and a line of more letters than Skia counts, now in the library as well. What could reach the wrong place: `open-url` with a `file:` address of
  another computer on Windows, a trash folder on a shared disk that someone else had made, and on Linux a printed document that others on the computer could read while it printed.
  Libraries are loaded only from where they were installed.
- **What another thread gives the interface is no longer lost on ARM processors**, as in Macs with Apple silicon (#511). What `signal-post!` set could stay unseen until something else happened in the
  program, and a `call-now` could wait for ever. Every earlier version has this fault.
- On macOS a closed window gives its memory back (#440).
- Stopping `watch-folder` on Windows no longer waits for ever when a change comes at that moment, and a name that Racket cannot read no longer ends the watching (#440).
- Pictures that are no longer used are given back sooner: the collector is told how much memory each takes (#465).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.19"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.19"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are new:
[rally-native-0.19](https://github.com/marctjones/rally/releases/tag/rally-native-0.19). A working copy that has built its own builds them again, and `native/rally-sandbox` too.

What was run on the tagged commit:

- On GitHub, **macOS** (Apple silicon), **Linux** and **Windows** (x86_64): the test suite, the tests inside the sources, `rally/platform`'s with the sandbox, the native libraries' own, and pictures
  of the demos; the checks in real windows; a bundled application, on macOS with its disk image and on Windows with its installer.
- The published **native libraries**, loaded on macOS, Linux and Windows on both kinds of processor, with the sandbox's tests on each.
- **Installing** into an empty folder and updating from 0.18, on Linux.

Not tried: a worker taken over by a real attack; the sandbox on a Linux with a kernel other than the test machines', on Windows on ARM beyond the libraries' own check, and in
a bundled application on macOS and Windows; and all that 0.12 lists as not tried. The security review was made by Claude, not by a person or an outside firm.

## 0.18, beta (25 December 2026)

Four fixes. A program has to change only where it gave an element a value that its property does not accept: see [docs/MIGRATION.md](docs/MIGRATION.md).

- **A very long line no longer ends the program** (#504). A line that is not wrapped, with more than 32,767 letters of one look, as when one is pasted into a text field, a label or a grid's
  cell, ended the whole process, unsaved work included.
- Such lines are quick to lay out in Arabic, Hebrew, Cyrillic and Greek letters and in letters with separate accents. 70,000 Arabic letters took nearly four minutes, and take about a second.
- **The wheel goes on where there is nothing to scroll** (#505): over a text view or a scroll area that shows all it has, it scrolls what is around it. One that is at its end keeps the wheel, as before.
- **`set-property!` refuses a value that the property does not accept** (#507), and says which element and which property. The window was not drawn, or not read by a screen reader, and the error named neither.
- **`raco make` of a program compiles the parts of Rally that are loaded later** (#506). A checkout compiled that way compiled Rally's drawing code again at every start, in memory, which took about 230 ms.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.18"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.18"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.12.

What was run on the tagged commit:

- On GitHub, **macOS** (Apple silicon), **Linux** and **Windows** (x86_64): the test suite, the tests inside the sources, `rally/platform`'s, the native libraries' own, and pictures of
  the demos; the checks in real windows; on macOS and Windows also a bundled application, with its disk image or installer.

And before its last change, which is to one test:

- **Installing** into an empty folder and updating from 0.17, on Linux.

Not tried: a trackpad's scroll over a text view inside another, in a real window; installing and updating on Windows; and all that 0.12 lists as not tried.

## 0.17, beta (24 December 2026)

An accessibility tree that is cheap to keep up to date, and a door that says when something changed. What a program has to change is in
[docs/MIGRATION.md](docs/MIGRATION.md): the names of the developer tools moved to `rally/dev`, and a role, a state or an action that is not in Rally's list is an error.

- **The accessibility tree is read again only where it changed** (#399). With a screen reader on, or a door in use, each change read the whole window. Another width for
  one of 10,000 boxes took 78 ms so, and takes 1.1 ms; without a reader it is 0.9 ms (Linux, headless, on a cloud machine).
  Scrolling a scroll area with thousands of elements still reads all of them, since the places of all change.
- **One list of roles, states and actions** (#462), in the manual with `role/c`, `state/c` and `action-name/c`. A word outside it is refused where it is written. A test fails for a word
  that macOS or AccessKit is neither told nor said to be spared. That found two faults, now corrected: the rows of a list box, as in a choice or a combo box, reached no screen reader as
  options, and a toggle button did not say that it can be on.
- **A control says which one it is**: `element-control`, `accessibility-node-control`, the inspector and the door give `tabs` or `checkbox`, whatever the control is made of. `checkbox?`, `tabs?` and
  others like them no longer go by the style, so they also hold for a control with a style of its own.
- **A door tells a client that asks when a window changed or closed** (#463): `door-watch!` and `door-wait`. It does not tell that a password's field was typed into, which would give
  its length away. A client that stops reading holds up nobody, and is let go when it takes nothing of its reply for 30 seconds.
- **A client whose connection to a door is lost** always gets `exn:fail:door` with the code `"closed"`. It could get the system's own error for a connection that was reset.
- Scrolling a list or a grid takes 7 to 9 KB less memory for each change; 0.15 had made it more (#459).
- **`rally/dev`** (#464) has live reload and the inspector. `rally` no longer loads them, nor the headless host that tests use.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.17"`. To go to it from 0.14 or later:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.17"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.12.

What was run on the tagged commit, on GitHub:

- **macOS** (Apple silicon), **Linux** and **Windows** (x86_64): the test suite, the tests inside the sources, `rally/platform`'s, the native libraries' own, and pictures of
  the demos; the checks in real windows, on macOS with what VoiceOver asks; on macOS and Windows also a bundled application, with its disk image or installer.

And before its last changes, which are to the door's client, to how a program without a window loads its host, and to the saved figures:

- **Installing** into an empty folder and updating from 0.16, on a Mac and on Linux.
- During the work, at every frame of the whole suite, the kept accessibility tree was compared with one made anew (#399).

Not tried: a screen reader read by a person, on any system; installing and updating on Windows; and all that 0.12 lists as not tried.

## 0.16, beta (24 December 2026)

Views from code that a program did not write, and a more exact undo. What a program may have to change is in [docs/MIGRATION.md](docs/MIGRATION.md): an invoker takes a third
argument, and `element-owner` means something else.

- **Views from other code** (#411): `make-owner` names a part of the program that its author did not write, such as an extension, and
  `owned-view` shows that part's view. What fails in it, also in its layout and its painting, costs that view and nothing else in the window. Its code reaches its own view and not the
  rest of the window or what is set for the whole program. This guards against mistakes, not against attackers. The gallery has it under
  "Views from other code".
- **The invoker is told whose code it calls** (#461): the kind of call, the name of the property or hook, the element and the owner. The hooks of an
  element type of the program's own go through it too, so one that raises while it is laid out or painted no longer costs the whole frame.
- **A call that hangs can be ended** (#412): an owner has a limit for one call, and `current-watchdog-action` says what happens when the interface
  thread is stuck, with `end-stalled-call!` to break off the call at work. Nothing is ended by itself but an owner's call over its limit.
- Undone in any order, two people's edits of one text come back exactly when they are redone, their text properties too. A property that one had set on typed text, and
  the other had taken off, could be left (#426).
- A key typed in a long undo step takes no longer than one in a short step: in a step of 12,000 characters 0.08 ms, where it took 0.59 (#427).

An element takes 16 bytes more than in 0.15.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.16"`. To go to it from 0.14 or 0.15:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.16"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.12.

What was run on a commit before the tagged one. What came after it sets the version, makes the invoker take less memory, saves the figures of what each control
costs again, and adds these lines:

- **macOS** (Apple silicon), **Linux** and **Windows** (x86_64), on GitHub: the test suite, the tests inside the sources, `rally/platform`'s, the native
  libraries' own, and pictures of the demos; the checks in real windows; on macOS and Windows also a bundled
  application, with its disk image or installer. One of 2,031 tests failed on macOS, a control's budget of memory that was passed by 0.2 percent.
- On the tagged commit: the test suite on **macOS** and **Linux**, and all of the above on **Windows**, which passed.
- **Installing** into an empty folder and updating from 0.15, on Linux and on macOS, with the version set.

The saved figures show more memory for each change of a control than before: 26 KB of it is the turn of the window's loop, which the measurement includes since 0.15.
A list, a grid and a data grid take 9 to 14 KB more than that, about 4 percent of theirs. That came with 0.15, whose parts of a painting each worked out the same
sizes again (#459), and 0.17 takes most of it back.

Not tried: installing and updating on Windows and macOS, Windows after the last changes, and all that 0.12 lists as not tried.

## 0.15, beta (24 December 2026)

Code moved inside Rally, so that it can be changed more safely. A program written for 0.14 has to change nothing, and
no public name or path is another.

- The root, the native driver, the list and the grid, each one long file until now, are folders of modules with one task each (#456, #458, #459).
  The primitives no longer require the controls: a window gives its root the menus (#457).
- The headless window of `rally/test` is a window of the driver's that draws in memory. A test goes through the same event queue and the same frames as a
  window on the screen, where it had a loop of its own before (#458).
- A menu no longer paints a second, equal frame when its rows are read again (#459).
- For those who work on Rally: `racket rally-tools/behaviour.rkt OTHER-CHECKOUT` runs the same input on every page of the gallery in two
  checkouts, and says where they first differ in what is painted, in the accessibility tree, the focus, the events or the frames (#454). The list, the
  tree, the grid and the text view pass one set of checks (#459), and 38 tests cover code that no test ran (#496, #497).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.15"`. To go to it from 0.14:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.15"`. From 0.13 or earlier with `rally-platform` installed, use the command in
[docs/MIGRATION.md](docs/MIGRATION.md) with this version's number. The native libraries are those of 0.12.

What was run on the commit before the tagged one. The last commit adds a build dependency of the manual, takes `-quiet` from the making of a disk image, corrects
the address in the notepad demo's news file, and adds these lines:

- **macOS** (Apple silicon), **Linux** and **Windows** (x86_64), on GitHub: the test suite, the tests inside the sources, `rally/platform`'s, the native
  libraries' own, and pictures of the demos; the checks in real windows on Linux and Windows; on macOS and Windows also a bundled
  application, with its disk image or installer.
- **The comparison with the code before the moves**: 39 pages of the gallery, 18,235 steps of input, headless on Linux. 38 pages gave the same, and the page of menus
  one equal frame less, as above. Drawing by the macOS and Windows hosts is not compared, only tested.
- **Installing** into an empty folder and updating from 0.14, on a Mac and on Linux.

Not tried: installing and updating on Windows, and all that 0.12 lists as not tried.

## 0.14, beta (24 December 2026)

New paths, once. A program that requires `rally`, `rally/editor`, `rally/platform/files` and the other public modules from an installed Rally has to
change nothing; one that requires Rally's files by path, or a module that was not public, does. No name is gone and nothing behaves differently.

- **New module paths** (#455): Rally is one package of real collections. The public modules are in `rally/`, everything else of the toolkit in
  `rally/private/`, a folder for each layer, and the text model, the kit and the rest are collections beside it.
  [docs/MIGRATION.md](docs/MIGRATION.md) has every old and new path, and `racket rally-tools/surface.rkt rewrite FILE ...` changes a program.
- **`rally/platform` comes with `rally`** (#455), and is no longer a package of its own. Who has `rally-platform` too updates both in one
  command, which [docs/MIGRATION.md](docs/MIGRATION.md) has.
- `rally/describe`, a description's constructors alone, is one of the public modules, in the manual and in the table of public names (#455).
- An install no longer compiles Rally's tests, demos and tools (#455).
- For those who work on Rally: a new name is internal until it is listed as public; the native libraries' numbers are in one file, which the loaders,
  the tools and the workflows read; a tag `try-manual-N` builds the manual without publishing it; and a test finds two pages of the
  manual with one name (#460).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.14"`. To go to it from an earlier one:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.14"`, or with `rally-platform` installed the command in
[docs/MIGRATION.md](docs/MIGRATION.md). The libraries are those of 0.12.

What was run on a commit before the tagged one. What came after it changes the package file of the empty `rally-platform`, a path and a time limit in
tests, and these lines:

- **macOS** (Apple silicon), **Linux** and **Windows** (x86_64), on GitHub: the test suite, the tests inside the sources, `rally/platform`'s, the
  checks in real windows, and pictures of the demos; on macOS and Windows also a bundled application, with its disk image or installer.
- **Installing** into an empty folder, on a Mac, on Linux and, with the manual, the gallery and the demos, on Windows; updating from 0.11 with `rally-platform`
  beside it, on a Mac and on Linux; updating from 0.13, with the manual, on a Mac.
- **The tool that changes a program's paths**, on copies of twelve files of a large program.

Not tried: updating on Windows, and all that 0.12 lists as not tried.

## 0.13, beta (24 December 2026)

Faster and lighter, where the measurements found the cost ([the figures](docs/BENCHMARKS.md)). A program written for 0.12 has to change nothing.

- A change to a long keyed list no longer takes time with the square of its rows: a row put first among 10,000, in a column that the window cuts short, took
  600 ms and takes 32 (#448).
- A Mac window is there sooner: a small one 416 ms after the launch, where it took 517, and a form with a list 432, where it took 526. Racket collects no garbage while
  Rally's modules run, and the code of live reloading, with what it needs of Racket's compiler, is loaded only for it (#431).
- A window at rest takes less memory on macOS: the small one about 262 MB, where it took 318, and the form 294, where it took 350. What Racket kept empty for later goes back to the
  system a second after the first window opens (#450). While it starts, a program can hold up to 110 MB more than before for a moment.
- Skia is opened when something is first drawn or measured. `rally/describe`, and a module of descriptions, load where its library is missing (#428).

**Known limits.** The goal for a window at rest was 200 MB for the small one and 230 for the form, and for the small one's start 400 ms. None of the three was reached. About 190 MB
is what Racket, its libraries and Rally's modules have in use, with no one large thing among it.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.13"`. To go to it from 0.12:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.13"`. The native libraries are those of 0.12.

What was run before the tag. The tagged commit adds only these lines and the roadmap's to the one tested on Windows; macOS and Linux were tested on the one before that, which
differs in one test:

- **macOS** (Apple silicon), **Linux** and **Windows** (x86_64), on GitHub: the test suite, the tests inside the sources, `rally-platform`'s, and the
  checks in real windows; on macOS and Windows also a bundled application, with its disk image or installer.
- **Installing** into an empty folder, with the manual, and updating from 0.12, on a Mac. On Linux both were run a little earlier, before the fixes that the first round on GitHub led to.
- **The figures** are from one Mac. On Linux and Windows neither the start nor the memory was measured.

Not tried: a program of somebody else's that sets Racket's collector itself, and what 0.12 did not try either.

## 0.12, beta (24 December 2026)

Dependable: saved work survives a power cut, known faults are gone, and the tests can be trusted. A program written for 0.11 has to
change nothing, unless it looks for the old spelling of one state: [MIGRATION.md](docs/MIGRATION.md) has it. Rally needs new
libraries, which an install or update brings.

**No lost work**

- **A document, the copy of its unsaved work and the settings are on the disk** before they take the old file's place, so a power cut no
  longer leaves an empty file (#442). A copy of unsaved work that does not say whose it is, is offered as an untitled document, where it was deleted after a day.
- **A program with no window** can keep and find copies of unsaved work, as many as it wants, with `rally/platform/recovery`, and write files
  that are whole after a power cut with `rally/platform/disk` (#415, #442).
- **A value that another thread posts to a signal** before Rally's first window is set when the window opens, and no longer waits for the next post (#473).

**What is new**

- **A grid's cell can be edited from another text** than the one it shows: `#:cell-edit-text` of `grid-source` and `items-grid-source` (#481).
- **`rally/text`** has the decorations, which only `rally/editor` had, and edits of a plain string: `edit`, `normalize-edits`, `apply-edits` and
  `map-position` (#475).
- **Word completion** in a long text (`word-completions`) reads the text after each letter without copying it (#447).

**What is fixed**

- macOS: the answer of an open or save panel or an alert could run while Racket had given up the thread, which printed "non-async in callback
  during blocking" and could have harmed memory in a program with places (#476).
- **Windows and Linux: colours that let the ground through are as strong as on macOS.** Fills, lines and shadows in one such colour were drawn
  with their transparency twice, so that black at a half was black at a quarter.
- Word completion no longer offers the end of a word that has a letter such as é or 中 in front of it, as "printer" for "éprinter", and a letter
  written with a separate accent no longer ends a word (#447).
- With a grey accent in light mode, what is selected has a darker ground, so that it is told from a row under the pointer (#421).
- The focus ring round the first or the last row of a choice's open list is whole (#423).
- A screen reader on Linux and Windows is told of a list of which several rows can be chosen, as it was of a grid. The state has one
  spelling now, `'multiselectable` (part of #299).
- The web manual can be made again: a section of `rally` and the manual of `rally/text` got the same file name, which stopped it (#387, #413).

**For those who work on Rally**

- Several documents in a window, recovery and settings have tests (#453), tests that no run started are run (#451), and rounds of tests depend less on
  the machine's load and on other working copies (#452, #408).
- `tools/component-bench.rkt` says what each control costs in elements, memory and time and which functions take it, and a test holds what does
  not depend on how busy the machine is to the figures saved, on the kind of machine they are of, a Mac (#429).
- This file is new. It holds the release notes, which were in `docs/RELEASES.md`.

**Known faults**

- Where two sources change the same text, such as two people or a person and a program, undoing the steps of both can lose a property, such as
  bold (#426). The text itself is right.
- A settings file that cannot be read, such as one that an earlier version left cut off, counts as empty, and the next setting that changes
  replaces it with that setting alone.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.12"`. To go to it from 0.11:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.12"`. The libraries are those of
[rally-native-0.12](https://github.com/marctjones/rally/releases/tag/rally-native-0.12). A working copy that has built its own builds it again:
`cargo build --release --locked` in `native/rally-skia`.

What was run on the commit before the tagged one, which adds only the libraries' new addresses and these lines:

- **macOS** (Apple silicon), **Linux** and **Windows** (x86_64), on GitHub: the test suite, the tests inside the sources, `rally-platform`'s, and the
  checks in real windows; on macOS and Windows also a bundled application, with its disk image or installer.
- **The libraries** were installed and loaded on GitHub before they were published, on macOS, Linux and Windows, each on x86_64 and ARM.

On the tagged commit: **installing** into an empty folder, with the manual, and updating from 0.11, on a Mac and on Linux.

Not tried: a real power cut, what waiting for the disk adds to a save, how long word completion holds up typing in a long text, and what a screen
reader says aloud. The real clipboard with other programs, Windows on ARM and a real graphics card on Windows or Linux
were not tried either, as in 0.11.

## 0.11, beta (24 December 2026)

What an office program needs: rich text with tables, a grid with merged and styled cells, aligned paragraphs, and the text model for a
program with no window. Rally needs new libraries, which an install or update brings. [MIGRATION.md](docs/MIGRATION.md) has what a
program written for 0.10 changes.

**What can stop a program written for 0.10**

- **A picture of more than 100 million pixels is not read** (#410). `current-picture-limit` sets another limit, or none, and `#:too-large` of
  `read-picture` tells such a picture from a file that holds none. The clipboard and drags leave one out.
- **`line-look`, `text-view-state` and `view-context` have more fields** (#363, #405). A program that matches on one of them, or makes a
  `line-look` itself, adds them.
- **New names** in `rally`, `rally/editor`, `rally/draw`, `rally/element`, `rally/test` and `rally/description` can meet those of another
  module that a program requires. No public name is gone.
- **The functions of a history check what they are given** (#413), so a wrong value raises where it is passed.
- **The look differs** (#420): selected rows, quiet buttons, tabs, and on Windows menus, dialogs and the focus ring. Tests that compare pixels change.

**What is new**

- **Rich text with tables** (#363): paragraphs with attributes, and tables in the text itself, with merged cells, Tab from cell to cell and
  whole cells selected. They are copied and pasted as HTML, RTF and text with tabs.
- **Paragraphs** are aligned left, in the middle, right or justified, with space above, below and beside them (#405). Prefixes and indents
  stand on the right in a line read from the right (#418).
- **`rally/text`** (#413) is the text model for a program with no window: texts, changes, undo for any kind of data, rich text, HTML and RTF.
- **Grids** (#105) have rows of different heights, styled cells and merged cells. How many cells a merged one covers is in its description, for
  screen readers (#419).
- **A text editor and a grid in views described as data** (#407), for an interface that code in another place sends. What a person types
  shows at once, however late that code answers.
- **Selected rows, buttons and tabs can be told for what they are** (#420), and the focus ring on Windows shows on any ground.
- **Typing was measured on Windows and Linux** (#406), on GitHub's shared machines without a graphics card. The median from key to frame is under
  16 ms in all nine scenarios: at most 11.8 ms on Windows and 7.4 on Linux. Single keys took longer. Typing in styled text slowed down with
  each key on Linux and Windows, and no longer does; Windows was not measured again. [BENCHMARKS.md](docs/BENCHMARKS.md) has the figures.

**What is fixed**

- Return or Tab could put an old completion over what was typed since (#424).
- Redo of changes joined into one step could make typed text bold that was not (#425).

**Known fault**: where two sources change the same text, such as two people or a person and a program, undoing the steps of both can lose a
property, such as bold (#426). The text itself is right. One person's undo and redo are not affected.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.11"`. To go to it from 0.10:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.11"`. The libraries are those of
[rally-native-0.11](https://github.com/marctjones/rally/releases/tag/rally-native-0.11). A working copy that has built its own builds it again:
`cargo build --release --locked` in `native/rally-skia`.

What is run on the commit before it is tagged:

- **macOS** (Apple silicon): the test suite without a window on a Mac. On GitHub's Mac the suite again, with the checks in real windows, and
  `rally-platform`'s and a bundled application's.
- **Linux** and **Windows** (x86_64, on GitHub): the test suite, `rally-platform`'s, and the checks in real windows; on Windows also an
  application with its installer.
- **Installing** into an empty folder, with the manual, and updating from 0.10, on a Mac.

The libraries were installed and loaded on GitHub before they were published, on macOS, Linux and Windows, each on x86_64 and ARM.

Not tried: tables copied to and from other programs through the real clipboard, the size limit on a TIFF from a Mac's clipboard, the benchmarks
of the tree and the grid, a shortcut of Shift with a digit or sign on a keyboard that is not a US one (#394), what a screen reader says aloud,
Windows on ARM but for loading the libraries, a real graphics card on Windows or Linux, a double click on a file in Finder (the check asks the
system to open it), and what the search's own thread costs a program that makes many small writes.

## 0.10, beta (23 December 2026)

What programs built with Rally ran into: table headings, tabs that do not fit, menu bars, and small gaps in the public interface. Two
changes can stop a program written for 0.9: [MIGRATION.md](docs/MIGRATION.md) has both.

- **`choose-file` gives paths**, not strings (#404).
- **`call-with-transaction` of `rally/platform/search` is now `call-with-sqlite-transaction`** (#404), so that a program can require that
  module and `rally` together.
- **Tables** (#107): columns are moved by dragging a heading (`#:on-column-move`), a heading has a menu (`#:column-menu`), and a line under the
  last row takes a new one (`#:on-row-add`).
- **Docks**: a strip with no room for its tabs has a button with a menu of them all (#159). `dock-tab` takes `#:edited?`, which shows a dot
  after the title for unsaved work (#404).
- **A drawn menu bar works anywhere in a window** (#86). Its menus changed with the pointer only where it was at the window's top.
- **Small gaps** (#404): a `document` says when it was saved (`#:on-saved`), `action-with` copies an action with something changed, and a text
  field with `#:on-enter` can be submitted by a script or a test (`'submit`).
- **Linux and Windows make a window's accessibility tree when a client first asks for it** (#403), as the Mac has since 0.8.
- **A key hook that a program removes is gone.** `root-remove-key-hook!` did not find the hook, which stayed. In 0.9 that also left the hook of
  `rally-kit`'s shortcut recorder behind after each recording.
- **A half-transparent element is whole again after a part of it is painted** (#397). Smooth edges in it, such as those of a turned picture,
  could come out a few shades off where the painted part ended. Where Rally draws without the GPU, a small change in a large
  half-transparent element now takes a picture of all of the element, which costs more memory and time; how much was not measured.
- **The frame benchmark has a tree and a grid** of 100,000 rows (#14). Nothing was measured with them yet.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.10"`. To go to it from 0.9:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.10"`. The libraries are still those of
[rally-native-0.8](https://github.com/marctjones/rally/releases/tag/rally-native-0.8).

What is run on the commit before it is tagged:

- **macOS** (Apple silicon): the test suite without a window on a Mac. On GitHub's Mac the suite again, with the checks in real windows, and
  `rally-platform`'s and a bundled application's.
- **Linux** and **Windows** (x86_64, on GitHub): the test suite, `rally-platform`'s, and the checks in real windows; on Windows also an
  application with its installer.
- **Installing** into an empty folder, with the manual, and updating from 0.9, on a Mac.

Not tried: the benchmarks of the tree and the grid, a shortcut of Shift with a digit or sign on a keyboard that is not a US one (#394), what a
screen reader says aloud, Windows on ARM, a real graphics card on Windows or Linux, a double click on a file in Finder (the check asks the
system to open it), and what the search's own thread costs a program that makes many small writes.

## 0.9, beta (23 December 2026)

The manual is on the web, a Mac application can be handed to other people, and two faults are fixed.

- **The manuals are published** at <https://marctjones.github.io/rally/> (#387), and as plain Markdown for a language model, starting at
  <https://marctjones.github.io/rally/llms.txt>. Each release replaces them.
- **`raco rally-bundle` seals a Mac application** (#349), so that macOS no longer calls a downloaded copy damaged. Nobody has signed it: the
  person still allows it once in System Settings. The manual's steps for signing are corrected, and still untried.
- **A file type that other applications have too stays with the one the person opens it with** on the Mac (#344). A type without a MIME type,
  so the application's own, opens in it.
- **A slow search no longer holds up the program** (#400): in `rally-platform`, each database connection makes its statements on an OS
  thread of its own. A break stops a statement that runs, and a custodian that shuts down does not wait for one.
  [MIGRATION.md](docs/MIGRATION.md) says what a program may notice.
- **Windows: two alerts opened at once as a program's first** both show (#395). One of them could fail.
- **Vulnerabilities are reported privately** on this repository's Security tab (#144).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.9"`. To go to it from 0.8:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.9"`. The libraries are still those of
[rally-native-0.8](https://github.com/marctjones/rally/releases/tag/rally-native-0.8).

What is run on the commit before it is tagged:

- **macOS** (Apple silicon): the test suite without a window on a Mac. On GitHub's Mac the suite again, with the checks in real windows, and
  `rally-platform`'s and a bundled application's.
- **Linux** and **Windows** (x86_64, on GitHub): the test suite, `rally-platform`'s, and the checks in real windows; on Windows also an
  application with its installer.
- **Installing** into an empty folder, with the manual, and updating from 0.8, on a Mac.

Not tried: Windows on ARM, a real graphics card on Windows or Linux, a double click on a file in Finder (the check asks the system to open
it), what a screen reader says aloud, and what the search's own thread costs a program that makes many small writes.

## 0.8, beta (23 December 2026)

Speed, measured; and Skia draws everything. An install brings the libraries Rally loads, built.

- **Cairo is gone** (#386). Without Skia's library Rally does not start, and the error says so. `use-drawing-backend!`, `RALLY_DRAWING` and
  the dependency on `draw-lib` went with it: [MIGRATION.md](docs/MIGRATION.md) says what a program changes.
- **Installing Rally brings its libraries** (#338, #90): Skia, and AccessKit on Linux and Windows; `rally-platform` brings SQLite. They are
  those of [rally-native-0.8](https://github.com/marctjones/rally/releases/tag/rally-native-0.8), and nothing but Racket code is compiled.
- **Measured** (#14, #26, #376), on one Mac with an M5, in a 1200x800 window at scale 2 that nobody saw: scrolling a list of 100,000 rows
  takes 1.5 ms a frame (median) with the GPU and 2.1 ms without, and its memory follows what is shown, not the rows. [BENCHMARKS.md](docs/BENCHMARKS.md)
  has the figures, the same scenes in Avalonia, and what was not measured: 4K, battery use, Linux and Windows.
- **A Mac window makes its accessibility tree when a client first asks for it** (#399). One change in a window of 10,000 boxes went from 21 ms to
  0.5. Once a screen reader has asked, a change costs what it did.
- **Slow work cannot freeze Racket when it is stopped** (#396). A program that starts parallel threads itself and shuts down their custodian
  still can: that is in Racket 9.3.
- **Screen readers on Linux and Windows get a text whole**, up to 200,000 characters, and where each character is (#307).
- **`raco rally-bundle`** makes a `.deb` beside the Flatpak (#349), and an application says in a box what failed while it started (#398).
- **Windows without Microsoft's C++ runtime**: Skia's library has it linked in (#398).
- **A described field is emptied when the program says so**, also when that comes together with its answers to what was typed. The typed text
  stayed, now and then, in a view described as data or by another place.

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.8"`. To go to it from 0.7.1:
`raco pkg update --auto "https://github.com/marctjones/rally.git#v0.8"`.

What was run on it:

- **macOS** (Apple silicon): the test suite without a window, 126 files. The checks of the Cocoa host, which open windows, were not run, so
  VoiceOver after #399 is untried. Installing it into an empty folder, with the manual, and updating from 0.7.1 both ended without an error.
- **Windows** (x86_64, on GitHub): the test suite, `rally-platform`'s, the checks in real windows, and an application with its installer.
  An install from the published libraries was tried on the commit before the version was set. Windows on ARM was not tried, nor a PC
  without Microsoft's runtime.
- **Linux**: not run before the release.

## 0.7.1, beta (22 December 2026)

- Installing Rally ends without an error, and builds its manual. In 0.7 the manual named a module of `rally-platform`, a package of its
  own, so `raco pkg install` ended with an error and without the manual unless that package was there (#340).

To install this version: `raco pkg install --auto "https://github.com/marctjones/rally.git#v0.7.1"`. This was tried on a Mac with
nothing of Rally's installed. No library code has changed since 0.7, so the test suite was not run again. The libraries are still
those of [rally-native-0.7](https://github.com/marctjones/rally/releases/tag/rally-native-0.7).

## 0.7, beta (22 December 2026)

Windows and Linux brought up to the Mac. Nearly all of what 0.6 listed as never run there has run now, and what that found is fixed.

**What to know first**

- A program written for 0.6.1 needs no change. Its pixels change on Windows and Linux.
- The libraries have to be installed again, from
  [rally-native-0.7](https://github.com/marctjones/rally/releases/tag/rally-native-0.7): the Skia fixes below are in them. Where the ones
  for 0.6.1 are installed, give the new address to `raco pkg update`. On Linux, Skia needs glibc 2.35 or later.
- Windows was tried on GitHub's machines, with the whole test suite, real windows and made-up input. Nobody has used it there by hand.
- Linux was tried on GNOME Shell 46 and KDE's KWin 5.27, in a virtual machine without a real screen or a graphics card. The whole test suite has
  not run on Linux with Skia.
- The test suite passes on a Mac with the headless host, which opens no windows: 126 files, on 3981f74. The 11 that the version and the
  manual's new addresses touch ran again after that. Six files were left out, as in 0.6.1.
- On Windows everything passes on 2c51d1c (run 10): 1535 tests of the suite, 160 of `rally-platform`, 39 checks of real windows and 3 of a bundled
  program and its installer (#371). After it only the version, the libraries' address and these notes changed.

### New

**Windows**

- Text, files and a program's own values can be dragged to and from other programs (#311).
- The interface follows the person's contrast theme, their setting for animations and the system's interface font (#306).
- A program made with `raco rally-bundle` has a manifest of its own: sharp on every screen, today's dialogs, UTF-8 and long paths (#103).

**Linux**

- A second start brings the window it opened, or the one last used, to the front (#344).
- `reveal!` in `rally-platform` shows a file without `gdbus` or `dbus-send` (#99).
- Where systemd runs the session with cgroup v2, a worker's memory limit holds for the worker and what it starts together. From systemd 253 on,
  `worker-memory-limited?` says when that limit ended it. Elsewhere both are as before (#94).

### Fixed

- Skia on Windows and Linux: a part of a window drawn again now matches the whole, no lines are left behind at scales such as 125%, 150% and 175%,
  outlines are whole pixels wide, and a tab is as wide as eight spaces (#371, #382).
- Linux: a window that opens in the background is no longer told that it is the active one (#316).

### Seen to work for the first time

These came with 0.6 or 0.6.1 and had only been compiled for the system named.

**On Windows**

- Popups that reach past the window's edge, and menus inside menus in the menu bar (#295, #194).
- Composing Japanese with Windows' own input method (#102).
- One running copy: a second start hands its file to the first (#344).
- The installer: it installs for one person, is offered for the program's files, and removes itself again (#349).
- 200 windows opened and closed, twice, leave no handle behind (#113).
- Another program reads a window's content and presses its buttons through UI Automation, the way a screen reader does.

**On Linux**

- Skia, on X11, Weston, Sway and GNOME Shell (#382).
- On GNOME and KDE: typing, menus past the window's edge, owned and modal windows, maximizing, and copy and paste with another program (#316).
- On GNOME: drags to and from another program, fractional scales, dead keys, composing Japanese and Korean, a finger's taps and pans, and a
  double-clicked file that opens in the running copy (#44, #383, #344).

### What has not run

- With real devices, on either system: a touch screen, a pen, a touchpad, two monitors of different scaling, a graphics card, and a printer
  (#383, #59).
- A screen reader used by a person, on either system.
- The Flatpak that `raco rally-bundle` makes (#349).
- On Windows: a double click on a file in Explorer, the jump list's recent files, and where the candidate window of an input method stands.
- On KDE: a second start coming to the front.

### Known problems

- The Windows installer is not signed, so Windows warns about it (#349).
- Windows: files that a program only promises, such as an attachment dragged from Outlook, are not taken (#343). Notifications have no buttons.
- Linux: a drag begun with a finger stays inside its window (#383).
- Work that can be cancelled still runs on an ordinary thread, not on a processor of its own, because Racket 9.3 can freeze when a parallel thread is stopped
  (#396).

## 0.6.1, beta (22 December 2026)

Fixes for what the test suite found in 0.6, and for a freeze found on the way.

**What to know first**

- This version also holds unfinished work for 0.7: touch, pens and gestures, input methods on Linux, Skia for Linux and Windows,
  and rewritten parts of the Windows host. It is not known to have run on Linux. On Windows the test suite ran on a
  slightly earlier state, on GitHub, and found failures that are not all fixed here (#371).
- Skia, the screen reader library and the search library can be installed ready built, from
  [rally-native-0.6.1](https://github.com/marctjones/rally/releases/tag/rally-native-0.6.1). The manual says how. Rally draws with
  Skia wherever its library is installed.
- The test suite passes: 124 files, on a Mac with the headless host, which opens no windows. (These notes first said 130, which counted six
  helper files.) Two files were not run by mistake, the tutorial's and the search test of `rally-text`; both pass in 0.7. Six more were left out: those of
  the three window systems, two that would use the person's own keychain and Trash, and the search test of `rally-platform`, which
  needs the search library installed.

### Fixed

**Freezes and errors**

- Typing in a text with completions could freeze the program for good, and so could a `task-view` or arriving items whose work
  was stopped. On Racket 9.3 a parallel thread cannot safely be stopped while it runs. The work now runs on an ordinary thread, which takes
  turns with the interface instead of using another processor.
- Menus and modal popups raised an error about `#:focus`, and word completions always raised one.
- Laying out a line with nothing to draw in it raised an error.
- What a system call writes its answers to stays where it is in memory while the call runs.

**Text**

- `text-document` uses a `history-extension` that is given in `#:extensions`.
- Pasted HTML keeps its empty paragraphs and its table rows, and a space no longer takes the style of the word after it.
- Clicks, arrow keys and tab stops are right in text that mixes scripts and directions.

**Drawing and controls**

- Painting part of a window again draws what painting all of it does.
- Resizing a window takes 4.2 MB of new memory for each step, where it took 19 MB.
- Charts, sparklines, the progress ring, the calendar's Return key, and the lines a console drops at its limit.
- The procedure given as `#:follow-appearance` may read signals, and the window follows them.
- Keys still work after the button that has the focus is disabled.
- A new document can be saved on Windows, where the first Save raised an error.
- `shortcut->string` takes a key alone.

**The manual**

- Every public name has its entry again, names that may still change are marked where they are described, and links that led
  nowhere are repaired.

### Known problems

- With the ready built Skia library on Windows and Linux, a frame that is redrawn in part can differ slightly from one redrawn whole,
  and tab stops can be too wide on Windows. The libraries for 0.7 bring the fixes.

## 0.6, beta (22 December 2026)

Everything since 0.1. Versions 0.2 to 0.5 were never released: their work was done side by side and comes out together here.

**What to know first**

- A program written for 0.1 has to be changed. See "What a program has to change" below.
- Seventeen demos have been opened on a Mac and drew with Skia. Only Tasks was operated, by a script through its door; the others
  were only looked at, the gallery on its first page. Everything else was compiled and not run.
- The test suite ran after this version was tagged, on a Mac and without windows. Of 129 files 94 passed and 35 failed; none ran out of
  time. Five more were left out: those of the three window systems, and two that would use the person's own keychain and Trash.
  0.6.1 has the fixes.
- Nothing listed under "New" is known to have run on Linux or Windows.

### New

**Drawing**

- Colours, fonts, paths and pictures are immutable values of Rally's own. `rally/draw` no longer takes or returns the objects
  of `racket/draw` (#364).
- On macOS Rally draws with Skia, on the GPU where there is a usable one. Skia's library does not come with Rally yet: build it
  with `cargo build --release` in `native/rally-skia`. Without it, and on Linux and Windows, Rally draws with Cairo as before.
  `RALLY_DRAWING=cairo` goes back to Cairo, and `RALLY_GPU=off` keeps Skia on the processor (#364, #374, #375).
- Effects on any element, with `#:effects`: blur, saturation, tint, fade, shift, scale and rotation. Cairo only fades and
  moves (#358, #263).
- Glass: a material that blurs what is behind it. On macOS it can be the system's own, behind the window. Where neither can be
  had, a plain colour shows (#262).
- Elements can move to their new place, arrive and leave with a transition, and a transition can be a spring (#359). The mark
  of a list's selected row slides, and a wheel's steps glide (#275).
- With Skia, the system look on macOS uses San Francisco, the system's font (#305).
- `write-pdf` makes PDFs whose text can be selected and searched (#202). `paginate`, `pages->pdf` and `print-pages!` make pages
  of an interface, and print them (#283).

**Windows and applications**

- Rally runs its loop on a thread of its own. `call-now` runs a procedure there and gives its result (#365).
- `run-application`: files opened from the desktop, one running copy, recent files, and Settings and About in the menu where
  the system has them (#344).
- `document` and `open-document-window`: New, Open, Save, asking before closing, and copies of unsaved work that are offered
  after a crash. `setting` and `keep-settings!` keep settings on disk (#347).
- Notifications, a tray icon, shortcuts that work in every program, and progress on the Dock or taskbar icon. `host-offers?`
  says whether the system has one (#361).
- The clipboard, and drags on macOS and Linux, carry HTML, RTF, pictures, files and forms of a program's own, beside plain
  text (#43, #380). On macOS a drop can take files that another program only promises, such as attachments in Mail (#293).
- Numbers, dates and plurals as the person's system writes them: `format-number`, `parse-number`, `format-date`, `plural`.
  Number fields use them (#348).
- `raco rally-bundle` makes an application that people can install: a disk image on macOS, a Flatpak on Linux, an installer on
  Windows (#349).

**Controls and layout**

- `dialog`, a dialog inside the window (#215), and `wrap-row`, a row that goes on to the next line (#216).
- A `text` can hold several styles and links in one sentence (#345, #220).
- Dragging cells, rows and columns of a grid (#278), and dragging and dropping in views described as data (#249).
- Scroll areas spring back at their ends on macOS, and `#:on-zoom` lets a pinch zoom a text (#384).
- 62 more icons (#265).

**Text and undo**

- A text view can have several selections (#355), a list of completions at the caret (#352), and a painter over the text
  that can ask where a position is (#351).
- With `#:styled? #t` a text view takes bold, italic, headings and links, by commands and by pasting (#380, #343).
- Any earlier step can be undone, with the steps that build on it (#204). Undo also covers lists, hashes, whole values and dock
  layouts (#205).

**rally-kit**, controls made of Rally's parts. Require `rally/rally-kit/main`; the path will change later, and all of it may
still change (#362).

- For moving about: a command palette, navigation sidebar, breadcrumb, segmented control, pager and wizard.
- For showing: badge, card, avatar, information bar, empty state, charts, progress ring and loading outlines.
- For choosing: calendar and date picker, colour picker, star rating, list of check boxes, property list, shortcut recorder.
- For text and history: a console, a list of changes with an Undo button for each, and a slider back through them.

**For people who write controls, themes and tools**

- A misspelled keyword, such as `(button "Save" #:on-clik save!)`, is an error when the module is compiled. Write your own
  controls with `define-control` to get the same (#346).
- An element type declares what a theme may style, and a theme is checked when it is made (#357). A theme can draw one part of
  a control itself (#356).
- Events can be matched by field name and have room to grow. macOS reports the phases of a scroll, and pinch, rotate and swipe
  (#360).
- `rally/rally-racket-draw/pict`, `plot` and `lang` show picts, plots and coloured `#lang` code. They need `pict-lib`,
  `plot-lib` and `syntax-color-lib`, which Rally does not install (#353).
- `rally/door` and `rally/door-client` let a script or a model on the same machine read a program's windows and act in them.
  There is no door until the program opens one (#366).
- The log says when a callback keeps the interface thread for more than two seconds (#368).
- The manual marks the names that may still change (#369), has a section on moving a program from `racket/gui` (#354), and can
  be written as plain Markdown with `tools/plain-manual.rkt` (#370).

### What a program has to change

[MIGRATION.md](docs/MIGRATION.md) has every change and the new names. The ones most programs meet:

- After `open-window`, only the interface thread may change what shows. Put the code that opens and fills a window inside
  `(call-now (lambda () ...))`.
- Colours, fonts, paths and pictures are made with `rgba`, `font`, `path` and `render-picture`.
- An element style that names a part, or a state or property of one type, says for which: `(element-style #:for slider ...)`.
- Many names changed, with no old name kept: `submenu` for `bar-submenu`, `action` for `menu-item`, `focus!` for `root-focus!`,
  `description` for `view-data`, `style-rule` for `rule*`.

### What has not run

**Linux.** Rally's tests, and the checks of its GTK windows, last ran on Linux right after 0.1, before the work listed above.
Since then the Linux code has only been compiled, on a Mac. That covers:

- the new loop and the new drawing values in GTK windows;
- the clipboard's new forms, and drags that carry them;
- notifications, the tray icon, shortcuts for every program, and progress on the icon;
- printing, which needs GTK 4.14, and the print system's paper size;
- one running copy, and files opened from the desktop;
- number and date formats, which need the ICU library: without it a number field raises an error;
- the shadow of a popup that reaches past the window, and the Flatpak that `raco rally-bundle` makes.

Rally has also never been checked on a real Linux desktop, only in containers without a GPU (#316).

**Windows.** Rally's tests last ran on Windows on 21 December, before 0.1. The window loops, dialogs and frame pacing were
rewritten after that and have never run there, and neither has anything in this version: windows, the clipboard, notifications, the
tray icon, printing, number formats, one running copy, or the installer (#54, #371).

**Not there on Linux and Windows**

- Skia. Both draw with Cairo, so there is no blur, tint, scale or rotation, and no glass (#382, #381).
- Touch, pens, gestures and the phases of a scroll (#383).
- On Windows: dragging to and from other programs (#311), following the reduced motion setting (#306), and buttons on
  notifications (#361).

The prebuilt screen reader and search libraries at
[libraries-0.1](https://github.com/marctjones/rally/releases/tag/libraries-0.1) were installed and loaded on both systems. That
does not show how a screen reader behaves with them.

**macOS.** These need a person or a certificate: the direction of
swipe and rotate on a trackpad, pasting styled text into Word, printing on paper, and signing a bundle.

## 0.1, beta (22 December 2026)

The first version with a number, tagged `v0.1`.
