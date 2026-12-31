# Measurements

What was measured, on what, and how to do it again. Add a section for another system or a later date; do not mix machines in one table.

## The suite

To measure speed and resources the same way every time, on the headless host, with no window:

    racket rally-tools/speed-suite.rkt
    racket rally-tools/speed-suite.rkt --compare rally-tools/speed-suite.rktd

It uses the start bench and the control bench below, and writes `rally-tools/speed-suite.rktd`: the date, the commit, the machine,
the Racket version, start allocation and rest memory, each control's time, allocation and held memory, and each gallery page's
time and allocation. A later run reads that file and prints how each figure moved. A check fails only against a saved budget
(`rally-tests/rally-start-budget-test.rkt` and `rally-tools/component-bench.rktd`), not against a time. The manual's section
"Speed and resources" says what each metric is.

## What each control costs

Every control in the manual has figures of its own (rally #429), on the headless host, so no window opens:

    racket rally-tools/component-bench.rkt                           # all of them, beside the saved figures
    racket rally-tools/component-bench.rkt --only button,list-view   # some of them
    racket rally-tools/component-bench.rkt --save                    # and saves them, in rally-tools/component-bench.rktd
    racket rally-tools/component-bench.rkt --pages                   # the gallery's pages, each by its own exercise
    racket rally-tools/component-bench.rkt --profile list-view       # which functions take the time, in a control, a page or a hot spot

For each control it tells how many elements it is made of, what is allocated to make and show it, what Racket holds for it, what one
change allocates, and the time for each, processor time too. A + marks what is clearly over the saved figure. What is counted hardly
changes from run to run. Times do: compare those of one quiet machine only.

`raco test rally-tests/rally-component-budget-test.rkt` fails when what is counted is over the saved figure by more than a quarter, and when a
control in the manual has no figures. That holds on the kind of machine that the saved figures are of, which the file names; on another
it counts only the elements, since fonts and compiled code differ, and what is allocated with them. It holds no control to a time. With `RALLY_BUDGETS` set it prints every figure.

After a change that is meant to cost more, save the figures again and say in the commit why. A new control gets a line in the tool's
list of controls, and its figures are saved with `--save --only` and its name.

### macOS, Rally 0.11, 2026-12-24

Apple M5, Racket 9.3, load 1.2 to 3.2, nothing else building. Three runs of all 40 controls: what is allocated differed by 2% at the most, and what is held
by up to 15%, on the smallest controls. The saved figures are the first run's.

No change of a control takes over 1.1 ms with its frame, but for the dialog's 30 ms, which dims a window of 1600x4000 here. The most:

| | change and frame, ms | KB allocated by it | KB to make and show one | KB held |
|---|---|---|---|---|
| scroll-area, with 30 texts | 1.01 | 2,147 | 1,531 | 46 |
| choice | 0.48 | 749 | 161 | 18 |
| menu-bar-frame | 0.32 | 629 | 171 | 6 |
| toolbar | 0.29 | 689 | 306 | 20 |
| data-grid | 0.23 | 392 | 483 | 18 |
| record-form | 0.18 | 310 | 419 | 33 |

The slowest of the gallery's pages are `themes` (1.6 ms, p95 4.6), `grid` (1.3), `text` (1.2) and `layout` (1.2).

By function (`--profile`, 10 s each), own time, and with what it calls:

| | |
|---|---|
| reading a property, `property-source` in rally/private/tree/element.rkt | the most in most of them: 24 to 27% of a list, a grid, a theme's change and a keyed list, 47% of laying out many texts |
| tree-open: `row-of` in rally/private/mechanisms/item-source.rkt | 55%, and 83% with what it calls: every open row is made again for each branch opened or closed |
| typing-large: `rule-source` in rally-demo/editor.rkt | 51%: the demo's own coloring by regular expressions, not Rally. The words offered are found on another thread, which this profile did not show |
| keyed, in a column that is cut short | 95% in `overflow-in` in rally/private/runtime/root.rkt, which goes through all rows past the edge for each row that moves (a trial of 3 s) |
| keyed-scrolled | 95 ms a change, 39% of it placing rows and noting what they damage |

A row put first among 10,000 took about 600 ms where the column was cut short by the window, 95 ms in a scroll area, and 28 ms in a column that had its full height
but was not in a scroll area.

**Racket's limit for large modules.** Above 10,000 terms (`PLT_CS_COMPILE_LIMIT`) Racket compiles the functions of a module one by one. 21 modules are above it,
rally/private/runtime/root.rkt, list-view.rkt, grid-view.rkt and text-view.rkt among them. The same sources with and without the limit, three rounds in turn: the gallery's pages take 0 to 11%
less without it, most of them 3 to 10. The start is the same, and Racket holds 3 MB more.

**Packaged** (`raco rally-bundle`, 11 launches): the first frame after 499 ms for the small window and 515 for the form, against 518 and 543 started with `racket` in
the same run. At rest 326 and 409 MB, against 319 and 368. Memory was read once each, and the form had 346 MB earlier that day, so the difference is not certain.
In this run Rally used 4 to 10 ms of processor time a second in the 30 s from 5 s after its launch. In the 60 s run below it was under 0.2. Why was not looked into.

## Text: what a key costs, 0.82 before the text work

A headless Linux cloud machine (x86_64, four processors, Intel Xeon at 2.30 GHz, Racket 9.3), no window, 31 December 2026:

    racket rally-tools/text-keys-bench.rkt                       # the table
    racket rally-tools/text-keys-bench.rkt --against FILE        # beside figures saved with --save FILE
    racket rally-tools/text-keys-bench.rkt --profile long-line   # the ten functions that take the time in one scenario

| Scenario | Name | Time per key | Allocated per key | Painter runs per key |
|---|---|---|---|---|
| Text field holding five characters, typing | `field-typing` | 0.42 ms | 88 KB | 1 |
| Text field, arrow key, no edit | `field-arrow` | 0.41 ms | 93 KB | 1 |
| Text view, 20 lines, typing | `view-typing` | 0.80 ms | 467 KB | 1 |
| Text view, 590,000 characters, typing | `large-typing` | 1.04 ms | 575 KB | 1 |
| Text view, 2,000 wrapped paragraphs, typing | `wrapped-typing` | 1.17 ms | 696 KB | 1 |
| Text view, 590,000 characters, arrow key, no edit | `large-arrow` | 0.41 ms | 380 KB | 1 |
| The same view, a frame with nothing changed | `large-idle` | 0.01 ms | 26 KB | 0 |
| One line at the start of that view grows to 1,800 characters, typing | `long-line` | 1.25 ms | 771 KB | 1 |
| A selection in another ink (high contrast), Shift and an arrow key | `selection-arrow` | 0.53 ms | 461 KB | 1 |
| One key at 1,000 carets | `carets-1000` | 24.2 ms | 31,988 KB | 1 |
| Double click in a line of 2,000 Han characters | `han-double-click` | 6.17 ms | 1,474 KB | 1 |
| A composition of five steps and a commit, each host event | `composition` | 0.79 ms | 436 KB | 1 |

These figures are the cost on the interface thread, from a host's event to the end of its frame on the test backend. `rally-tools/key-to-screen.rkt`
(with `key-to-screen-mac.m` on a Mac) measures from the key to the pixels and so adds the host and the display: compare each set only with earlier figures of its own.

## 0.66's corrections beside 0.64, 30 December 2026

On one Linux machine in the cloud with four processors, headless, three rounds in turn, each of five starts and of 200 keys in each text. The least of the medians. Measured before 0.65 was taken in, so that it shows these corrections alone.

| | 0.64 | with 0.66's corrections |
| --- | --- | --- |
| Allocated until the first frame | 353.9 MB | 353.9 MB |
| Held by Racket at rest | 135.7 MB | 135.8 MB |
| Module files | 519 | 519 |
| Key in a note | 4.6 ms | 4.6 ms |
| Key in a program's text | 11.0 ms | 11.0 ms |
| Key in a long line | 7.8 ms | 8.0 ms |
| Key in a rich text | 4.8 ms | 4.8 ms |
| Key in a cell of a table of 500 rows | 10.6 ms | 10.6 ms |

A start took 989 to 1,098 ms of processor time over both, with no difference beyond that spread. The machine was about half as fast as the one of the table for 0.64 below.

## 0.77: commands that are written down beside 0.76, 30 December 2026

What it costs that a program knows afterwards which commands ran (#741), on Linux without a window, the middle of three rounds in turn. The work has 1,000 things.

| | 0.76 | 0.77 |
| --- | --- | --- |
| A command that changes nothing | 0.002 ms, 3 KB | 0.004 ms, 8 KB |
| A command that changes one thing in a work | 0.146 ms, 20 KB | 0.154 ms, 29 KB |
| An ordinary window until its first frame allocates | 354.0 MB | 355.0 MB |
| Module files it loads | 522 | 523 |
| What it holds at rest | 136.2 MB | 136.4 MB |

The new module is the one that writes the commands down. Making and changing a button, a list, a grid, a text field and five other controls takes what it took: some are up to 20% slower and others as much faster, which is what two rounds differ by.

## 0.76: many new controls at once beside 0.75, 30 December 2026

The card file of `rally-demo/old-ideas`, in plain Racket on 0.75 and in the Rally language on 0.76, on Linux without a window, the least of six rounds in turn (#683). "Large" has 150 more cards, and a card with 150 lines, some 750 buttons.

| | 0.75 | 0.76 |
| --- | --- | --- |
| Open the program's window | 31.1 ms | 27.7 ms |
| Go to a card and to another, sample | 17.4 ms | 14.5 ms |
| The same, large | 188.8 ms | 155.2 ms |
| A letter in a card's note, large | 23.7 ms | 24.4 ms |
| Write a line, large | 89.3 ms | 92.5 ms |
| Undo, sample | 4.9 ms | 5.7 ms |
| Memory, sample and large | 219 and 243 MB | 221 and 254 MB |

A window in the language has more elements, since each place that changes is one: 4,630 for the large card, where the plain program has 3,724. That costs the memory. It cost time too, until a new element no longer asked all its ancestors where it
shows, and what a person did was matched to the new controls in one pass; both help plain programs as much. Undo in the sample is the one action that is slower.

An ordinary window until its first frame allocates 354.6 MB for 355.0, loads 522 module files as before and holds 136.2 MB at rest as before. A letter in a formatted text takes 2.0 ms of work with either, and in a table's cell 3.9 for 3.7, which is less than two rounds differ by.

## 0.75: a jump through a table beside 0.74, 30 December 2026

A table of 100,000 rows and 200 columns, a different number in every cell, jumps by 768 points at a time, so that nearly every cell in view is new: some 740 texts in a window of 1440 x 900 points at scale 2 (#748). Without
a screen, from the event to the end of its frame, the least of four rounds in turn; each version with its own published or built native library.

| A frame | 0.74 | 0.75 |
| --- | --- | --- |
| Windows, GitHub's machine | 20.0 ms | 9.7 ms |
| macOS, GitHub's Mac (Apple silicon) | 34.7 ms | 19.7 ms |
| Linux, a cloud machine, busier than for 0.73 | 63 ms | 23 ms |

Skia took 17 microseconds for a cell's text through its paragraph, and takes 4.7 without it. Of the 23 ms on Linux about 9 are painting, 4.5 shaping and 10 Rally's own.

The twelve other actions of 0.73's table (scrolling, resizing, opening) are as they were on macOS and Windows: the differences are smaller than those between two rounds. What a table says in few different texts, such as words that
come again, was already kept, and a jump there takes 9 ms on macOS and 5 on Windows with either.

## 0.74: a letter in a long text beside 0.73, 30 December 2026

In Rackmac, with a Word file of 141 pages, from the key to the screen, in a real window on Linux without a graphics card: 200 letters in each of three rounds in turn (#735).

| | 0.73 | with #735's first part |
| --- | --- | --- |
| The usual letter | 19.2 to 19.6 ms | 16.6 to 17.3 ms |
| Nine in ten within | 23.0 to 23.3 ms | 19.9 to 21.1 ms |
| The longest | 41 to 46 ms | 32 to 49 ms |

Rally's own work for a letter without a screen (`rally-tools/editor-bench.rkt`), the least of three and four rounds in turn, the usual letter: 2.1 ms for 3.1 in a formatted text; in a note 3.4 for 3.7, in a program 7.5 for 8.3 and in one long line 6.0 for 5.9, which is no more than the rounds differ. Once loaded, Rally holds 132.2 MB for 132.1, and loads in the same time.

## 0.73: everyday actions beside 0.70 and 0.71, 30 December 2026

On one Linux machine in the cloud with four processors, headless, a window of 1440 x 900 points at scale 2, from the event to the end of its frame. The median of 40 to 80 steps, and of three rounds in turn the least, since the machine's neighbours make it up to twice as slow.

| | 0.70 | with #746 and #747 |
| --- | --- | --- |
| One step of a resize: plain text | 46 ms | 8.4 ms |
| rich text | 50 ms | 11 ms |
| on pages | 47 ms | 7.6 ms |
| a table | 53 ms | 15 ms |
| a form of 300 rows | 53.5 ms | 18.5 ms |
| Scrolling a table down | 14.3 ms | 10 ms |
| sideways | 22.3 ms | 11.5 ms |
| so far that every cell is new | 56.8 ms | 47 ms |
| Scrolling plain text of 60,000 lines | 6.2 ms | 4.3 ms |
| a list | 5.6 ms | 3.9 ms |
| a form of 300 rows | 10.3 ms | 10.2 ms |

On one of GitHub's Macs (Apple silicon), beside 0.71, the same way, headless, the least of three rounds in turn:

| | 0.71 | with #746 and #747 |
| --- | --- | --- |
| One step of a resize: plain text | 26.2 ms | 3.8 ms |
| rich text | 29.7 ms | 6.7 ms |
| on pages | 25.5 ms | 3.8 ms |
| a table | 38.6 ms | 6.2 ms |
| a form of 300 rows | 45.5 ms | 10.7 ms |
| Scrolling a table down | 8.1 ms | 5.9 ms |
| sideways | 16.6 ms | 6.4 ms |
| so far that every cell is new | 34.3 ms | 22.8 ms |
| Scrolling a form of 300 rows | 7.8 ms | 6.4 ms |
| 2.6 MB of plain text opened, with its first frame | 58 ms | 21 ms |

On GitHub's Windows machine, the same three rounds:

| | 0.71 | with #746 and #747 |
| --- | --- | --- |
| One step of a resize: plain text | 12.5 ms | 1.2 ms |
| rich text | 13.6 ms | 2.3 ms |
| on pages | 12.2 ms | 1.0 ms |
| a table | 15.1 ms | 3.1 ms |
| a form of 300 rows | 19.8 ms | 6.7 ms |
| Scrolling a table down | 3.6 ms | 2.9 ms |
| sideways | 9.9 ms | 4.0 ms |
| so far that every cell is new | 19.6 ms | 17.1 ms |
| Scrolling a form of 300 rows | 3.4 ms | 3.3 ms |
| 2.6 MB of plain text opened, with its first frame | 33 ms | 13 ms |

A small window there, 800 x 600, in turn with 0.66, three rounds of three starts, the middle one: its first frame 587 ms after the launch for 0.66, 592 for 0.71 and 578 now. Private memory after 20 s at rest: 243 to 254 MB for 0.66, 219 to 228 for 0.71 (#702), 217 to 219 now. On the Mac the same window rests at 211 to 214 MB for 0.66, 208 to 210 for 0.71 and 203 to 208 now; its starts there differ too much to compare.

Opening a document, the document made and its first frame, on 0.70: 2.6 MB of plain text 85 ms, 52 MB 523 ms; 1,200 paragraphs of rich text 128 ms, on pages 135; 6,000 paragraphs 482 ms, of which showing them is 72, on pages 91.

Working in a large document for long: 12,000 keys in 600,000 characters, with new lines, undo, redo, jumps and paging. What Racket has in use goes from 172 to 176 MB in plain text, from 174 to 178 in rich text and from 172 to 181 in a table; private memory settles after the first 1,500 to 3,000 keys. A key takes 3 ms at the end as at the start, and none in plain text took over 12.

## 0.72 beside 0.71, 30 December 2026

On one Linux machine in the cloud with four processors. A program makes a list of 1.2 to 7 million things and types 1,200 letters at once, each with some 3 MB of garbage.

| | 0.71 | 0.72 |
| --- | --- | --- |
| The longest letter after opening 2 million things | 132 ms | 17 ms |
| after opening 7 million | 200 ms | 9 ms |
| In use after those letters, 7 million | 698 MB | 695 MB |
| Rackmac, a Word file of 141 pages: the longest collection while typing | 31 ms | 13 ms |
| Rackmac with that file open, nobody typing, after 24 s | 710 MB | 525 MB |

A real window on X11 that opens a formatted text of 590,000 letters, 2 s later 1,500 letters without a pause from the X server, three runs of each in turn (`pauses.sh` of the speed measurements, which times from outside the program):

| | 0.71 | 0.72 |
|---|---|---|
| longest letter, ms | 305, 309, 313 | 42, 42, 46 |
| letters of 100 ms or more | 3, 3, 3 | 0, 0, 0 |
| letters of 40 ms or more | 10, 5, 5 | 2, 2, 3 |
| the most memory held, MB | 856, 855, 853 | 689, 689, 688 |

A start, headless, three rounds of five in turn: 645, 691 and 720 ms of processor time for 0.71, 664, 882 and 693 for 0.72, whose spread is the machine's; 353.9 MB allocated until the first frame and 354.5; 135.9 MB held at rest and 520 module files in both.

## 0.71 beside 0.70, 30 December 2026

On one Linux machine in the cloud with four processors, headless, three rounds of five starts and of 500 windows opened and closed, in turn. No drawing or typing code changed.

| | 0.70 | 0.71 |
| --- | --- | --- |
| Allocated until the first frame | 354.5 MB | 354.4 MB |
| Held by Racket at rest | 135.9 MB | 135.9 MB |
| Module files | 520 | 520 |
| Processor time of a start | 680, 702 and 660 ms | 695, 653 and 647 ms |
| A window opened and closed | 1.0 ms | 1.0 to 1.1 ms |

## 0.70 beside 0.68 and 0.69, 30 December 2026

On one Linux machine in the cloud with four processors, from the key to the pixels on X11 without a graphics card, in Rackmac with a window of 1270 x 1000 and some 350 to 450 MB in use. A letter of over 0.2 s is a full collection.

| | 0.68 | 0.70 |
| --- | --- | --- |
| 390 KB of plain text, 900 letters at once and without a pause: runs, letters over 0.2 s | 5 runs, 17 | 8 runs, 0 |
| the longest letter | 483 ms | 62 ms |
| Memory held at the end of them | up to 970 MB | 443 to 445 MB |
| A long Word file, the same: runs, letters over 0.2 s | 3 runs, 7 | 6 runs, 1 of 210 ms with four at a time |
| the longest letter | 480 ms | 77 ms, one at a time |
| The plain text, 117 pauses of 0.8 to 12 s with 20 letters between: letters over 0.1 s | 3 | 0 |
| the longest letter | 327 ms | 38 ms |
| An ordinary letter there, three runs in turn | 9.3 to 10.8 ms | 9.9 to 11.1 ms |

For 0.70 the plain text and four of the six runs of the Word file went four at a time, which makes every letter slower, up to 210 ms in the Word file; the other runs went one at a time. No full collection came while typing in any of the 14. An ordinary letter in the Word file takes as long as on 0.69, 27 ms in the middle of three runs each.

Headless beside 0.69, three rounds of five starts and of 100 keys, in turn: 354.4 MB allocated until the first frame for 353.8, 135.9 MB held at rest and 520 module files in both. Five more rounds of starts: 607 to 701 ms of processor time for 0.69, 598 to 686 for 0.70. Typing in five kinds of text: slower in none in every round.

## 0.69 beside 0.68, 30 December 2026

On one Linux machine in the cloud with four processors, headless, two rounds of five starts in turn. No drawing or typing code changed.

| | 0.68 | 0.69 |
| --- | --- | --- |
| Allocated until the first frame | 354.3 MB | 354.3 MB |
| Held by Racket at rest | 135.8 MB | 135.9 MB |
| Module files | 520 | 520 |
| Processor time of a start | 630 and 636 ms | 620 and 610 ms |

`rally/work` over a hash of 2,000 things: a change takes 0.3 ms, nearly all of it to compare the two values. 1,000 steps become data for a file in 5 ms and are read in 7; 10,000 in 50 and 49. After a step in the middle of 1,000 was taken back,
writing them takes 164 ms.

## 0.68 beside 0.67, 30 December 2026

On cloud machines. The letter in a list is of a text of 237,000 characters with 720 items, headless; the letters with assistive technology on are from the key to the pixels, in our notepad in a window of 1270 x 1000 on X11; the memory is private, at rest, and was compared with 0.66.

| | before | 0.68 |
| --- | --- | --- |
| a letter in a list, on pages, the key's own work, ms | 3.9 | 1.9 |
| the same without pages, ms | 3.3 | 1.5 |
| a letter with assistive technology on, 390 KB, ms | 10.3 | 7.7 |
| the same, 180 KB, ms | 19 | 16 |
| a small window on a Mac, MB | 236 | 216 |
| the gallery on a Mac, MB | 317 | 306 |
| a small window on Linux, MB | 217 | 205 |
| the gallery on Linux, MB | 330 | 295 |

Headless, three rounds of five runs in turn: 354.2 MB allocated until the first frame, 0.6 more; 135.8 MB held by Racket at rest and 520 module files in both. Typing in nine kinds of text, in turn: slower in none of them in every round.

## 0.65 beside 0.64, 30 December 2026

On one Linux machine in the cloud with four processors, in turn. From key to screen: the notepad with a text of 390 KB on X11 without a graphics card, three rounds of 60 letters, by `rally-tools/key-to-screen.rkt` with windows of a given size, looking at the upper left of the window only; the
median of the medians. The rest headless: three rounds of five starts, two of typing; the least of the medians.

| | 0.64 | 0.65 |
| --- | --- | --- |
| Key to screen, window of 700 x 500 pixels | 7.0 ms | 4.7 ms |
| Key to screen, window of 1270 x 1000 pixels | 14.1 ms | 6.9 ms |
| Allocated until the first frame | 353.2 MB | 354.0 MB |
| Held by Racket at rest | 135.7 MB | 135.8 MB |
| Module files | 519 | 520 |
| Key in a long program's text | 7.2 ms | 7.3 ms |
| Key in a long line | 4.1 ms | 4.2 ms |
| Key in rich text | 2.4 ms | 2.4 ms |
| Key in a cell of a table | 4.8 ms | 5.0 ms |

The first letters aside, one letter of 60 in the large window takes 0.1 s with both versions: that is a collection of the newer things, soon after the text was opened. With assistive technology switched on each letter takes about 4 ms more with both (#725).
The new module file is the one that puts the full collection off. A program's own window costs what its layout costs: Rackmac with a long Word file takes some 30 ms a letter with both.

## 0.64 beside 0.63, 30 December 2026

On one Linux machine in the cloud with four processors, headless, three rounds in turn, each of five starts and of typing. The least of the medians.

| | 0.63 | 0.64 |
| --- | --- | --- |
| Allocated until the first frame | 352.3 MB | 353.7 MB |
| Held by Racket at rest | 135.2 MB | 135.7 MB |
| Module files | 517 | 519 |
| Key in a note | 2.7 ms | 2.6 ms |
| Key in a program's text | 5.8 ms | 5.9 ms |
| Key in a long line | 4.2 ms | 4.3 ms |
| Key in a cell of a table of 500 rows | 5.1 ms | 5.3 ms |

A start took 533 to 884 ms of processor time over both, with no difference beyond that spread. The two new module files are those of kinds, and of who asks for something and where.
## 0.63 beside 0.62, 29 December 2026

On one Linux machine in the cloud with four processors, headless, in turn: three rounds of three starts, and of 600 keys in each text. The least of the medians.

| | 0.62 | 0.63 |
| --- | --- | --- |
| Allocated until the first frame | 351.8 MB | 352.2 MB |
| Held by Racket at rest | 135.0 MB | 135.2 MB |
| Module files | 517 | 517 |
| First frame | 697 ms | 702 ms |
| Key in 20,000 lines | 2.1 ms | 2.1 ms |
| Key in one paragraph of 110,000 characters | 2.7 ms | 2.7 ms |

That is with nothing to recognize; what it takes otherwise is loaded with the first text that has recognizers. With 20,000 names to look for and some 100 of them in sight a key takes twice as long, 5 ms in the lines and 8 in the paragraph, measured on a slower
hour of the machine, and so it does when a program marks the same places by its own decorations: the time is that of drawing the marks.

## 0.62 beside 0.60, 29 December 2026

On one Linux machine in the cloud with four processors, headless, in turn: three rounds of five starts, and two rounds of typing. The least of the medians.

| | 0.60 | 0.62 |
| --- | --- | --- |
| Allocated until the first frame | 349.9 MB | 351.7 MB |
| Held by Racket at rest | 134.4 MB | 135.0 MB |
| Module files | 515 | 517 |
| Key in a note | 2.7 ms | 2.7 ms |
| Key in a program's text | 6.0 ms | 6.3 ms |
| Key in a long line | 6.0 ms | 4.5 ms |
| Key in a cell of a table of 500 rows | 5.4 ms | 5.4 ms |

The times of a start went from 568 to 939 ms of processor time, with both versions on both sides, so they say nothing about a difference. The key in a program's text took 9.3 ms in one of the two rounds of 0.62, and 6.0 and 6.7 with 0.60;
the frames after the keys, measured apart, took 7.1 to 7.5 ms with 0.62 and 6.8 to 7.0 with 0.60. The memory was not taken apart. The two new modules are the one that says why a command is off and the one that choices of any values share.

## 0.60 beside 0.59, 29 December 2026

On one Linux machine in the cloud with four processors, headless, each version compiled afresh, three rounds in turn. The least of the medians, as the machine has a slower level some 40% above it.

| | 0.59 | 0.60 |
| --- | --- | --- |
| Small window: processor time; memory at rest | 545 ms; 134.4 MB | 563 ms; 134.4 MB |
| Key in a note | 2.6 ms | 2.7 ms |
| Key in a program's text | 5.9 ms | 5.8 ms |
| Key in a long line | 4.0 ms | 3.9 ms |
| Key in a cell of a table of 500 rows (#694) | 7.6 ms | 5.2 ms |

A grid of 100,000 rows, 41 in sight, beside 0.52 (#695): a scroll by two rows takes 2.9 ms and 2.0 MB for 4.2 ms and 2.7 MB; a jump of 32 rows 4.4 ms and 3.5 MB for 4.8 ms and 2.7 MB.

## 0.58 beside 0.57, 29 December 2026

On one cloud machine, headless, two rounds of five runs in turn: 347.5 MB allocated until the first frame, 0.2 more; 133.7 MB held by Racket at rest, 0.04 more; 513 module files in both. Typing in four kinds of text and a formatted grid cell: the differences are
smaller than those between two runs of the same version. A change in a long list has a section of its own below.

Two figures are higher. A change of a control in a window of its copies allocates 2% more, for the size that each element now keeps under the constraints before these. Making and first showing a scroll area with 30 texts allocates 18% more, 959 KB in place of 814: laid
out for the second time in that frame, it asks for its height without a bar before it lays out its content.

## 0.57 beside 0.56, 29 December 2026

On one cloud machine, headless, two rounds of five runs in turn: 346.7 MB allocated until the first frame, 0.45 more; 133.6 MB held by Racket at rest, 0.14 more, for the sorting, checks and choices of a grid; 512 module files, 3 more. Typing in five
kinds of text, a grid and a list: the differences are smaller than those between two runs of the same version. A formatted grid cell looked slower at first and was not: over seven runs in turn, the least time of a key was 8.0 ms here and 8.4 ms in 0.56.

What is smaller is a program made by `raco rally-bundle` (#652). A small window on Linux takes 186 MB at rest, 248 before, and its first frame comes after 0.55 s, 1.0 before.

## 0.56 beside 0.55, 29 December 2026

On one cloud machine, headless, two rounds of five runs in turn: 346.3 MB allocated until the first frame, 0.25 more; 133.4 MB held by Racket at rest, 0.14 more, for the new fills and the pages side by side; 509 module files in both. A program without
`rally/web-page` loads nothing of it. Typing in five kinds of text, twice in turn: the differences are smaller than those between two runs of the same version.

A window with a small page takes 279 MB beside the program on Linux, WebKitGTK's own processes included.

## 0.55 beside 0.54, 29 December 2026

On one cloud machine, headless, two rounds of five runs in turn: 345.8 MB allocated until the first frame, 2.3 more; 133.2 MB held by Racket at rest, 0.3 more; 509 module files, 2 more. The first frame took 0.70 and 0.71 s, and 0.67 and 0.70 with 0.54.
The cause of the memory is that a theme now works out its colours from a few and checks that text on them can be read: 0.9 ms and 0.55 MB for each theme made, where it was 0.25 ms and 0.18 MB. A program makes a few of them as it starts.

Making, drawing and changing controls was compared with 0.53: the memory is the same, and the times differ by less than they do from run to run.

## 0.54 beside 0.52, 29 December 2026

On cloud machines. What was made faster or smaller, 0.52 and 0.54 in turn:

| | 0.52 | 0.54 |
| --- | --- | --- |
| a letter typed into a still window on Linux, from the key to the pixels, ms (`rally-tools/key-to-screen.rkt`) | 24 | 9 |
| one new value among 2,400 cells of a grid, ms | 17.3 | 5.9 |
| a grid scrolled down by a row, ms | 22.1 | 14.7 |
| a branch of 99 rows opened or closed among 100,000, ms, the median | 25.5 | 3.1 |
| a diagram of 3,000 parts, the longest that it holds the window, ms | 440 to 780 | 71 to 81 |
| thirty photographs of 1500 x 1000 drawn in a small program, MB | 513 | 311 |
| a text of 10 MB open, after the program was left alone, MB | 306 | 250 |

The 71 to 81 ms of the diagram are the frame in which its places arrive, and 45 to 65 of them are Racket's collector. The rows above were measured beside 0.51, before 0.52 was taken in; nothing in 0.52 was meant to change them.

The start (#681), medians on one machine, on 0.52 without and with the change, in turn. The first frame, and the most memory of the process until then:

| | before | after | after, with `rally/startup` |
| --- | --- | --- | --- |
| a small window, headless on Linux | 519 ms, 190 MB | 496 ms, 191 MB | 436 ms, 179 MB |
| the gallery, headless on Linux | 1,182 ms, 546 MB | 891 ms, 277 MB | not measured with the final code |
| Rackmac, about 1,300 modules, headless on Linux | 3,582 ms, 557 MB | 2,909 ms, 530 MB | 2,353 ms, 518 MB |
| Rackmac, a real window on GitHub's Mac, which is uneven | 7,139 ms, 448 MB | 5,289 ms, 506 MB | 4,956 ms, 507 MB |

The most memory goes down on Linux, and up by some 60 MB for Rackmac on macOS. A start that compiles Rackmac's parts takes 928 MB at the most in place of 566. Windows is not measured.

What was not meant to change, beside 0.53: 343.4 MB allocated until the first frame, 0.8 more; 132.9 MB held by Racket at rest, 0.2 more; 507 module files, 3 more. A key and its frame, median ms, the least and the most of four runs in turn on an uneven machine
(`note` and `rich` of one), with 60 keys each:

| | 0.53 | 0.54 |
| --- | --- | --- |
| note | 2.9 | 2.7 |
| program | 7.6 to 11.4 | 7.8 to 11.1 |
| rich-cell | 5.7 to 9.2 | 5.6 to 11.0 |
| long-line | 3.8 to 4.3 | 3.7 to 5.1 |
| rich | 2.9 | 3.8 |

## 0.53 beside 0.52, 29 December 2026

On one cloud machine, headless, in turn, for a program that doesn't use the language: 342.9 MB allocated until the first frame, 132.7 MB held by Racket at rest and 504 module files with both. The first frame took 0.77 to 1.38 s, and 0.79 to 1.15 with 0.52,
nine runs each on an uneven machine. What a program in the language costs is in [LANGUAGE.md](LANGUAGE.md).

A key and its frame (`rally-tools/editor-bench.rkt`), median ms, the least and the most of the runs in turn: `program` of eight runs, `rich-cell` of eighteen, the others of three:

| | 0.52 | 0.53 |
| --- | --- | --- |
| note | 3.6 to 4.0 | 3.3 to 5.0 |
| program | 7.7 to 13.7 | 9.0 to 17.4 |
| rich-cell | 6.8 to 11.2 | 5.9 to 13.1 |
| long-line | 5.2 to 7.6 | 5.2 to 7.1 |
| rich | 3.7 to 3.9 | 3.6 to 5.1 |

The middle of the runs is 10.1 and 10.0 for `program`, and for `rich-cell` 8.4 and 7.9.

## 0.52 beside 0.51, 29 December 2026

On one cloud machine, headless, in turn: 342.7 MB allocated until the first frame, 0.2 more; 132.6 MB held by Racket at rest with both; and 504 module files, 1 more, which tells a program's own links from files. The first frame took 0.91 to 1.07 s, and 1.09 to 1.14 with 0.51.
A program that signs nobody in doesn't load `rally/sign-in`.

A key and its frame (`rally-tools/editor-bench.rkt`), median ms, the least and the most of the runs in turn, on an uneven machine: `long-line` and `rich-cell` of eight runs with 100 keys, the others of three with 60:

| | 0.51 | 0.52 |
| --- | --- | --- |
| note | 4.8 to 7.0 | 4.0 to 5.7 |
| program | 11.1 to 13.0 | 10.5 to 14.8 |
| rich-cell | 8.2 to 14.7 | 8.0 to 12.2 |
| long-line | 5.9 to 9.3 | 6.0 to 9.0 |
| rich | 5.0 to 6.5 | 4.1 to 4.9 |

## 0.51 beside 0.50, 29 December 2026

On one cloud machine, headless, in turn: 342.3 MB allocated until the first frame, 0.4 more; 132.6 MB held by Racket at rest, 0.1 more; and 503 module files, 1 more, which finds the nearest name for an error. The first frame took 0.61 to 0.72 s, and 0.59 to 0.74 with 0.50.

A key and its frame (`rally-tools/editor-bench.rkt`), median ms, the least and the most of the runs in turn, on an uneven machine: `program` and `rich-cell` of six runs with 100 keys, the others of three with 60:

| | 0.50 | 0.51 |
| --- | --- | --- |
| note | 2.6 to 2.7 | 2.6 to 2.7 |
| program | 7.3 to 11.8 | 7.2 to 10.1 |
| rich-cell | 5.1 to 7.9 | 5.0 to 9.5 |
| long-line | 3.8 to 5.5 | 3.7 to 5.1 |
| rich | 2.7 to 3.5 | 2.7 to 2.8 |

## 0.50 beside 0.49, 29 December 2026

On one cloud machine, headless, in turn, for a program without extensions: 342.2 MB allocated until the first frame with both, and 132.5 MB held by Racket at rest, 132.6 with 0.49. The first frame took 0.90 and 0.89 s, and 0.90 and 0.88 with 0.49.

A key and its frame (`rally-tools/editor-bench.rkt`, 100 keys), median ms. The first three are the median of five runs in turn, the others two runs in turn on an uneven machine:

| | 0.49 | 0.50 |
| --- | --- | --- |
| note | 3.7 | 3.7 |
| program | 9.4 | 10.0 |
| rich-cell | 8.2 | 8.0 |
| large | 10.9, 10.0 | 11.0, 10.6 |
| long-line | 9.0, 7.8 | 6.1, 6.3 |
| rich | 4.0, 4.9 | 4.0, 4.7 |

The program's five runs were 9.2 to 10.1 with 0.49 and 9.0 to 10.2 with 0.50.

An extension on the same machine: 0.55 s until its first view, 3 ms from a click to its answer, and about 130 MB, all in a process of its own. A packaged program grows by 76 MB on disk, 25 MB in a download.

## 0.49 beside 0.48, 29 December 2026

Measured on stepping back (#643), which is most of 0.48, without and with 0.49's change, on one cloud machine, headless, in turn: 341.7 MB allocated until the first frame, 0.7 more; 132.4 MB held by Racket at rest, 0.2 more; and 502 module files, 2 more. An element takes 48 bytes more, for the
place where it was made: 511 bytes for a button with nothing set. Making 100,000 buttons took 238 to 268 ms, and 244 to 272 without. The first frame took 0.61 and 0.66 s, and 0.60 and 0.67 without.

A key in a table's cell (`rally-tools/editor-bench.rkt --only rich-cell`, 100 keys, three runs in turn) took 10.2, 5.5 and 5.9 ms, and 11.4, 5.6 and 5.4 without: the machine was uneven, and the change can't be seen in it.

## 0.48 beside 0.47, 29 December 2026

On one cloud machine, headless, three runs of five starts each in turn: 341.3 MB allocated until the first frame, 0.5 more; 132.3 MB held by Racket at rest, 0.2 more; and 500 module files, one more, which is the test whether anything records
what the program does. The first frame took 0.75 to 0.87 s, and 0.75 to 0.80 with 0.47.

A key and its frame (`rally-tools/editor-bench.rkt`, 100 keys, two runs in turn), median ms. The machine was uneven. The long line, the marked text and the large file ran five times more in turn, as two of them looked slower: the median of the five
was 5.2 and 5.5 for the long line, 3.9 and 3.9 for the marked text, and 9.3 and 9.2 for the large file.

| | 0.47 | 0.48 |
| --- | --- | --- |
| note | 3.3, 7.2 | 3.2, 3.2 |
| program | 9.1, 16.5 | 9.0, 8.8 |
| large | 13.2, 7.5 | 9.1, 9.0 |
| long-line | 5.1, 4.5 | 7.4, 5.5 |
| split | 9.0, 16.2 | 10.9, 10.2 |
| decorated | 11.8, 11.6 | 11.0, 10.1 |
| rich | 3.6, 3.4 | 3.4, 3.4 |
| rich-cell | 7.0, 6.6 | 6.7, 7.7 |
| rich-marked | 3.9, 4.0 | 3.9, 5.1 |

A signal's change costs what it did when nothing records: about 300 ns with nobody watching and 3.2 us when an element shows it. With a record on, as `rally/live` has it, typing was not measured.

## 0.47 beside 0.44, 29 December 2026

All of 0.47 on one cloud machine, headless, three runs of three starts each in turn: 340.6 MB allocated until the first frame, 2.3 more; 132.2 MB held by Racket at rest, 0.7 more; and 499 module files, 6 more. Most of it is pictures beside
text. The first frame took 0.64 to 0.79 s, and 0.66 to 0.92 with 0.44: the machine was uneven.

A key and its frame (`rally-tools/editor-bench.rkt`, 100 keys, two runs in turn), median ms. Only the note was slower in both runs, by 0.1 and 1.3 ms, and one version differs as much from itself:

| | 0.44 | 0.47 |
| --- | --- | --- |
| note | 2.7, 2.6 | 2.8, 3.9 |
| program | 7.8, 7.8 | 10.5, 7.6 |
| large | 7.5, 10.0 | 7.6, 7.7 |
| long-line | 4.2, 6.2 | 4.3, 4.4 |
| split | 8.9, 12.0 | 8.9, 9.6 |
| decorated | 9.5, 12.9 | 9.7, 9.9 |
| rich | 2.8, 3.1 | 2.7, 3.4 |
| rich-cell | 9.7, 5.2 | 5.3, 6.7 |
| rich-marked | 4.6, 4.7 | 3.0, 3.0 |

## Diagrams, 29 December 2026

A `diagram` in a window of 1200 x 800, headless on a cloud machine, medians, the lowest and the highest of three runs. The parts are a tree. "Whole" is a zoom of `'fit`,
with every part in sight.

| ms | 200 parts | 1,000 | 3,000 |
| --- | --- | --- | --- |
| the first frame, with the places found | 26 to 27 | 88 to 104 | 260 to 576 |
| another source | 14 to 16 | 66 to 86 | 218 to 419 |
| a part dragged, a frame | 4.0 to 4.5 | 5.8 to 12 | 8.0 to 13 |
| the same, whole | 5.5 to 5.9 | 18 to 37 | 37 to 41 |

A graph with many crossing lines takes longer to find places for: 17 ms for 200 parts, 205 for 1,000 and 1,863 for 3,000. The window waits for it.

A program without a diagram doesn't load one: beside 0.43, 335.8 MB allocated until the first frame, 0.4 more; 130.6 MB held by Racket at rest, the same; and 491 module files,
one more, which has the names for its style.

## Pictures beside text, drawings in cells and tiles, 29 December 2026

0.45, which came out as a part of 0.47, beside 0.44 on one cloud machine, headless, three runs of five starts each in turn: 340.2 MB allocated until the first frame, 1.9 more; 132.1 MB held by Racket at rest, 0.6 more; and 497 module files, 4 more, which are those for
pictures beside text. The first frame took 0.86 to 0.91 s, and 0.86 to 0.89 with 0.44.

A key and its frame (`rally-tools/editor-bench.rkt`, 100 keys, two runs in turn), median ms. The machine was slower and less even than for the table below; the first run of 0.44 was slow throughout:

| | 0.44 | 0.45 |
| --- | --- | --- |
| note | 5.5, 3.8 | 3.9, 3.5 |
| program | 10.2, 9.1 | 10.2, 9.3 |
| large | 11.0, 9.5 | 10.0, 9.3 |
| long-line | 10.0, 5.5 | 6.0, 5.5 |
| split | 13.3, 11.1 | 12.0, 11.1 |
| decorated | 13.1, 11.7 | 11.9, 11.8 |
| rich | 4.2, 3.7 | 3.7, 3.6 |
| rich-cell | 8.4, 7.0 | 8.0, 7.6 |
| rich-marked | 4.8, 4.1 | 4.4, 4.3 |

A text of 1,500 paragraphs on pages of A5 without a picture: 3.8 and 5.6 ms a key with 0.44, and 4.0 and 3.9 with 0.45; in a quieter hour
the last states before both gave 3.4 to 3.6. With 150 pictures that the text goes round it was 5.4 ms then and 6.9 now: the rows beside a picture are measured with the room they have.

A list of 10,000 items in a window of 1000x700, the whole process: 279 MB with 0.44 and 282 with 0.45, and after 200 screens 310 and 314. As tiles of 110x90, 63 to a screen, 282 and after 200 screens 328 MB. A new screen takes 5 ms in rows and
11 in tiles.

## Notes at a page's foot, small gaps and office work, 29 December 2026

0.44 beside 0.43 on one cloud machine, headless, three runs of five starts each in turn: 338.0 MB allocated until the first frame, 2.5 more; 131.4 MB held by Racket at rest, 0.9 more; and 493 module files, 3 more, two of
them for the foot of a page and for a text that is edited in a margin. The rest is code that was added to modules every window loads. The first frame took 0.63 to 0.77 s, and 0.60 to 0.75 with 0.43.

A key and its frame (`rally-tools/editor-bench.rkt`, 100 keys, two runs in turn), median ms. The differences are within what one version differs from itself:

| | 0.43 | 0.44 |
| --- | --- | --- |
| note | 3.2, 3.1 | 3.0, 3.2 |
| program | 8.6, 8.7 | 8.8, 9.4 |
| large | 8.9, 8.6 | 9.2, 9.6 |
| long-line | 5.0, 4.7 | 4.5, 4.9 |
| split | 11.2, 10.3 | 10.2, 10.5 |
| decorated | 11.2, 10.3 | 11.1, 11.4 |
| rich | 3.3, 3.4 | 2.9, 3.2 |
| rich-cell | 6.0, 6.0 | 5.7, 5.4 |
| rich-marked | 3.6, 3.6 | 3.4, 3.3 |

A text of 1,500 paragraphs on more than 300 pages of A4, three runs in turn: 2.2 to 2.4 ms a key with 0.43, and 2.3 to 2.5 with 0.44. With 375 notes at the feet of the pages it is 3.3 ms, and working out the first 300 pages takes
0.32 s in place of 0.18.

## Names linked to things, and declared commands, 29 December 2026

0.43 beside 0.42 on one cloud machine, headless, three runs of five starts each: 335.4 MB allocated until the first frame, 1.2 more; 130.6 MB held by Racket at rest, 0.3 more; and 490 module files, 5 more.
The first frame took 0.74 to 0.80 s with either. A key and its frame (`rally-tools/editor-bench.rkt`, 100 keys, two runs in turn) takes as long as before in all six texts: 3.2 to 3.5 ms in a page of prose (3.2 to 3.6), 9.0 to 9.3 in 60,000 lines (9.3 to 9.7).

A window of 2000 x 1600 with a grid of 2,400 cells in sight, each linked to a thing, median of 40, with its frame:

| ms | no commands | 20 commands | 20 commands and a `hint-line` |
| --- | --- | --- | --- |
| the pointer moves to another cell | 0.07 | 0.07 | 4.9 |
| a click selects a cell | 46 | 53 | 70 |
| an arrow key goes to the next | 23 | 24 | 29 |
| a right-click opens the menu and Escape closes it | 56 | 80 | 117 |

The menu of 20 commands has 20 entries, and without commands it has only the grid's own. The line takes its time to read the grid's cells, so it grows with what is in sight, and it looks once a frame at the most. A window that uses none of it takes what it took.

## Narrower modules, and shaped text let go of, 29 December 2026

0.42 beside 0.41.1 on one cloud machine, headless, three runs of five starts each: 334.1 MB allocated until the first frame, 22.9 less; 130.2 MB held by Racket at rest, 7 less; and 485 module files, 7 fewer. A
program that requires `rally` alone no longer loads the grid and the rest of what moved. The first frame took 0.57 to 0.72 s, and 0.60 to 0.90 with 0.41.1.

A real window with a grid on that machine's X server takes 373 MB after 250 screens, where 0.41.1 takes 660, and 213 to 215 MB at rest, where it takes 305 to 312. On GitHub's machines, before the places of letters asked for lately were held again
(some 4 MB): 365 MB on Linux (562), 347 on macOS (412) and 328 on Windows (399).

A key and its frame, median of 200 keys, headless (`rally-tools/editor-bench.rkt`): 2.6 ms in a page of prose, 5.9 in 5,000 lines of code, 7.3 in 60,000 lines, 3.9 in one line of 100,000 letters, 2.4 in 100,000 words of rich text and
4.8 in a table's cell there. With 0.41.1: 2.6 to 2.8, 6.0 to 6.1, 7.3 to 7.4, 4.2 to 4.5, 2.6 and 5.1 to 5.2.

## Pages that differ, tables, and drawing, 29 December 2026

0.41 beside 0.40 on one cloud machine, headless, three runs of five starts each: 356.9 MB allocated until the first frame, 1.9 more than 0.40; 137.2 MB held by Racket at rest, 0.7 more; and
492 module files, one more. That is the code that came. The first frame took 0.70 to 1.11 s with either.

A key and its frame in documents of one kind of page, 172 to 490 pages long, take 2.7 to 5 ms, 1 to 4% more than with 0.40: each page that is found again after an edit is given its place anew, its section, its number and
how much room it has. All 1,158 pages of four such documents end where they did, before and after typing. A key in a table's text and a page of the gallery with tables allocate 2 to 4% more, for what a row and a cell can now say.

## The check before a paste, 29 December 2026

0.40 on the machine of the measurement below, headless, three runs of five starts: 354.9 MB allocated until the first frame, 1.2 more than 0.38; 136.5 MB held by Racket at rest,
0.1 more; and 491 module files, one more. That is the new module and what it is called from. The first frame took 1,053 to 1,113 ms, within what 0.38 took on the same machine.

## A long document for the printer, 28 December 2026

0.38 on the cloud machine that measured 0.37 below, headless. A text of 1,500 paragraphs, 359 pages of A4 with a footer: `paginate-text` holds the interface thread for 1.6 to 1.9 s, about two fifths of it to find
where the pages end. With `paginate-text-soon` the longest time between two turns of the loop is 58 to 87 ms, nearly all of it one collection of garbage by Racket, and the pages take about as long in all.

353.7 MB allocated until the first frame, 0.4 more than 0.37; 136.4 MB held by Racket at rest, 0.1 more; and 490 module files, as many. That is the new code.

## Smaller faults in controls, 28 December 2026

0.37 on the cloud machine that measured 0.36 below, headless: 353.3 MB allocated until the first frame, 136.3 MB held by Racket at rest and 490 module files. That is 0.1 MB more each, for the code that came.

## Text in the native library, and faults of one system, 28 December 2026

0.36 (be0f88e) on the cloud machine that measured 0.34 below, headless: 353.2 MB allocated until the first frame, 0.5 more than 0.34; 136.2 MB held by Racket at rest, 0.2 more; and 490 module files, one more. What came
is the code itself: the new module has the endings of saved files, and the four hosts have more to do. A line that ends in 16,000 spaces is laid out in 6 ms, where 0.34 took 256.

## What a program ships with, 28 December 2026

0.34 (dda0aef6) on the cloud machine that measured 0.33 below, headless: 352.7 MB allocated until the first frame, 136.0 MB held by Racket at rest and 489 module files, all three as in 0.33.

## After seven faults were corrected, 28 December 2026

0.32 (2c6a9c73) and 0.33 (6ca1fe36) in turn on one cloud machine with 4 processors, Linux x86_64, Racket 9.3, headless. Two runs of five starts each.

| | 0.32 | 0.33 |
|---|---|---|
| allocated until the first frame | 352.7 MB | 352.7 MB |
| held by Racket at rest | 136.0 MB | 136.0 MB |
| module files | 489 | 489 |
| a change in a grid, best of three runs | 0.59 ms | 0.61 ms |
| a change in a row, best of three runs | 0.57 ms | 0.58 ms |
| a change in a text view, one run | 0.51 ms | 0.50 ms |

What a grid, a row, a column and a text view allocate is the same. Single runs were up to twice as slow on both, so the times differ by less than runs do.

## Long tables and long lines, 28 December 2026 (rally #615, #618)

0.31 (8a28f5e7) and 0.32 in turn on one shared cloud machine with 4 processors, Linux x86_64, Racket 9.3, headless.

| | 0.31 | 0.32 |
|---|---|---|
| a key in a table of 120 cells, in a text view as high as itself in a scroll area, median | 2.6 to 4.2 ms | 3.6 to 4.1 ms |
| of 360 cells | 9.8 to 14.8 ms | 7.6 to 11.2 ms |
| of 1,200 cells | 73 to 96 ms | 17 to 20 ms |
| of 3,000 cells | 198 to 323 ms | 47 to 48 ms |
| 12,800 lines pasted into a grid's cell, one frame | 2,187 ms | 349 to 499 ms |
| a key in 200 pages, median of two runs | 5.6 and 5.8 ms | 5.0 and 5.0 ms |
| allocated until the first frame | 351.1 MB | 352.6 MB |
| held by Racket at rest | 135.6 MB | 136.0 MB |
| module files | 487 | 489 |
| a change on each of the gallery's pages, processor time together | 33.9 ms | 34.5 ms |
| the same, allocated | 15.3 MB | 15.4 MB |

The key is timed to the end of its frame, with the accessibility tree read. What remains of it in a long table is the layout: a table's height needs all its cells. The pages are the best of three runs of each,
without `described`; no page allocates over 3% more. The two files are `rally-text/table-look.rkt`,
which reads a table's lines (#532), and `rally/private/drawing/picture-density.rkt`, which reads a picture's scale (#614).

## After Rally's large modules were split, 28 December 2026 (rally #599 to #609)

0.30 (5f259709) and 0.31 (5686aa55) in turn on one shared cloud machine with 4 processors, Linux x86_64, Racket 9.3, headless.

| | 0.30 | 0.31 |
|---|---|---|
| allocated until the first frame | 347.9 MB | 351.3 MB |
| held by Racket at rest | 135.7 MB | 135.6 MB |
| module files | 463 | 487 |
| first frame, median of three times three runs | 778 ms | 789 ms |
| a change on each of the gallery's pages, processor time together | 52.4 ms | 49.4 ms |
| the same, allocated | 15.4 MB | 15.3 MB |

The 24 files are the parts of the split modules and nothing else. The pages are the best of three runs of each, without `described`, whose worker answers when it can: in eight more runs of each it took 2.5 to 5.0 ms and 2.4 to 4.8.
A single run of a page varies by up to a fifth on such a machine.

## Memory after late names, Cairo and contracts for programs only, 28 December 2026 (rally #490, #612)

0.29 (32d8b560) and the version after it (87838c36) in turn on one shared cloud machine with 4 processors, Linux x86_64, Racket 9.3. A window of its own process on X11 (Xvfb, no
graphics card), looked at four seconds after its first frame; the median of two runs after one that is not counted. Private memory is what the process alone holds.

| | Private, small window | Private, a form and a list | At most, small | First frame, small |
|---|---|---|---|---|
| 0.29 | 346 MB | 372 MB | 517 MB | 1,361 ms |
| After it | 202 MB | 210 MB | 373 MB | 860 ms |
| racket/gui | 182 MB | 184 MB | 206 MB | 706 ms |

`RALLY_HOST=headless racket rally-tools/start-bench.rkt`, three runs of each in turn: 412.0 MB allocated until the first frame, now 347.2; 157.1 MB held by Racket at rest, now 135.6;
485 modules, now 463 module files (a submodule no longer counts beside its file). The contracts that stay for native code, windows and what comes from outside cost about 8 of the 347 MB.

`component-bench.rkt --pages`, the better of two runs of each in turn: a change on each of the gallery's 33 pages takes 38.3 ms of processor time together, from 53.7, and allocates 16.6 MB, from 28.5.
No page got slower.

On a Mac of GitHub's (Apple silicon), headless: 341.1 MB allocated until the first frame and 141.1 MB held at rest. 0.28 had 406.4 and 162.7 on another Mac; what is counted is the same on both.

## Where the time and the memory go, 26 December 2026 (rally #483, #490)

`develop` at a57bbe66 on a cloud machine (Linux x86_64, 4 processors, shared), headless, Racket 9.3. Compare the columns, and not with a Mac's figures. The trial is the same
code with contracts only where the public modules take a name: inside Rally the modules call each other without them.

| | develop | trial | no contracts at all |
|---|---|---|---|
| MB allocated until the first frame | 411.9 | 331.1 | 267.3 |
| MB held at rest | 157.0 | 130.4 | 110.4 |
| ms from launch to the first frame, median | 984 | 762 | 634 |

The gallery's pages, processor time and KB allocated by a step, median of three runs in turn (`component-bench.rkt --pages`):

| page | develop, ms | trial, ms | develop, KB | trial, KB |
|---|---|---|---|---|
| cells | 3.19 | 1.95 | 1,802 | 796 |
| controls | 0.46 | 0.25 | 240 | 136 |
| forms | 1.12 | 0.68 | 298 | 202 |
| grid | 4.59 | 2.83 | 2,048 | 934 |
| kit-numbers | 2.59 | 1.87 | 1,014 | 746 |
| layout | 3.36 | 2.47 | 1,548 | 925 |
| lists | 1.89 | 1.17 | 590 | 210 |
| text | 4.91 | 2.98 | 2,110 | 1,247 |
| themes | 6.31 | 4.46 | 3,383 | 2,224 |
| trees | 1.53 | 1.03 | 537 | 245 |

Whose machine code runs, sampled by the system's clock on `develop`, in percent:

| | ms a step | Racket's libraries and core | Rally | Skia | collecting | system |
|---|---|---|---|---|---|---|
| typing in a field | 0.98 | 43 | 26 | 20 | 5 | 6 |
| typing in 20,000 lines | 3.47 | 56 | 13 | 16 | 11 | 5 |
| scrolling them | 3.02 | 45 | 19 | 30 | 4 | 1 |
| scrolling a grid of 100,000 rows | 26.63 | 38 | 10 | 32 | 10 | 9 |
| switching the theme | 10.25 | 55 | 17 | 19 | 5 | 4 |

**Reading a property is not the largest cost of a frame.** One read takes 58 to 69 ns, and a step of six pages makes 114 (forms) to 7,227 (themes) of them: 3 to 10% of the trial's
time. `--profile` gives it 24 to 40%, since Racket's profiler sees a thread only where it can be switched. Two faster reads, one by a place in a vector, changed no page by more
than the runs differ.

## macOS, 0.13 beside 0.11, 2026-12-24 (rally #431, #448, #450)

The same MacBook, load 2.5 to 3.1, nothing building; macOS's own analysis of photos ran on one core. 0.13 before its release, fe119e6 for 0.11. Windows were
hidden (`RALLY_HIDDEN=1`) and took no focus.

### The start and the rest

`tools/toolkits/run.rkt --only rally --runs 7 --idle 2` of the branch `claude/project-thread-qjvah8`, three rounds of each version in turn. The lowest and
the highest of the three medians, and of the three readings of memory:

| | small, 0.11 | 0.13 | form, 0.11 | 0.13 |
|---|---|---|---|---|
| first frame, ms | 516 to 518 | 415 to 421 | 523 to 527 | 428 to 434 |
| MB at rest | 318 | 259 to 266 | 350 | 292 to 295 |
| most MB until then | 396 | 432 to 493 | 428 | 459 to 534 |

    RALLY_HOST=cocoa RALLY_HIDDEN=1 racket tools/start-parts.rkt 7

| Part, ms, and of it collecting | 0.11 | 0.13 |
|---|---|---|
| Racket, and what the tool needs | 78, 11 | 78, 12 |
| code read | 152, 70 | 151, 69 |
| modules' bodies run | 117, 39 | 87, 0 |
| window opened, to its first frame | 145 | 110 |

The window's part allocates 77 MB, where it allocated 124: the code of live reloading is not loaded. The code is read before any module of Rally's runs, so the collections in
that part stay. With no window the first frame comes after 295 ms, where it took 306.

### A long keyed list

    RALLY_HOST=headless racket rally-tools/engine-bench.rkt --only keyed-remove,keyed-first,keyed-reverse --runs 3

| ms, 10,000 rows | 0.11 | 0.13 |
|---|---|---|
| one row removed | 314 | 25 |
| one put first | 600 | 32 |
| all reversed | 599 | 30 |

### What the memory of a window at rest is

Read apart from the table above, while other programs built (memory hardly depends on that): one window of 800x600, 2 s after its launch, by `footprint -p`, MB:

| | 0.11 | 0.13 | the most until then, 0.11 | 0.13 |
|---|---|---|---|---|
| a line of text and a button | 328 | 275 | 406 | 508 |
| 20 rows of controls | 328 | 276 | 406 | 488 |

What went is empty memory that Racket kept for later. Of the 275 MB that are left:

| MB | |
|---|---|
| 59 | Racket itself, before it has loaded a library |
| 22 | the libraries of Racket's that Rally needs, declared: contracts 14, classes 2, sets 2, the rest less |
| 54 | Rally's own modules, declared: some 180, the largest 1.3 |
| 53 | what their bodies make, the window, and the Mac's host |
| about 86 | not Racket's live data: 37 of memory it has and does not use, and the window's surfaces, the GPU and AppKit |

By kind, `(dump-memory-stats)` has 40 MB of compiled code, 18 of vectors, 12 of pairs, 8 of procedures, 7 of strings, 5 of syntax objects. No one thing stands out, so 200 MB
cannot be had by a repair: 188 MB is live in Racket. Less would take fewer modules loaded at the start, which the layout of packages decides (#455).

## macOS, Rally 0.11, 2026-12-24 (rally #429)

The same MacBook (Apple M5, 24 GB, macOS 27, Racket 9.3), fe119e6 as tagged v0.11 with only the tools changed. Nothing else was building or testing.
The load was 2 to 3, but in the runs marked * it was 3 to 5. Windows were hidden (`RALLY_HIDDEN=1`) and took no focus. MB are millions of bytes, unless MiB is said.

### The start, in parts

    RALLY_HOST=headless racket rally-tools/start-bench.rkt 11           # and RALLY_HOST=cocoa RALLY_HIDDEN=1, and that with RALLY_GPU=off
    RALLY_HOST=cocoa RALLY_HIDDEN=1 racket rally-tools/start-parts.rkt 7

| | ms to the first frame | MB allocated until then | modules | MB Racket holds at rest |
|---|---|---|---|---|
| no window | 299 | 370 | 393 | 153 |
| Mac window, GPU | 508 | 492 | 434 | 174 |
| Mac window, processor | 504 | 490 | 434 | 174 |

`start-bench` no longer loads `rally/test`, and with it rackunit, which no program does. On 23 December a Mac window took 467 ms with the GPU and
426 without, and with no window 299. So a Mac window starts later than it did. Why is not known.

| Part, in a Mac window | ms | of them collecting | MB Racket holds after it | MB of the process |
|---|---|---|---|---|
| Racket, and what the tool needs | 78 | 12 | 74 | 101 |
| code read | 152 | 70 | 136 | 226 |
| modules' bodies run | 118 | 40 | 175 | 263 |
| window opened, to its first frame | 169 | not measured | | |

With no window the last part takes 10 ms. Collecting takes 122 of the first 348 ms. No body stands out: the two that seem to, at 23 and 17 ms, allocate
next to nothing and changed place when the order did, so they are most likely where a collection falls.

### Memory

One window with 24 rows of controls and a list of 1,000 rows, 1200x800, 7 s after its launch, by `footprint`, MiB:

| | GPU | Processor |
|---|---|---|
| all | 334 | 323 |
| untagged, which is mostly Racket's heap | 279 | 295 |
| window surfaces (IOSurface) | 15 | 15 |
| other graphics memory | 21 | 0 |
| the most it was until then | 409 | 323 |

`rally-tools/host-bench.rkt --windows 1` counts at once after drawing, and has 419 MB with the GPU and 324 without. So most of the GPU's 94 MB is there only while
and shortly after it draws; at rest the GPU costs about 10 MB.

### Beside other toolkits

The same two windows in each, a process of its own: a line of text and a button at 400x300, and the form above. Five launches after one that is not counted, then all
open at once and left alone for 60 s. The programs are in `tools/toolkits` on the branch `claude/project-thread-qjvah8`, since `racket/gui` stays out of this repository.

| | First frame ms, small | form | MB at rest, small | form | Most MB, form |
|---|---|---|---|---|---|
| Racket alone, no window | 41 | | 76 | | |
| Rally, GPU | 541 | 558 | 317 | 346 | 428 |
| Rally, processor | 532 | 561 | 306 | 337 | 337 |
| racket/gui | 445 | 683 | 189 | 227 | 230 |
| gui-easy | 459 | 625 | 187 | 242 | 248 |
| Avalonia 12.2.2, .NET 10 | 341 | 461 | 93 | 153 | 235 |
| Swing, Java 27 | 320 | 357 | 91 | 167 | 282 |

At rest every one of them uses less than 1 ms of processor time a second. Rally's was too little to count: under 0.2 ms a second, with 0.2 idle wake-ups or fewer.

Not alike: each program tells its own first frame, and racket/gui has no signal for it, so its time is when its events had run out. Swing's window has no title bar.

### The tree and the grid, 100,000 rows *

    RALLY_HOST=headless racket rally-tools/host-bench.rkt --only tree,tree-open,grid,grid-styled        # and RALLY_HOST=cocoa RALLY_HIDDEN=1

| Scenario | No window p50 | p95 | max | Mac window, GPU p50 | p95 | max | over 8 ms, of 200 |
|---|---|---|---|---|---|---|---|
| tree scrolled | 1.21 | 1.40 | 1.65 | 1.25 | 2.28 | 6.62 | 0 |
| a branch opened or closed | 14.79 | 16.86 | 18.96 | 16.52 | 18.89 | 23.79 | 200 |
| grid of 50 columns scrolled | 3.79 | 4.22 | 7.15 | 3.48 | 5.29 | 8.42 | 3 |
| with styles, merged cells, uneven rows | 3.74 | 4.18 | 14.05 | 3.69 | 7.21 | 17.29 | 6 |

KB that Racket holds beside the data, shown and then after 500 places (`--list-memory --frames 500`):

| Rows | list | tree | grid |
|---|---|---|---|
| 1,000 | 15,397, 15,363 | 13,630, 15,209 | 14,870, 11,017 |
| 100,000 | 15,404, 24,608 | 25,149, 27,867 | 14,833, 21,235 |
| 1,000,000 | 14,449, 24,315 | 111,945, 122,189 | 9,225, 15,296 |

A list's and a grid's follow the viewport. A tree's follows its open rows, about 100 bytes for each.

### Collections

    PLTSTDERR=debug@GC RALLY_HOST=cocoa RALLY_HIDDEN=1 racket rally-tools/host-bench.rkt --only typing,scroll,theme --frames 1000        *
    PLTSTDERR=debug@GC RALLY_HOST=cocoa RALLY_HIDDEN=1 racket rally-tools/editor-bench.rkt --only note,large,rich --keys 600 --report

A small one takes 0 to 1 ms at p95. A full one takes 39 to 51 ms, which is three frames. Scrolling the list and typing in a field had none in 1,000
frames, besides those the tool asks for. Typing into 60,000 lines in the demo editor had one every 2.1 to 2.8 s: 134 GB were allocated
in 18 s.

| Editor, ms | key at once p50 | p95 | slowest | through the host p50 | p95 | its work p50 |
|---|---|---|---|---|---|---|
| note | 1.87 | 3.07 | 10.85 | 8.77 | 11.92 | 8.33 |
| large | 2.51 | 3.65 | 7.44 | 3.49 | 5.62 | 3.30 |
| rich | 1.15 | 2.08 | 6.12 | 6.40 | 8.57 | 6.01 |

Through the host the keys are 40 to 56 ms apart, and the same work takes up to five times as long. The GPU going to rest in between may be why; it wasn't measured
without the GPU.

### Before #412

`RALLY_HOST=headless racket rally-tools/host-bench.rkt`, ms, 200 frames, 30 for `layout-first`:

| Scenario | p50 | p95 | max |
|---|---|---|---|
| typing | 0.28 | 0.37 | 0.79 |
| hover | 0.11 | 0.14 | 0.38 |
| scroll | 0.65 | 0.73 | 0.96 |
| full | 3.51 | 3.81 | 3.91 |
| theme | 3.81 | 4.09 | 4.33 |
| ground | 2.70 | 3.01 | 3.51 |
| layout-first, 10,000 boxes | 56.54 | 59.05 | 60.28 |
| layout-one of them | 0.21 | 0.23 | 0.54 |

`racket rally-tools/engine-bench.rkt`, ms, of some scenarios:

| Scenario | 1,000 | 10,000 |
|---|---|---|
| deep-frame1 | 9.4 | 62.2 |
| deep-theme | 2.95 | 31.68 |
| keyed-remove | 3.31 | 315.55 |
| keyed-first | 5.41 | 616.44 |
| keyed-reverse | 5.43 | 617.81 |

The keyed list grows with the square of its rows. When #131 was closed each took about 60 ms at 10,000.

### Text, 0.10 against the version before

98e5b31 and bfe2f96 in turn, six times each, `rally-text/bench/bench.rkt run`, 10 MB in 244,522 lines. No figure differs: a key takes 31 µs in a document with
its history and 1.8 to 1.9 in the text alone, a line's place 0.5. The compiled code of the text, its changes, state and history is the same, byte for byte.

## macOS, 2026-12-23 (rally #14, #26, #376)

MacBook with an Apple M5 (10 GPU cores, 24 GB), macOS 27.0.1, Racket 9.3, develop at f9f6529, a laptop in use (load 2 to 3). Each
figure is the median of three runs of 200 frames, 30 for `layout-first`; p95 and max are the medians of the runs' own. Milliseconds.
The window is 1200x800 points at scale 2, 2400x1600 pixels, with a list of 100,000 rows.

    RALLY_HOST=headless racket rally-tools/host-bench.rkt
    dotnet run -c Release --project rally-tools/avalonia-bench
    RALLY_HOST=cocoa RALLY_HIDDEN=1 racket rally-tools/host-bench.rkt                  # and with RALLY_GPU=off

Compile the host first (`raco make rally/private/host/cocoa/*.rkt`): it is loaded when it runs, and otherwise compiled at each start.

### Off screen, against Avalonia 12.2.2

Both draw with Skia on the processor into memory, with nothing shown and no screen reader. .NET 10.0.12, Release, after 200 frames to
warm up.

| Scenario | Rally p50 | p95 | max | Avalonia p50 | p95 | max |
|---|---|---|---|---|---|---|
| typing in a field | 0.28 | 0.38 | 0.79 | 3.30 | 3.63 | 5.06 |
| hover | 0.11 | 0.14 | 0.30 | 1.58 | 2.45 | 9.87 |
| scroll, 100,000 rows | 0.64 | 0.72 | 1.04 | 2.49 | 3.37 | 14.19 |
| theme switched | 3.78 | 4.15 | 5.02 | 4.58 | 5.96 | 12.48 |
| ground: all repainted | 2.64 | 3.02 | 3.44 | 2.82 | 3.69 | 11.35 |
| layout-first, 10,000 boxes | 56.91 | 59.90 | 59.93 | 49.28 | 59.17 | 82.65 |
| layout-one of them | 0.21 | 0.23 | 0.54 | 0.01 | 0.02 | 0.08 |
| start to first frame, a smaller window | 299 | | | 316 | | |

Not alike in everything: the controls are each toolkit's own, with other heights and decorations; Avalonia's list moves three rows a
frame and Rally's about two; Avalonia hands work to a compositor, whose tick is counted in. Its headless platform is made for tests.
The start is the median of nine launches of Rally and five of Avalonia.

### The 100,000-row list

Budget: 8 ms a frame. Every frame of `scroll` in the tables held it: the slowest took 1.05 ms off screen, and in a window 7.92 on the
GPU and 7.50 on the processor. In eight more runs on the GPU, three frames of 1,600 took longer, 8.6 ms at most. `rally-tools/engine-bench.rkt`, at scale 1, has 0.3 ms a frame for rows whose heights a function tells and
1.1 ms for rows as high as their content.

What Racket holds beside the data (`--list-memory --frames 500`), KB, of which 15,360 is the window's frame:

| Heights | Rows | Shown | After 500 places from first to last |
|---|---|---|---|
| equal | 1,000 | 15,397 | 15,427 |
| equal | 100,000 | 15,332 | 24,508 |
| equal | 1,000,000 | 14,449 | 24,041 |
| told | 1,000,000 | 14,436 | 22,417 |
| content | 1,000,000 | 13,964 | 19,147 |

So it follows the viewport and not the rows. What scrolling adds does not go on growing: after 2,000 places it was 27,392 KB
with 100,000 rows and 21,267 KB with 1,000,000.

### The tree and the grid

Measured on 24 December: above.

The same commands with `RALLY_HOST=gtk` on Linux and `RALLY_HOST=win32` on Windows measure a real window there, which shows and may take the
focus. That has not been done either.

### A Cocoa window, GPU and processor

A real window on its display with nothing to see (`RALLY_HIDDEN=1`). It did not take the focus. A frame ends when the pixels are in
the surface that Core Animation shows, and on the GPU when that is done with them.

| Scenario | GPU p50 | p95 | max | Processor p50 | p95 | max |
|---|---|---|---|---|---|---|
| typing | 1.49 | 3.11 | 6.52 | 1.22 | 3.00 | 3.54 |
| hover | 1.22 | 2.17 | 3.81 | 1.02 | 1.98 | 5.97 |
| scroll | 1.54 | 2.83 | 7.73 | 2.07 | 2.36 | 4.10 |
| full: restyled and repainted | 4.31 | 6.43 | 9.01 | 5.46 | 7.17 | 11.25 |
| theme | 4.60 | 6.77 | 9.62 | 5.73 | 6.28 | 8.06 |
| ground | 3.42 | 4.33 | 7.81 | 4.56 | 6.07 | 6.98 |
| glass over the scrolling list | 1.06 | 2.40 | 7.64 | 5.98 | 11.45 | 12.08 |
| layout-first, 10,000 boxes | 83.09 | 88.07 | 89.12 | 81.81 | 85.53 | 87.12 |
| layout-one of them, before #399 | 21.23 | 23.46 | 24.28 | 20.57 | 20.97 | 21.60 |
| layout-one of them, after | 0.46 | 0.89 | 2.05 | | | |

| | GPU | Processor |
|---|---|---|
| MB of the process, one window at rest | 405 | 311 |
| two windows | 462 | 368 |
| four windows | 534 | 442 |
| ms from launch to the first frame | 467 | 426 |

Before #399 every changed frame of a Cocoa window read its whole accessibility tree, and the other rows still have that in them. Now
a window does once a client has asked it, such as VoiceOver; `layout-one` then costs as before.

Not measured: 4K, since this display has no room for such a window (the largest was 1249x895 points, where the figures are alike);
battery use; a window that is seen, whose compositing by the system is not in these figures.

## Typing on Linux and Windows, 2026-12-24 (rally #406)

GitHub's machines, which are shared and have no graphics card. So this shows what is badly slow, and not what a person would feel. No real
Windows PC or Linux desktop was measured. The systems had different processors: do not compare them with each other. Started by the
tags of `.github/workflows/bench.yml`:

| System | Machine | Commit | Run |
|---|---|---|---|
| Windows Server 2025 | 4 processors of an AMD EPYC 9V45, 16 GB | 53c7e39 | [bench-all-1](https://github.com/marctjones/rally/actions/runs/51585975849) |
| Ubuntu 24.04, X11 (Xvfb) and Wayland (Weston, headless) | 4 processors of an AMD EPYC 7763, 15 GB | 341943a | [bench-linux-2](https://github.com/marctjones/rally/actions/runs/51587733577) |

One run each of `racket rally-tools/editor-bench.rkt --report`, 200 keys a scenario each way, in a window of 1000x700 at scale 1. Linux stopped
in bench-all-1 after two scenarios, on a fault in the completion list that 341943a has the fix of. Milliseconds.

*Total* is from the queued key to its frame handed to the window system: the program's *work*, and the *wait* for the host's loop and the
frame clock. *At once* is the same key with its frame made without waiting, and *with the host's turn* adds what the host does after it.
The scenarios are described in the tool. It does not print the slowest key of the total.

### Windows

| Scenario | total p50 | total p95 | work p50 | wait p50 | wait p95 | at once p50 | p95 | slowest | with the host's turn p50 |
|---|---|---|---|---|---|---|---|---|---|
| note | 3.29 | 4.80 | 3.03 | 0.25 | 0.43 | 2.47 | 3.23 | 4.13 | 2.51 |
| program | 4.29 | 5.06 | 3.99 | 0.28 | 0.37 | 2.80 | 3.71 | 4.96 | 2.86 |
| large | 5.19 | 20.55 | 4.30 | 0.82 | 16.38 | 3.39 | 4.05 | 8.45 | 3.41 |
| long-line | 4.72 | 6.21 | 4.39 | 0.31 | 0.39 | 3.67 | 4.58 | 10.55 | 3.72 |
| split | 6.29 | 7.21 | 5.99 | 0.28 | 0.54 | 4.44 | 5.72 | 9.79 | 4.48 |
| decorated | 7.34 | 8.02 | 7.02 | 0.30 | 0.36 | 7.26 | 9.57 | 15.31 | 7.32 |
| rich | 3.03 | 4.13 | 2.83 | 0.18 | 0.31 | 2.72 | 3.42 | 6.07 | 2.75 |
| rich-cell | 8.17 | 13.61 | 7.85 | 0.30 | 0.59 | 6.76 | 8.47 | 16.25 | 6.82 |
| rich-marked | 11.82 | 16.10 | 11.59 | 0.24 | 0.33 | 5.92 | 8.34 | 11.47 | 5.99 |

### X11

| Scenario | total p50 | total p95 | work p50 | wait p50 | wait p95 | at once p50 | p95 | slowest | with the host's turn p50 |
|---|---|---|---|---|---|---|---|---|---|
| note | 6.00 | 6.65 | 5.43 | 0.54 | 0.63 | 4.38 | 5.56 | 5.91 | 5.34 |
| program | 6.56 | 7.04 | 6.04 | 0.50 | 0.76 | 6.12 | 7.92 | 10.14 | 11.30 |
| large | 8.42 | 10.42 | 7.85 | 0.52 | 1.93 | 6.85 | 8.02 | 9.70 | 11.48 |
| long-line | 7.89 | 8.62 | 7.35 | 0.55 | 0.64 | 6.35 | 7.57 | 13.49 | 11.39 |
| split | 9.91 | 10.49 | 9.47 | 0.44 | 0.52 | 8.72 | 10.89 | 13.54 | 14.74 |
| decorated | 11.33 | 12.46 | 10.80 | 0.51 | 0.72 | 12.66 | 15.02 | 20.87 | 19.53 |
| rich | 6.44 | 6.93 | 5.98 | 0.43 | 0.50 | 5.45 | 6.60 | 9.38 | 7.35 |
| rich-cell | 13.74 | 14.68 | 13.27 | 0.46 | 0.55 | 14.38 | 15.25 | 26.50 | 21.14 |
| rich-marked | 20.35 | 23.92 | 19.84 | 0.53 | 0.62 | 11.74 | 15.49 | 16.81 | 18.41 |

### Wayland

| Scenario | total p50 | total p95 | work p50 | wait p50 | wait p95 | at once p50 | p95 | slowest | with the host's turn p50 |
|---|---|---|---|---|---|---|---|---|---|
| note | 5.55 | 6.19 | 5.23 | 0.31 | 0.36 | 4.02 | 5.08 | 5.81 | 4.42 |
| program | 6.14 | 6.58 | 5.83 | 0.29 | 0.34 | 5.41 | 7.11 | 7.76 | 6.12 |
| large | 7.86 | 9.98 | 7.51 | 0.32 | 1.45 | 6.45 | 7.84 | 10.12 | 7.45 |
| long-line | 7.48 | 8.23 | 7.16 | 0.32 | 0.37 | 5.76 | 6.89 | 13.78 | 6.43 |
| split | 9.75 | 10.27 | 9.45 | 0.31 | 0.37 | 8.77 | 10.94 | 15.31 | 10.99 |
| decorated | 11.00 | 11.98 | 10.67 | 0.32 | 0.59 | 12.43 | 14.61 | 18.87 | 17.35 |
| rich | 6.30 | 6.98 | 5.98 | 0.31 | 0.37 | 5.13 | 6.22 | 9.31 | 5.72 |
| rich-cell | 13.81 | 14.60 | 13.46 | 0.33 | 0.39 | 14.44 | 15.80 | 25.60 | 19.74 |
| rich-marked | 19.74 | 23.32 | 19.35 | 0.36 | 0.42 | 11.44 | 15.68 | 19.74 | 15.11 |

### Against 16 ms

- Total, median: only `rich-marked` on Linux is over, at 20.35 on X11 and 19.74 on Wayland. Nearly all of it is work. It takes about 8 ms
  more than the same key at once, on Windows 6. The cause is found and mended: below.
- Total, p95: `rich-marked` on all three, and `large` on Windows (20.55), where the wait has a p95 of 16.38.
- At once: no median is over. The slowest key is over in `rich-cell` on all three (26.50 at most), and in `decorated` and `rich-marked` on Linux.
- With the host's turn, medians over: `decorated` and `rich-cell` on X11 and Wayland, and `rich-marked` on X11.
- A key in a cell of the 500-row table has a total of 13.74 and 13.81 on Linux and 8.17 on Windows, 5 to 8 ms more than one in a paragraph
  of the same text. The figures do not tell the reading of the table from the rest of that.

### Linux again, after the fix for `rich-marked`

Each key typed in styled text set the style on its character, and one step of undo kept that for each key, so the next key went through
all that were typed before it. The steps are joined now. [bench-linux-3](https://github.com/marctjones/rally/actions/runs/51591022716), of
commit 75ea0b3, on the same day: Ubuntu 24.04, 4 processors of an AMD EPYC 9V45, 15 GB, shared and with no graphics card.

That is a faster processor than the first run's, and every other scenario took a half to two thirds of its time there without a change
to it. So compare within a run: `rich-marked` took 3.2 times `rich`, the same text in a plain paragraph, on X11 and 3.1 on Wayland. It
takes 1.2 and 1.1 times now. No median and no p95 is over 16 ms. The slowest key at once is, in `rich-cell`: 18.11 and 17.87.

X11:

| Scenario | total p50 | total p95 | work p50 | wait p50 | wait p95 | at once p50 | p95 | slowest | with the host's turn p50 |
|---|---|---|---|---|---|---|---|---|---|
| note | 3.71 | 4.34 | 3.40 | 0.30 | 0.43 | 2.30 | 3.01 | 3.79 | 2.46 |
| program | 3.93 | 4.32 | 3.63 | 0.28 | 0.39 | 2.95 | 3.98 | 4.71 | 3.34 |
| large | 5.02 | 6.21 | 4.62 | 0.40 | 1.35 | 3.54 | 4.64 | 7.79 | 3.96 |
| long-line | 4.72 | 5.45 | 4.41 | 0.30 | 0.41 | 3.23 | 3.95 | 8.77 | 3.50 |
| split | 5.37 | 5.75 | 5.09 | 0.28 | 0.38 | 4.31 | 5.40 | 8.82 | 4.79 |
| decorated | 6.30 | 6.81 | 6.00 | 0.30 | 0.53 | 6.48 | 8.26 | 12.25 | 8.34 |
| rich | 3.54 | 4.10 | 3.27 | 0.26 | 0.36 | 2.47 | 3.09 | 7.84 | 2.62 |
| rich-cell | 7.21 | 7.81 | 6.89 | 0.30 | 0.39 | 6.67 | 7.69 | 18.11 | 10.00 |
| rich-marked | 4.29 | 5.04 | 3.99 | 0.28 | 0.36 | 2.90 | 3.63 | 7.53 | 3.11 |

Wayland:

| Scenario | total p50 | total p95 | work p50 | wait p50 | wait p95 | at once p50 | p95 | slowest | with the host's turn p50 |
|---|---|---|---|---|---|---|---|---|---|
| note | 3.36 | 4.18 | 3.15 | 0.20 | 0.26 | 2.08 | 2.70 | 4.80 | 2.17 |
| program | 3.68 | 4.06 | 3.47 | 0.19 | 0.25 | 2.51 | 3.66 | 4.22 | 2.73 |
| large | 4.69 | 5.71 | 4.44 | 0.24 | 1.14 | 3.13 | 4.09 | 7.17 | 3.27 |
| long-line | 4.52 | 5.20 | 4.30 | 0.20 | 0.27 | 3.10 | 3.91 | 7.65 | 3.25 |
| split | 5.56 | 5.93 | 5.36 | 0.20 | 0.25 | 4.10 | 5.27 | 9.81 | 4.37 |
| decorated | 6.57 | 7.05 | 6.34 | 0.21 | 0.39 | 6.49 | 8.10 | 13.18 | 7.46 |
| rich | 3.62 | 4.13 | 3.43 | 0.19 | 0.26 | 2.52 | 3.08 | 7.15 | 2.60 |
| rich-cell | 7.41 | 8.14 | 7.18 | 0.21 | 0.27 | 6.65 | 7.80 | 17.87 | 7.08 |
| rich-marked | 3.97 | 4.69 | 3.78 | 0.17 | 0.25 | 2.73 | 3.46 | 7.34 | 2.84 |

## Typing in a long undo step, before and after 0.16

A step of undo kept what was typed in it as one string, and each key copied that, so a key took longer the more the step held (#427). It is a rope
now. Single characters typed into 600,000 characters, all in one group, on a shared cloud machine with 4 processors of an Intel Xeon at 2.10 GHz, headless. Median time
of a whole transaction (`apply-transaction`) in ms, with the undo history; the middle one of three runs each:

| In the step already | 0.15 | 0.16 |
|---|---|---|
| up to 1,000 characters | 0.080 | 0.068 |
| 2,000 to 3,000 | 0.175 | 0.076 |
| 5,000 to 6,000 | 0.321 | 0.077 |
| 11,000 to 12,000 | 0.592 | 0.079 |
| All 12,000, together | 4,381 | 958 |

A step that replaces every character of a stretch one by one still grows with its length, as each character has its own place to go back to: 6,000 of them took
91 s and take 29.

## A change with a screen reader on, before and after 0.17

`RALLY_HOST=headless racket rally-tools/host-bench.rkt --only layout-one --accessible`: one of 10,000 boxes gets another width, 200 frames, the
accessibility tree read after each (#399). Linux x86_64 on a cloud machine with 4 cores, 25 December 2026, two runs of each in turn. The machine is slower than
the Mac of the other tables, where it was about 23 ms before.

| | Frame, median | 95 of 100 within |
| --- | --- | --- |
| 0.16 (e50873c) | 78 and 81 ms | 93 and 84 ms |
| 0.17 | 1.1 and 1.1 ms | 1.3 and 1.3 ms |
| 0.17 with no reader | 0.9 ms | 1.1 ms |

What the kept tree holds: 210 MB in the process at the end, against 207 MB in 0.16.

## An extension in a program of its own (#503)

`rally-tests/extensions/counter.rkt` in the sandbox, with the headless host. Linux x86_64 on a cloud machine with 4 cores, 29 December 2026, three runs.

| | |
| --- | --- |
| From `start-extension` to its first view in the window | 530 to 560 ms |
| A click in its view, until the window shows the extension's answer, median | 2.6 to 3.5 ms |
| The same, 95 of 100 within | 3.5 to 4.8 ms |
| Memory of the extension's process | 131 to 133 MB |

Racket by itself takes 62 MB of that. The rest is `rally/describe` with Racket's contracts, about 45 MB of it in use and the remainder empty heap. An application that starts no extension loads none of this. macOS and Windows weren't measured.

In an application made by `raco rally-bundle` (#668) a compiled extension takes 127 MB and one that is source 176 MB, since it is compiled in the process; from source it is 137 and 146 MB. The bundle grows by 76 MB on disk, of which 50 MB are
Racket's runtime and 26 MB the modules, and by 25 MB when compressed.

## A row that changes in a scrolled list, 0.57 and 0.58 (#686)

`RALLY_HOST=headless racket rally-tools/engine-bench.rkt --sizes 300,3000,10000 --only scrolled-one,scrolled-all,scrolled-each-one,scrolled-each-all --runs 9`:
a list of texts in a scroll area with a bar, another text for one of them or for all, and the frame after it. Linux x86_64 on a cloud machine with 4 cores,
29 December 2026, one run of each, medians in ms. Such a machine's times vary by a fifth and more from run to run.

| | Rows | 0.57 | 0.58 |
| --- | --- | --- | --- |
| One of a `keyed-view` | 300 | 5.9 | 1.5 |
| | 3,000 | 51 | 7.7 |
| | 10,000 | 172 | 29 |
| One of the language's `each` | 300 | 6.9 | 2.0 |
| | 3,000 | 63 | 15 |
| | 10,000 | 249 | 61 |
| All of a `keyed-view` | 300 | 7.4 | 4.6 |
| | 3,000 | 66 | 48 |
| | 10,000 | 260 | 169 |
| All of an `each` | 300 | 8.8 | 5.9 |
| | 3,000 | 87 | 60 |
| | 10,000 | 319 | 243 |

A scroll area with a bar laid out all it holds twice at any change, once in its whole width to see whether it needs the bar and once beside it, and painted all
of it again. It asks for the height now, and lays out and paints the row that changed. What is left for one row grows with the list, since the list is compared
item by item with the one before.

## A frame while scrolling, 0.77 and 0.78, Linux, 2026-12-31

Four cores of a cloud machine, Racket 9.3, headless, a window of 1440 x 900 units. Milliseconds for a turn of the wheel with its frame, and in brackets the processor time of all threads; medians, the lower of two runs in turn.

| | 0.77, twice as dense | 0.78 | 0.77, one pixel to a unit | 0.78 |
|---|---|---|---|---|
| a form | 7.1 (7.3) | 5.5 (11.3) | 4.2 (4.4) | 4.1 (4.3) |
| a table | 5.7 (5.8) | 3.7 (8.6) | 3.1 (3.3) | 2.8 (2.9) |
| rich text | 2.9 (3.1) | 2.1 (5.1) | 1.5 (1.6) | 1.5 (1.6) |
| plain text | 2.0 (2.2) | 1.5 (3.4) | 1.1 (1.2) | 1.1 (1.1) |
| a list | 1.4 (1.5) | 1.3 (3.4) | 0.7 (0.7) | 0.7 (0.7) |

The first two columns are frames of 5.2 million pixels, which 0.78 draws on four cores (#759). At 2.6 and 3.7 million pixels several cores took 0 to 25 % less time for some 40 % more processor time, and at 0.7 and 1.3 million mostly more time, so frames below 4 million pixels
stay on one. The most memory that this used was 373 MB with 0.77 and 343 with 0.78 in the dense window, 290 and 292 in the other.

## Scrolling Chinese text, 0.78 and 0.79, Linux, 2026-12-31

Four cores of a cloud machine, Racket 9.3, headless, a text view of 1280 x 800 units at two pixels to a unit, 1,500 lines of 60 to 180 characters out of 3,000, the common ones most often. Milliseconds for a turn of the wheel with its frame, 200 down, 200 back and
200 down again; the 95th in a hundred. With 0.78 one frame in twenty drew its letters again, for want of room to keep them (#760).

| | 0.78 | 0.79 |
|---|---|---|
| Chinese, down | 57.0 | 4.6 |
| Chinese, back | 49.7 | 2.1 |
| Chinese, down again | 50.0 | 2.1 |
| English, down | 2.1 | 2.2 |

The most memory used was 298 and 296 MB. The frames of the table above took as long as with 0.78.

## A frame in a real window, 0.78 and 0.80, Linux and Windows, 2026-12-31

A list of 5,000 rows, one pixel to a unit. Milliseconds from a turn of the wheel until the frame is handed to the window system; medians of 80 frames or more, and the range over the runs, which took both versions in turn.

| | 0.78 | 0.80 |
|---|---|---|
| Linux (Xvfb, a cloud machine), 2400 x 1350 | 6.7 to 6.9 | 2.7 to 3.1 |
| Linux, 1200 x 800 | 2.2 to 2.4 | 1.4 |
| Windows (GitHub's machine), 1024 x 689 | 1.4 to 1.7 | 1.2 to 1.4 |
| Windows, 848 x 605 | 1.5 to 1.8 | 1.2 to 1.4 |

A new size costs what it did. On Linux the process held 286 MB for 305 in the large window. Windows was measured in small windows only, since the machine's screen is no larger.

## A document as a PDF, 0.78 and 0.81, Linux, 2026-12-31

A text of 1,500 paragraphs, 300 pages of A4, on a cloud machine, headless; the later two of three runs. The pages say what is on them now (#766).

| | 0.78 | 0.81 |
|---|---|---|
| `paginate-text` | 148 to 153 ms | 199 to 200 ms |
| `pages->pdf` | 78 to 79 ms | 78 to 80 ms |
| the file | 304 KB | 510 KB |
| memory in use after it | 183 MB | 181 MB |

A photograph of 512 x 512 in a JPEG of 77 KB makes a PDF of 79 KB, for 752 KB as pixels (#763).
