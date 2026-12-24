# Measurements

What was measured, on what, and how to do it again. Add a section for another system or a later date; do not mix machines in one table.

## macOS, 2026-12-23 (rally #14, #26, #376)

MacBook with an Apple M5 (10 GPU cores, 24 GB), macOS 27.0.1, Racket 9.3, develop at f9f6529, a laptop in use (load 2 to 3). Each
figure is the median of three runs of 200 frames, 30 for `layout-first`; p95 and max are the medians of the runs' own. Milliseconds.
The window is 1200x800 points at scale 2, 2400x1600 pixels, with a list of 100,000 rows.

    RALLY_HOST=headless racket tools/host-bench.rkt
    dotnet run -c Release --project tools/avalonia-bench
    RALLY_HOST=cocoa RALLY_HIDDEN=1 racket tools/host-bench.rkt                  # and with RALLY_GPU=off

Compile the host first (`raco make host/cocoa/*.rkt`): it is loaded when it runs, and otherwise compiled at each start.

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
GPU and 7.50 on the processor. In eight more runs on the GPU, three frames of 1,600 took longer, 8.6 ms at most. `tools/engine-bench.rkt`, at scale 1, has 0.3 ms a frame for rows whose heights a function tells and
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

Not measured yet. `tools/host-bench.rkt` has the scenarios: `tree` and `grid` scroll 100,000 rows each, against the same 8 ms, `tree-open`
closes and opens a branch, and `--list-memory` has a row for each of the two.

    RALLY_HOST=headless racket tools/host-bench.rkt --only tree,tree-open,grid
    RALLY_HOST=headless racket tools/host-bench.rkt --list-memory --frames 500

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

One run each of `racket tools/editor-bench.rkt --report`, 200 keys a scenario each way, in a window of 1000x700 at scale 1. Linux stopped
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
