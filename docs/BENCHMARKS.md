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
