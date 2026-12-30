# Rally's speed from release to release

The same programs on every version, all with one Racket on one machine, and the versions in turn within each round. `docs/BENCHMARKS.md` compares neighbours; this compares all.

    export ADDONS=/tmp/addons                      # a package folder for each version
    git worktree add --detach /tmp/v/0.55 v0.55    # and so for each version
    rally-tools/release-speed/setup.sh /tmp/v 0.55     # its published native libraries, and all of it compiled
    PLTADDONDIR=$ADDONS/0.55 rally-tools/release-speed/prepare.sh /tmp/v/0.55
    rally-tools/release-speed/round.py 1 figures.jsonl /tmp/v 0.54 0.55     # a round; give the next one another number
    rally-tools/release-speed/sum.py figures.jsonl

- `make-api.rkt` finds where each version has the names that the programs use, and writes the adapters.
- `small.rkt`, `grid.rkt`, `note.rkt`: programs with a real window. `first.rkt` launches one and tells when its first frame is out and what memory it takes.
- `work.rkt`: typing, scrolling, lists, tables and a theme's change, headless, from the event to the end of the frame.
- `keys.rkt`: from a key of the X server to its pixels, on Linux.
- `rich` and `rich-cell` are the version's own `editor-bench.rkt`, whose two scenarios are the same from 0.11 on.
- `pauses.py`, with `pauses.sh`, `pauses.c` and `long.rkt`: the longest letters while typing in a large document, on Linux: soon after it is opened, on without a stop, and with pauses. Copy `long.rkt` into the version's `zz` and compile it; `gcc -O2 pauses.c -o pauses -lX11 -lXext -l:libXtst.so.6`. `pauses-sum.py` sums the runs up.
