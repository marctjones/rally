# SkiaSharp's native library instead of rally-skia (trial, 2026-12-22)

Never merge this. SkiaSharp 4.159.0 and HarfBuzzSharp 15.0.0.100, their own Mac libraries out of the NuGet packages, called from Racket
with no .NET, against `native/rally-skia` (skia-safe 0.159.0, the same version of Skia). Apple M5, macOS 27, Racket 9.3.

`backend.rkt` is a whole drawing backend for Rally on SkiaSharp, so Rally's real pages were drawn by both. Of eight scenes, 2400 x 1600
pixels, six come out the same in every byte, blur and shadows too; in the other two (mixed scripts, right-to-left) some lines are one or
two units higher or lower, since `text.rkt` works out line heights around stand-in fonts a little differently.

Ten rounds, the two taking turns, at a load of 3 to 5.5 (`runs.txt`; `python3 -I sum.py runs.txt`). Medians of ten medians, Rust library | SkiaSharp.

| | rally-skia | SkiaSharp |
|---|---|---|
| Page of plain text, in memory | 2.1 ms | 2.2 ms |
| Page of mixed scripts, in memory | 1.7 ms | 1.7 ms |
| 36 cards: shadows, gradients, outlines, labels, in memory | 11.3 ms | 12.0 ms (recorded once and replayed: 11.4) |
| The same under two panes of blur, in memory | 19.1 ms | 19.2 ms |
| Rally's Controls page, in memory | 0.49 ms | 0.46 ms |
| Scrolling a list, in memory / GPU | 1.3 / 0.7 ms | 1.3 / 0.5 ms |
| Plain text, cards, blur on the GPU | 0.6, 2.2, 3.7 ms | 0.6, 2.8, 3.8 ms |
| Racket's own part of the cards frame | 0.25 ms, one call | 0.26 ms, 1,666 calls |
| A new label laid out | 13.7 us | 4.2 us |
| A new paragraph of 90 words, wrapped | 111 us | 119 us |
| A new paragraph in mixed scripts, wrapped | 80 us | 54 us |
| Loading the library | 2.0 ms | 2.1 ms |
| Memory after a first frame, on top | 83 MB | 82 MB |
| Size on arm64 (gzip) | 12.0 MB (6.1) | 9.4 MB (4.2), two files |

GPU figures of one side vary by a factor of two from round to round, so none of the differences there counts. Text is not like with like:
`text.rkt` does less than Skia's paragraph (the list at its top), and goes past Unicode's rules for text that is all ASCII.

PDF of the mixed page: 169 KB against 1,028 KB. Arabic, the family emoji and flags cannot be copied out of SkiaSharp's as written here,
for `text.rkt` does not give Skia the letters behind the glyphs.

    sh fetch.sh                           the two libraries, out of their NuGet packages
    raco make backend.rkt bench.rkt look.rkt start.rkt     by name: backend.rkt is loaded on demand, and slow when it is not compiled
    racket look.rkt ours|sharp FOLDER     the scenes as pictures
    racket bench.rkt ours|sharp           the figures; SHARP_COUNT=1 counts calls
    sh compare.sh 10 OUT                  the two in turn
