# rally-skia (trial, 2026-12-22)

A trial of Skia as Rally's renderer: rust-skia 0.159.0 behind seven C functions. Not for `develop`.
Apple M5, macOS 27, one thread, 3840 x 2160 pixels at scale 2, medians, Mac 94% idle. "Today" is Cairo and Pango.

| Measured | Today | Skia |
|---|---|---|
| Library, arm64 (compressed) | 7.7 MB in 17 files | 10.0 MB (5.1 MB) in 1; with Metal 11.6 MB (5.8 MB) |
| A label never seen before, shaped and measured | 15.7 us | 11.7 us |
| The same label again | 17.0 us | 7.5 us |
| 800 letters wrapped in 500 units | 468 us | 130 us |
| A real screen: 14 buttons, 8 fields, 3 lists, 34 checkboxes | 6.3 ms | 3.1 ms, 0.04 ms of it encoding |
| 1,500 rounded rectangles | 22.1 ms | 3.4 ms, 0.10 ms of it encoding |
| The same 1,500 through SkiaSharp, a call or more each | | 3.3 ms |
| Blur 20 behind a 1920 x 56 toolbar | none | 27.7 ms; at quarter size 3.0 ms; GPU 0.4 ms |
| Blur 20 behind a 600 x 400 panel | none | 44.7 ms (best 26.0); at quarter size 4.8 ms; GPU 0.5 ms |
| Blur 20 behind the whole window | none | 180 ms; at quarter size 38 ms; GPU 1.1 ms |
| The real screen on the GPU, waiting for it | | 0.7 ms; read back into memory 5.9 ms |

GPU figures are from a second run on a busier Mac, off screen, without presenting to a window.

## Windows (GitHub's windows-latest, x64, tag skia-trial-1)

The build took 45 s with the ready Rust and Microsoft compiler there and the prebuilt Skia, nothing else installed.
`rally_skia.dll` is 11.2 MB (5.6 MB compressed). Racket 9.3 loaded it, shaped mixed Latin, Hebrew and Chinese text in
Segoe UI, drew it and wrote a PDF (`trial/windows.rkt`); a label took 19 us on that machine. Not tried: Windows on ARM,
Rally itself on it, and a PC without Microsoft's C++ runtime.

## What it says about the interface

- One call per frame works: `rs_paint(pixels, size, stride, scale, words, count, damage)`. The list is one buffer of f64
  words; ids stand for shaped text and pictures. On this Mac it is no faster than a call per shape; what it buys is
  no Skia object to manage in Racket, and phones, where a call costs much more.
- Text must become data: a list holds text as a closure today, and the trial had to call it to get the id out.
- Colour belongs to the drawing, not the shaping. SkParagraph fixes it when shaping, so glyph runs are read out once
  and drawn in any colour. Underlines and mixed colours need their own fields.
- Shaping returns lines at once and clusters on request, as Rally's text-shaper does. SkParagraph rounds widths unless
  told not to (`apply_rounding_hack`), and counts in UTF-16; Racket counts characters.
- The frame should be allowed to be a texture. Blur is one operation; without a GPU it must be done at reduced size.
- An error is the word where reading stopped. A release needs bounds checks: a bad list can panic here.

## Seen and not solved

- A repaint through a clip differs from a whole paint in 84 bytes of 33 million, by at most 4 of 255 (rounded corners).
- A heart with U+FE0F is drawn black; Pango needed the colour font named too.
- 'auto text direction, underlines, boxes in text, and snapping of outlines to pixels are not done.

## Run it

    cargo build --release                       (in native/rally-skia)
    racket trial/bench.rkt                      timings
    racket trial/check.rkt OUT.png              what they rest on
    cargo build --release --features metal --target-dir target-metal, then RALLY_SKIA_LIB=...  for the GPU lines
