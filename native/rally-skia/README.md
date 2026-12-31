# rally-skia

Skia for Rally: rust-skia 0.159.0 behind eighteen C functions, fourteen that every system has and four for the Mac's GPU.
Rally's Skia backend (`rally/private/drawing/skia/`) draws everything with it, so without the library Rally does not start (#364, #386).
What was measured before it was built is on the branch `claude/skia-trial`, in the README there.

    cargo build --release      a prebuilt Skia is fetched; no C++ compiler builds it
    cargo test --release
    racket smoke.rkt           the built library from Racket

## The interface

Everything goes over as numbers: a list of f64 words, and ids for shaped text and pictures. Any thread may call:
one lock lets in one at a time. The GPU, the reason of an error and bytes to be copied belong to the thread that called. A function that cannot do its work says so in its answer, and `rs_error` says why; bad input does not
crash it. Pointers and the sizes given with them are trusted.

| Function | What it does |
|---|---|
| `rs_interface` | the number of this interface, for a caller made for another one. It goes up when a function changes |
| `rs_font` | makes a font file's bytes known by a family name |
| `rs_families` | the names of the families text can be drawn in |
| `rs_shape` | shapes a paragraph of runs, wrapped or not, its first line or its others set in; gives an id and the lines. Direction 0 is left to right, 1 right to left, -1 the first letter's. Justified or not |
| `rs_lines` | the lines again, for more than there was room for |
| `rs_clusters` | the glyph clusters, for carets and selections. Only when asked: once a text was drawn it is laid out again for them, since Skia's paragraph is let go of |
| `rs_caret`, `rs_hit`, `rs_range_rects`, `rs_step` | where the caret for a position is, which position is at a point, the rectangles of a range, and the caret one step left or right as drawn. Asked of the paragraph's caret stops (`src/stops.rs`): its clusters cut by the characters a reader sees, worked out at the first question and kept with it. A label is shaped again for them, not laid out as a paragraph |
| `rs_stops` | those stops, as `rs_clusters` tells clusters |
| `rs_breaks` | where words, sentences, lines or characters as the reader sees them begin and end in a text, from the ICU that Skia carries (`src/breaks.rs`). Chinese, Japanese and Thai words are found by its dictionaries. The rules are Chrome's: `foo.bar` is two words. Skia's data has no sentence rules, so ICU's own are compiled from their text |
| `rs_forget` | lets go of shaped text, a picture or a kept layer |
| `rs_layer` | an id for a layer that the paint functions keep from frame to frame (operation 17) |
| `rs_image` | copies pixels in as a picture |
| `rs_decode` | a picture file's pixels, in sRGB, whatever profile the file has. One with more than the caller allows is told apart, by its size, before there is room made for them |
| `rs_photo` | a JPEG file as a picture for pages: a PDF gets the file's own bytes, or a new JPEG where the file is turned or its colours are not sRGB's |
| `rs_encode` | pixels as a PNG or JPEG file |
| `rs_path_join` | what is in either of two paths, in both, or in the first alone, as a path's words |
| `rs_path_contains` | whether a place is inside a path |
| `rs_path_along` | how long a path is, and the place and direction at a distance along it |
| `rs_paint` | lays a display list on pixels in memory (premultiplied BGRA), whole or only the damage |
| `rs_pdf`, `rs_pdf_page`, `rs_pdf_end` | write a PDF of display lists, a page each: each call answers the next bytes of the file, so that no more than a page's pictures are held. Its text can be searched, Arabic too. `rs_pdf` takes what the document says of itself, and the structure of all of its pages, for screen readers: headings, tables, descriptions of pictures. Operations 24 to 26 say what belongs to which part, and where links go. Bookmarks are made of the headings |
| `rs_xps`, `rs_xps_page`, `rs_xps_end` | write such pages as an XPS document, which is what Windows prints: each call answers the next bytes of the file, so that no more than a page is held. Skia as it is built here has no XPS, so `src/xps.rs` reads the display list itself. Text is text in its own font, embedded whole; a font that may not be embedded, or one that varies and is not at its default, is drawn as outlines. Blurs, filters and letters in colours are pictures at 300 dots to the inch |
| `rs_error` | why the last call could not |
| `rs_gpu_open`, `rs_gpu_paint`, `rs_gpu_read`, `rs_gpu_close` | macOS: the same list into a Metal texture the host owns, and its pixels. When it cannot, `rs_paint` still can |

The words of a run, a line and a cluster are at the top of `src/text.rs`; those of a display list at the top of `src/frame.rs`; what `rs_pdf` takes at the top of `src/pdf.rs`.

## The package

`rally-tools/native-packages.rkt` makes `rally-skia-<platform>-<set>` for macOS, Linux and Windows, on two kinds of processor each, with the texts in `licenses/`: those of Skia,
rust-skia and the C libraries inside this version of Skia, at the revisions its `DEPS` file names. A new version of Skia needs them again.

On Linux the library uses the desktop's libstdc++, Fontconfig and FreeType, and the glibc of Ubuntu 22.04 (2.35) or later. On Windows the
package's library has Microsoft's C++ runtime linked in and needs nothing that Windows 10 does not have; for that the tool has cargo
compile Skia, since none is published that way (rust-skia #616). One that `cargo build` makes needs the runtime, which Visual Studio brings.

## What a caller has to know

- `rs_paint` draws a list that changes 4 million pixels or more in up to four bands of rows, a thread each, unless it has glass, a layer, a clip by a path or by a turned box, or large groups with an opacity or a mask. The pixels are those that one thread
  draws, but for a shade of 1 in 255 in some that an edge covers in part. It returns when all are done. With one core, or where no thread can be started, the caller's draws all of it.
- A picture shown at less than half its size is drawn from smaller copies of it, which it is given the first time and keeps: a third more memory. Pages are given the picture as it is.
- Justified lines are as wide as the width given, and wrap where the same text does at its start. The last line, one that a line break
  ends and one with no place to widen are not. The spaces a line starts with, and all up to its last tab, are as they were.
- A line that ends at a soft hyphen (U+00AD) shows a hyphen, which is in the line's width and is that character's cluster. On paper it is in the text once, as the soft hyphen.
- Text that is all of one colour is shaped without it, and each drawing names it. A run may have a colour of its own.
- One unwrapped line of printable ASCII, a single run in a font that has all of those characters, is shaped without a paragraph (`Shaped::label` in `src/text.rs`), in a third of the time. The font, the features, the line's height and
  its baseline are those that a paragraph gave for the same look, and the shaper is the one that paragraphs use, so the glyphs and their places are the same.
- Glass blurs what is under it. Damage that touches glass has to take in all of the glass and three sigma around it.
- In memory a wide blur is made at half or a quarter of the size; the tests hold it within 12 of 255 of the full one. On the
  GPU it is made at full size. On paper there is only the tint.
- Rounded corners cut by a clip can differ by up to 4 of 255 from the same corners drawn whole.
- Of a mask by lightness, and of rings round a focus that go on past the last stop, a page gets something simpler than Skia would write: the mask as a picture at 300 dots to the inch, for Skia's PDF masks by alpha alone, and each ring told by itself, since some readers cannot do them. What is masked stays text and shapes.
- A bookmark has the heading's own letters first and then those of the parts in it, so a heading that has a link in it is best given as parts alone.
- Dashes are worked out here, from the whole path, and not by the canvas, so a part of a frame painted again has the same ones, and so has a PDF. A line of more than a million is drawn whole.
- Skia puts a raised or lowered run on a whole unit from the top of its line.
- Outlines and lines are put on whole pixels as racket/draw's `'aligned` does; operation 15 turns that off.
