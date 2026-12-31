use crate::*;
#[cfg(target_os = "macos")]
use std::ffi::c_void;
use std::ptr::null;

const W: usize = 400;
const H: usize = 200;
const BLACK: f64 = 0xFF000000u32 as f64;
const RED: f64 = 0xFFFF0000u32 as f64;
const WHITE: f64 = 0xFFFFFFFFu32 as f64;

/// A frame of W x H pixels, white, with a list drawn on it at a scale. (b, g, r) at a pixel.
struct Shot(Vec<u8>);
impl Shot {
    fn new() -> Shot { Shot(vec![255; W * H * 4]) }
    fn draw(&mut self, scale: f64, ops: &[f64], rects: &[f64]) -> usize {
        unsafe { rs_paint(self.0.as_mut_ptr(), W as i32, H as i32, W * 4, scale, ops.as_ptr(), ops.len(), rects.as_ptr(), rects.len() / 4) }
    }
    fn of(ops: &[f64]) -> Shot { let mut s = Shot::new(); assert_eq!(s.draw(1.0, ops, &[]), 0, "{}", why()); s }
    fn at(&self, x: usize, y: usize) -> (u8, u8, u8) { let i = 4 * (x + y * W); (self.0[i], self.0[i + 1], self.0[i + 2]) }
    fn count(&self, f: impl Fn((u8, u8, u8)) -> bool) -> usize { (0..H).flat_map(|y| (0..W).map(move |x| (x, y))).filter(|(x, y)| f(self.at(*x, *y))).count() }
    /// the largest difference of a byte
    fn apart(&self, o: &Shot) -> u8 { self.0.iter().zip(&o.0).map(|(a, b)| a.abs_diff(*b)).max().unwrap() }
}
fn why() -> String { unsafe { let mut p = null(); let n = rs_error(&mut p); String::from_utf8_lossy(many(p, n)).into() } }
fn red((b, g, r): (u8, u8, u8)) -> bool { r > 180 && g < 90 && b < 90 }

struct Run<'a>(&'a str, f64, f64, [f64; 3]);      // text, flags, ink, box
/// a run raised by so much, its underline in a colour or, with -1, in the run's
struct Raised<'a>(Run<'a>, f64, f64);
fn plain(t: &str) -> Run<'_> { Run(t, 0.0, -1.0, [0.0; 3]) }
fn shape(runs: &[Run], width: f64, direction: i32) -> (u32, Vec<f64>) { shape_in(runs, width, 0.0, direction) }
fn shape_in(runs: &[Run], width: f64, indent: f64, direction: i32) -> (u32, Vec<f64>) { shape_as(runs, width, indent, direction, 0) }
fn shape_as(runs: &[Run], width: f64, indent: f64, direction: i32, justify: i32) -> (u32, Vec<f64>) {
    let runs: Vec<Raised> = runs.iter().map(|r| Raised(Run(r.0, r.1, r.2, r.3), 0.0, -1.0)).collect();
    shape_raised(&runs, width, indent, direction, justify)
}
fn shape_raised(runs: &[Raised], width: f64, indent: f64, direction: i32, justify: i32) -> (u32, Vec<f64>) {
    static INTER: &[u8] = include_bytes!("../../../rally/private/drawing/fonts/Inter-Regular.ttf");
    assert_eq!(unsafe { rs_font(INTER.as_ptr(), INTER.len(), b"Inter".as_ptr(), 5) }, 1);
    let text: String = runs.iter().map(|r| r.0.0).collect();
    let words: Vec<f64> = runs.iter().flat_map(|Raised(r, by, under)| [r.0.len() as f64, 20.0, 400.0, 5.0, r.1, r.2, r.3[0], r.3[1], r.3[2], *by, *under]).collect();
    let fams = "Inter".repeat(runs.len());
    let mut out = vec![0.0; 100];
    let id = unsafe { rs_shape(text.as_ptr(), text.len(), words.as_ptr(), runs.len(), fams.as_ptr(), fams.len(), width, indent, direction, justify, out.as_mut_ptr(), out.len()) };
    assert!(id > 0, "{}", why());
    (id, out)
}
fn clusters(id: u32) -> Vec<Vec<f64>> {
    let mut out = vec![0.0; 600];
    let n = unsafe { rs_clusters(id, out.as_mut_ptr(), out.len()) };
    out[..n].chunks(6).map(|c| c.to_vec()).collect()
}
fn text_op(id: u32, ink: f64) -> Vec<f64> { vec![7.0, id as f64, -1.0, 10.0, 10.0, ink] }

#[test]
fn a_character_with_fe0f_is_drawn_in_colour() {
    for t in ["❤️", "a❤️b", "❤️‍🔥"] {
        let s = Shot::of(&text_op(shape(&[plain(t)], -1.0, -1).0, BLACK));
        assert!(s.count(red) > 40, "{t}: {} red pixels", s.count(red));
    }
    let s = Shot::of(&text_op(shape(&[plain("1️⃣")], -1.0, -1).0, BLACK));
    assert!(s.count(|(b, _, r)| b > r.saturating_add(60)) > 40, "a blue key");
    // the words round it stay in the drawing's colour
    let s = Shot::of(&text_op(shape(&[plain("word ❤️ word")], -1.0, -1).0, 0xFF00AA00u32 as f64));
    assert!(s.count(|(b, g, r)| g > 140 && b < 60 && r < 60) > 40);
}

#[test]
fn runs_keep_their_colour_and_lines_follow_them() {
    let (id, out) = shape(&[plain("one "), Run("two", 1.0, RED, [0.0; 3]), Run(" three", 4.0, -1.0, [0.0; 3])], -1.0, -1);
    let s = Shot::of(&text_op(id, BLACK));
    let cs = clusters(id);
    let (left, right) = (10.0 + cs[4][3], 10.0 + cs[6][3] + cs[6][4]);
    let base = (10.0 + out[8]) as usize;
    let row = (base + 1..base + 6).find(|y| (0..W).filter(|x| red(s.at(*x, *y))).count() as f64 > right - left - 4.0).expect("a red line under the word");
    assert!(!red(s.at(left as usize - 3, row)) && !red(s.at(right as usize + 3, row)));
    let through = (base - 9..base - 3).any(|y| (right as usize + 8..(10.0 + out[6]) as usize - 2).all(|x| s.at(x, y).0 < 200));
    assert!(through, "a line through the last word");
}

#[test]
fn direction_is_the_first_letters() {
    for (t, rtl) in [("abc שלום", 0.0), ("12 שלום abc", 1.0), ("123", 0.0), ("مرحبا", 1.0)] { assert_eq!(shape(&[plain(t)], -1.0, -1).1[1], rtl, "{t}"); }
    assert_eq!(shape(&[plain("abc")], -1.0, 1).1[1], 1.0, "told");
    let (_, out) = shape(&[plain("שלום")], 300.0, -1);
    assert!((out[4] + out[6] - 300.0).abs() < 1.0, "a line that wraps is flush right: {out:?}");
}

#[test]
fn right_to_left_text_with_no_width_is_a_line_that_starts_at_0() {
    for (t, direction) in [("שלום", -1), ("مرحبا abc", -1), ("abc", 1)] {
        let (id, out) = shape(&[plain(t)], -1.0, direction);
        assert_eq!((out[0], out[1], out[4]), (1.0, 1.0, 0.0), "{t}: {out:?}");
        assert_eq!(out[3], t.chars().count() as f64, "{t}");
        let cs = clusters(id);
        assert!(cs.iter().all(|c| c[3] > -0.5 && c[3] + c[4] < out[6] + 0.5), "{t}: {cs:?} in {}", out[6]);
        assert!(Shot::of(&text_op(id, BLACK)).count(|p| p.0 < 128) > 40, "{t} is drawn");
    }
}

#[test]
fn clusters_count_characters_and_not_bytes() {
    // characters of one to four bytes
    let text = "a\u{e9}\u{23ce}\u{1f600}b\u{23ce}c";
    let spans: Vec<(f64, f64)> = clusters(shape(&[plain(text)], -1.0, 0).0).iter().map(|c| (c[1], c[2])).collect();
    assert_eq!(spans, (0..7).map(|i| (i as f64, i as f64 + 1.0)).collect::<Vec<_>>());
}

#[test]
fn an_indent_moves_the_first_line_or_the_others() {
    let text = "😀 one two three four five six seven eight nine ten";
    let n = text.chars().count() as f64;
    let line = |out: &[f64], i: usize| out[2 + 7 * i..9 + 7 * i].to_vec();     // from to x top width height baseline
    for (indent, xs) in [(30.0, [30.0, 0.0]), (-30.0, [0.0, 30.0])] {
        let (id, out) = shape_in(&[plain(text)], 150.0, indent, 0);
        let count = out[0] as usize;
        assert!(count > 2);
        let lines: Vec<Vec<f64>> = (0..count).map(|i| line(&out, i)).collect();
        assert_eq!((lines[0][2], lines[1][2], lines[2][2]), (xs[0], xs[1], xs[1]));
        assert_eq!((lines[0][0], lines[count - 1][1]), (0.0, n));
        assert!(lines.iter().all(|l| l[2] + l[4] <= 150.5), "{lines:?}");
        for p in lines.windows(2) { assert!(p[0][1] <= p[1][0] && (p[0][3] + p[0][5] - p[1][3]).abs() < 0.01 && p[0][6] < p[1][6], "{p:?}") }
        // each character once, on the line that has it
        let cs = clusters(id);
        for c in &cs { let l = &lines[c[0] as usize]; assert!(l[0] <= c[1] && c[1] < l[1] && c[3] >= l[2] - 0.5, "{c:?} in {l:?}") }
        let mut starts: Vec<i64> = cs.iter().map(|c| c[1] as i64).collect();
        starts.dedup();
        assert!(starts.windows(2).all(|p| p[0] < p[1]), "{starts:?}");
    }
    // a line that does not wrap is only moved
    let (_, out) = shape_in(&[plain("one")], -1.0, 30.0, 0);
    assert_eq!((out[0], out[4]), (1.0, 30.0));
    // right to left, the first line ends sooner at its right edge
    let (_, out) = shape_in(&[plain("שלום שלום שלום שלום שלום שלום")], 100.0, 30.0, -1);
    assert!(out[0] > 1.0 && (out[4] + out[6] - 70.0).abs() < 1.0 && (out[11] + out[13] - 100.0).abs() < 1.0, "{out:?}");
}

/// The words of a line, and the clusters on it from left to right.
fn held(id: u32, n: usize) -> Vec<Vec<f64>> { clusters(id).into_iter().filter(|c| c[0] == n as f64).collect() }
fn right(c: &[f64]) -> f64 { c[3] + c[4] }
/// Text at its start and justified, in a width: the lines of both, and the ids.
fn both(runs: &[Run], width: f64, indent: f64, direction: i32) -> [(u32, Vec<Vec<f64>>); 2] {
    [0, 1].map(|justify| {
        let (id, out) = shape_as(runs, width, indent, direction, justify);
        (id, (0..out[0] as usize).map(|n| out[2 + 7 * n..9 + 7 * n].to_vec()).collect())
    })
}

#[test]
fn justified_lines_fill_the_width_but_for_the_last() {
    for (t, rtl) in [("one two three four five six seven eight nine", false), ("שלום עולם שלום עולם שלום עולם שלום עולם", true)] {
        for indent in [0.0, 24.0, -24.0] {
            let [(_, plain_lines), (id, lines)] = both(&[plain(t)], 150.0, indent, -1);
            assert!(lines.len() > 2);
            for (n, (a, b)) in plain_lines.iter().zip(&lines).enumerate() {
                assert_eq!(a[..2], b[..2], "it wraps as it did");
                let cs = held(id, n);
                for p in cs.windows(2) { assert!((right(&p[0]) - p[1][3]).abs() < 0.05, "no hole between {p:?}") }
                if n + 1 == lines.len() { assert_eq!(a, b, "the last stays"); continue }
                let set_in = if n == 0 { indent.max(0.0) } else { (-indent).max(0.0) };
                let (from, to) = if rtl { (0.0, 150.0 - set_in) } else { (set_in, 150.0) };
                assert!((b[2] - from).abs() < 0.05 && (b[2] + b[4] - to).abs() < 0.05, "line {n} of {t}: {b:?}");
                assert!((cs[0][3] - from).abs() < 0.05 && (right(&cs[cs.len() - 1]) - to).abs() < 0.05, "{cs:?}");
                // only spaces are wider, all by the same
                let wide: Vec<f64> = cs.iter().filter(|c| c[4] > 0.0 && t.chars().nth(c[1] as usize) == Some(' ')).map(|c| c[4]).collect();
                assert!(wide.windows(2).all(|p| (p[0] - p[1]).abs() < 0.05), "{wide:?}");
            }
        }
    }
}

#[test]
fn what_is_not_justified() {
    // no space inside the line, no width, and a line break
    let [a, b] = both(&[plain("internationalisation internationalisation")], 180.0, 0.0, 0);
    assert_eq!(a.1, b.1);
    let [a, b] = both(&[plain("one two three")], -1.0, 0.0, 0);
    assert_eq!(a.1, b.1);
    let [a, b] = both(&[plain("one two\nthree")], 300.0, 0.0, 0);
    assert_eq!((a.1.len(), &a.1), (2, &b.1));
}

#[test]
fn spaces_at_the_ends_of_a_justified_line_and_before_a_tab_stay() {
    // two lead, and three end the first line: those take no share, and no room
    let t = "  one two three   four five six seven";
    let width = shape(&[plain("  one two three")], -1.0, 0).1[6] + 12.0;     // room for these, and not for four
    let [(a, _), (b, lines)] = both(&[plain(t)], width, 0.0, 0);
    let (a, b) = (held(a, 0), held(b, 0));
    assert!((a[0][4] - b[0][4]).abs() < 0.01 && (a[1][4] - b[1][4]).abs() < 0.01, "leading");
    let ends = lines[0][1] as usize;
    assert!(t[..ends].ends_with("   "), "{ends}");
    let (inked, after) = b.split_at(b.len() - 3);
    assert!((right(&inked[inked.len() - 1]) - width).abs() < 0.05 && after.iter().all(|c| c[4] == 0.0 && (c[3] - width).abs() < 0.05), "{after:?}");
    // all up to the last tab is where it was
    let t = "a b\tc d e f g h i j k l m n o p";
    let [(a, _), (b, _)] = both(&[plain(t)], 180.0, 0.0, 0);
    let (a, b) = (held(a, 0), held(b, 0));
    for (x, y) in a.iter().zip(&b).take_while(|(x, _)| x[1] <= 4.0) { assert!((x[3] - y[3]).abs() < 0.05, "{x:?} {y:?}") }
    assert!(b[5][4] > a[5][4] + 0.1, "the space after c is wider");
}

#[test]
fn justified_text_of_both_directions_boxes_and_letters_that_join() {
    let whole = |id: u32, n: usize, to: f64| {
        let cs = held(id, n);
        for p in cs.windows(2) { assert!((right(&p[0]) - p[1][3]).abs() < 0.05, "{p:?}") }
        assert!(cs[0][3].abs() < 0.05 && (right(&cs[cs.len() - 1]) - to).abs() < 0.05, "{cs:?}");
        cs
    };
    let [(a, _), (b, _)] = both(&[plain("abc שלום עולם de fgh ijk lmn opq")], 170.0, 0.0, 0);
    let order = |cs: &[Vec<f64>]| cs.iter().map(|c| c[1] as i64).collect::<Vec<_>>();
    assert_eq!(order(&held(a, 0)), order(&whole(b, 0, 170.0)), "the same order as drawn");
    // a no-break space is one like the others; an accent stays on its letter
    let t = "one\u{A0}two e\u{301}t three four five";
    let [(a, _), (b, _)] = both(&[plain(t)], 120.0, 0.0, 0);
    let (a, b) = (held(a, 0), whole(b, 0, 120.0));
    assert_eq!(a.len(), b.len());
    let more = |i: usize| b[i][4] - a[i][4];
    assert!(more(3) > 0.1 && (more(3) - more(7)).abs() < 0.05 && more(8).abs() < 0.01, "{a:?} {b:?}");
    // a box moves with the letters
    let [(a, _), (b, _)] = both(&[plain("ab "), Run("\u{FFFC}", 8.0, -1.0, [30.0, 10.0, 4.0]), plain(" cd ef gh ij kl")], 120.0, 0.0, 0);
    let (a, b) = (held(a, 0), whole(b, 0, 120.0));
    assert!((b[3][4] - 30.0).abs() < 0.05 && b[3][3] > a[3][3] + 0.1, "{b:?}");
    // Chinese has no spaces, and fills its lines all the same
    let [_, (b, lines)] = both(&[plain("天地玄黄宇宙洪荒日月盈昃辰宿列张")], 110.0, 0.0, 0);
    assert!(lines.len() > 1);
    whole(b, 0, 110.0);
}

#[test]
fn justified_letters_are_drawn_where_their_clusters_are() {
    let (id, out) = shape_as(&[Run("one two three four five six", 1.0, -1.0, [0.0; 3])], 150.0, 0.0, 0, 1);
    let s = Shot::of(&text_op(id, BLACK));
    let (top, base) = (10 + out[5] as usize, (10.0 + out[8]) as usize);
    let dark = |x: usize, rows: std::ops::Range<usize>| rows.clone().any(|y| s.at(x, y).0 < 140);
    // the line under the text has no hole, and ends with the letters
    let row = (base + 1..base + 6).max_by_key(|y| (0..W).filter(|x| s.at(*x, *y).0 < 140).count()).unwrap();
    assert!((12..158).all(|x| dark(x, row..row + 1)) && !dark(163, row..row + 1));
    // letters are in their clusters, and nothing is in the spaces
    for c in held(id, 0).iter().filter(|c| c[4] > 0.0) {
        let (from, to) = ((10.0 + c[3]).ceil() as usize, (10.0 + right(c)).floor() as usize);
        let inked = (from..to).any(|x| dark(x, top..base));
        assert_eq!(inked, "one two three four five six".as_bytes()[c[1] as usize] != b' ', "{c:?}");
    }
}

#[test]
fn text_that_is_empty_has_a_line_as_high_as_its_font() {
    let (_, some) = shape(&[plain("x")], -1.0, -1);
    for width in [-1.0, 300.0] {
        let (id, none) = shape(&[plain("")], width, -1);
        assert_eq!(none[..7], [1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0], "{none:?}");
        assert!((none[7] - some[7]).abs() < 0.01 && (none[8] - some[8]).abs() < 0.01, "{none:?} beside {some:?}");
        assert!(clusters(id).is_empty());
        assert_eq!(Shot::of(&text_op(id, BLACK)).count(|p| p.0 < 255), 0);
    }
}

#[test]
fn clusters_are_characters_in_drawn_order() {
    let (id, out) = shape(&[plain("a😀b שלום")], -1.0, 0);
    assert_eq!((out[2], out[3]), (0.0, 8.0));
    let cs = clusters(id);
    assert_eq!(cs.iter().map(|c| (c[1] as i32, c[2] as i32, c[5] as i32)).collect::<Vec<_>>(),
               [(0, 1, 0), (1, 2, 0), (2, 3, 0), (3, 4, 0), (7, 8, 1), (6, 7, 1), (5, 6, 1), (4, 5, 1)]);
    for p in cs.windows(2) { assert!((p[0][3] + p[0][4] - p[1][3]).abs() < 0.01, "{p:?}") }
    // a letter and its accent are one
    assert_eq!(clusters(shape(&[plain("e\u{301}x")], -1.0, 0).0).len(), 2);
}

/// Texts of every kind, in fonts of the test's own: another test's rs_font would have every shaped text keep its paragraphs.
fn of_every_kind() -> Vec<(&'static str, Vec<f64>, f64, f64, bool)> {
    let one = |t: &str| [t.len() as f64, 20.0, 400.0, 5.0, 1.0, -1.0, 0.0, 0.0, 0.0, 0.0, -1.0].to_vec();
    let boxed = [[1.0, 20.0, 400.0, 5.0, 0.0, -1.0, 0.0, 0.0, 0.0, 0.0, -1.0], [3.0, 20.0, 400.0, 5.0, 8.0, -1.0, 50.0, 40.0, 10.0, 0.0, -1.0], [1.0, 30.0, 700.0, 5.0, 0.0, RED, 0.0, 0.0, 0.0, 4.0, -1.0]].concat();
    let mut all = vec![("a\u{FFFC}b", boxed, -1.0, 0.0, false), ("", one(""), 100.0, 0.0, false)];
    for t in ["a label", "one two three four five six  ", "tabs\tand\tstops, and more than a line of it", "a😀b ❤\u{FE0F} ❤ 漢字 e\u{301}", "say שלום now, سلام and שלום again"] {
        for (width, indent) in [(-1.0, 0.0), (90.0, 0.0), (90.0, 20.0), (90.0, -20.0)] { for justify in [false, true] { all.push((t, one(t), width, indent, justify)) } }
    }
    all
}
fn told(t: &mut text::Shaped, fonts: &text::Fonts) -> Vec<f64> {
    let mut out = vec![0.0; 1200];
    let n = t.tell_clusters(fonts, &mut out).unwrap();
    out.truncate(n);
    out
}
#[test]
fn a_text_that_was_drawn_keeps_its_glyphs_and_not_skias_paragraph() {
    let inter = include_bytes!("../../../rally/private/drawing/fonts/Inter-Regular.ttf");
    let mut fonts = text::Fonts::new();
    fonts.add(inter, "Inter").unwrap();
    for (t, runs, width, indent, justify) in of_every_kind() {
        let families = "Inter".repeat(runs.len() / text::RUN);
        let make = |fonts: &text::Fonts| text::Shaped::new(fonts, t.as_bytes(), &runs, families.as_bytes(), width, indent, -1, justify).unwrap();
        let what = format!("{t:?} in {width}, indent {indent}, justified {justify}");
        let (mut drawn, mut read_first, mut kept) = (make(&fonts), make(&fonts), make(&fonts));
        let clusters = told(&mut read_first, &fonts);
        assert!(read_first.holds_paragraph(), "{what}: it is still to be drawn");
        let pieces = drawn.pieces().len();
        assert_eq!(read_first.pieces().len(), pieces, "{what}");
        assert!(!drawn.holds_paragraph() && !read_first.holds_paragraph(), "{what}: a paragraph is kept");
        for _ in 0..2 {
            assert_eq!(told(&mut drawn, &fonts), clusters, "{what}");
            assert!(!drawn.holds_paragraph(), "{what}: a paragraph is kept after its clusters were read");
        }
        assert_eq!(drawn.pieces().len(), pieces, "{what}");
        // a font that the text would be laid out in from now on
        kept.pieces();
        let mut more = text::Fonts::new();
        more.add(inter, "Inter").unwrap();
        kept.keep(&more).unwrap();
        more.add(include_bytes!("../../../rally/private/drawing/fonts/Inter-SemiBold.ttf"), "Inter").unwrap();
        assert_eq!(told(&mut kept, &more), clusters, "{what}: after a font was added");
    }
}

#[test]
fn a_box_takes_its_place() {
    let (without, _) = (shape(&[plain("ab")], -1.0, 0).1, 0);
    let (id, out) = shape(&[plain("a"), Run("\u{FFFC}", 8.0, -1.0, [50.0, 40.0, 10.0]), plain("b")], -1.0, 0);
    assert!((out[6] - without[6] - 50.0).abs() < 0.5);
    assert!((out[7] - 50.0).abs() < 1.0 && (out[8] - 40.0).abs() < 1.0, "as high as the box: {out:?}");
    let cs = clusters(id);
    assert_eq!(cs.iter().map(|c| (c[1], c[2])).collect::<Vec<_>>(), [(0.0, 1.0), (1.0, 2.0), (2.0, 3.0)]);
    assert!((cs[1][4] - 50.0).abs() < 0.01);
}

#[test]
fn more_lines_than_there_is_room_for() {
    let (id, out) = shape(&[plain(&"word ".repeat(200))], 60.0, 0);
    let need = unsafe { rs_lines(id, [0.0; 1].as_mut_ptr(), 1) };
    assert_eq!(need, 2 + 7 * out[0] as usize);
    assert!(need > 100);
}

#[test]
fn a_colour_is_let_through_once() {
    // black that lets half of the ground through, on white: a fill, and a shadow that is not blurred
    let half = 0x80000000u32 as f64;
    for (name, ops) in [("fill", vec![1.0, 0.0, half, 10.0, 10.0, 100.0, 100.0]), ("shadow", vec![8.0, half, 0.0, 0.0, 0.0, 0.0, 10.0, 10.0, 100.0, 100.0, 0.0])] {
        let (b, g, r) = Shot::of(&ops).at(50, 50);
        assert!([b, g, r].iter().all(|v| v.abs_diff(127) <= 1), "{name}: {b} {g} {r}");
    }
}

#[test]
fn an_outline_on_whole_pixels() {
    // one unit wide, at a place between pixels: whole pixels of one colour, and one wide on every side
    let s = Shot::of(&[4.0, 0.0, BLACK, 1.0, 10.3, 10.4, 20.0, 10.0]);
    assert_eq!(s.count(|p| p == (0, 0, 0)) + s.count(|p| p == (255, 255, 255)), W * H);
    assert_eq!(s.count(|p| p == (0, 0, 0)), 2 * 20 + 2 * 8);
    assert_eq!((s.at(10, 10), s.at(29, 19), s.at(30, 20)), ((0, 0, 0), (0, 0, 0), (255, 255, 255)));
    let s = Shot::of(&[15.0, 1.0, 4.0, 0.0, BLACK, 1.0, 10.3, 10.4, 20.0, 10.0]);
    assert!(s.count(|p| p != (0, 0, 0) && p != (255, 255, 255)) > 40, "smoothed when asked");
}

/// A page of stripes and text to blur.
fn busy() -> Vec<f64> {
    let mut o: Vec<f64> = (0..20).flat_map(|i| [1.0, 0.0, if i % 2 == 0 { BLACK } else { RED }, i as f64 * 20.0, 0.0, 9.0, 200.0]).collect();
    o.extend(text_op(shape(&[plain("some text under the glass")], -1.0, 0).0, BLACK));
    o
}
fn glass(sigma: f64) -> Vec<f64> { let mut o = busy(); o.extend([14.0, 50.0, 40.0, 300.0, 120.0, 12.0, sigma, 1.4, 0x40FFFFFFu32 as f64]); o }

#[test]
fn blur_at_a_reduced_size_looks_like_the_full_one() {
    for sigma in [3.0, 5.0, 10.0, 24.0] {
        let small = Shot::of(&glass(sigma));
        let mut o = vec![11.0, 1.0, 0.0, 0.0, 400.0, 200.0];     // inside a group Skia blurs at the full size
        o.extend([1.0, 0.0, WHITE, 0.0, 0.0, 400.0, 200.0]);
        o.extend(glass(sigma));
        o.push(12.0);
        let full = Shot::of(&o);
        assert!(small.apart(&full) <= 14, "sigma {sigma}: {}", small.apart(&full));
    }
}

#[test]
fn part_of_a_frame_painted_again_is_as_it_was() {
    let mut o = vec![1.0, 0.0, WHITE, 0.0, 0.0, 400.0, 200.0];
    o.extend(glass(10.0));
    o.extend([2.0, 0.0, BLACK, 20.0, 150.0, 90.0, 30.0, 8.0]);
    let whole = Shot::of(&o);
    // damage that touches glass has to take in all of it and what its blur reaches: outside the damage the frame holds
    // what was drawn over the ground too, not the ground alone
    let mut again = Shot(whole.0.clone());
    assert_eq!(again.draw(1.0, &o, &[18.0, 7.0, 365.0, 185.0, 0.0, 0.0, 17.0, 100.0]), 0);
    assert!(again.apart(&whole) <= 4, "{}", again.apart(&whole));
}

#[test]
fn a_list_that_cannot_be_read_says_where() {
    let mut s = Shot::new();
    assert_eq!(s.draw(1.0, &[1.0, 0.0, BLACK, 0.0, 0.0, 9.0, 9.0, 99.0], &[]), 8);
    assert_eq!(s.at(4, 4), (0, 0, 0), "what came before is drawn");
    assert_eq!(s.draw(1.0, &[12.0], &[]), 1, "an end with no start");
    assert_eq!(s.draw(1.0, &[9.0, 0.0, 0.0, 5.0, 5.0], &[]), 6, "a start with no end");
    assert_eq!(s.draw(1.0, &[7.0, 4e9, -1.0, 0.0, 0.0, BLACK], &[]), 1, "text there is none of");
    assert_eq!(s.draw(1.0, &[6.0, 0.0, BLACK, 0.0, 0.0, 1e18, 0.0], &[]), 1);
    // every good list cut short, and words by chance: an answer, never a crash
    let good = glass(10.0);
    for n in 0..good.len() { s.draw(1.0, &good[..n], &[]); }
    let id = shape(&[plain("text")], -1.0, 0).0 as f64;
    let mut seed = 7u64;
    let mut chance = |n: u64| { seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1442695040888963407); (seed >> 33) % n };
    for _ in 0..20000 {
        let list: Vec<f64> = (0..chance(40)).map(|_| match chance(9) {
            0 => f64::NAN, 1 => f64::INFINITY, 2 => -1.0, 3 => 1e300, 4 => id, 5 => chance(1 << 32) as f64, _ => chance(17) as f64,
        }).collect();
        s.draw(1.0, &list, &[0.0, 0.0, 30.0, 30.0]);
    }
}

#[test]
fn text_that_cannot_be_shaped_says_why() {
    let mut out = [0.0; 9];
    let mut go = |t: &[u8], runs: &[f64]| unsafe { rs_shape(t.as_ptr(), t.len(), runs.as_ptr(), runs.len() / 9, b"Inter".as_ptr(), 5, -1.0, 0.0, 0, 0, out.as_mut_ptr(), 9) };
    assert_eq!(go(&[0xFF, 0xFE], &[2.0, 14.0, 400.0, 5.0, 0.0, -1.0, 0.0, 0.0, 0.0]), 0);
    assert_eq!(go("é".as_bytes(), &[1.0, 14.0, 400.0, 5.0, 0.0, -1.0, 0.0, 0.0, 0.0]), 0);
    assert!(why().contains("inside a character"), "{}", why());
    assert_eq!(go(b"ab", &[2.0, 14.0, 400.0, 50.0, 0.0, -1.0, 0.0, 0.0, 0.0]), 0);
    assert_eq!(go(b"ab", &[]), 0);
    assert!(go(b"", &[0.0, 14.0, 400.0, 5.0, 0.0, -1.0, 0.0, 0.0, 0.0]) > 0, "no text is a paragraph too");
    unsafe {
        assert_eq!(rs_image([0u8; 16].as_ptr(), 2, 2, 4), 0);
        assert_eq!(rs_font(b"nonsense".as_ptr(), 8, b"X".as_ptr(), 1), 0);
        rs_forget(123456);
    }
}

/// A page of a PDF: the bytes that come with it, or None
fn pdf_page(id: u32, w: f64, h: f64, ops: &[f64]) -> Option<Vec<u8>> {
    let (mut p, mut n) = (null(), 0);
    unsafe { (rs_pdf_page(id, w, h, ops.as_ptr(), ops.len(), &mut p, &mut n) == 1).then(|| many(p, n).to_vec()) }
}
/// A document with a title, whose structure has these items, each: how deep, its type, what stands for it, columns, rows, a head's scope
fn pdf_of(items: &[(u32, &str, &str, u32, u32, &str)]) -> u32 {
    let mut told = "A title\x1fSomebody\x1f\x1fen-CA\x1f2026 12 31 6 0 0 -300\x1f\x1f\x1e".to_string();
    for (depth, kind, alt, columns, rows, scope) in items { told += &format!("{depth}\x1f{kind}\x1f{alt}\x1f{columns}\x1f{rows}\x1f{scope}\x1f{}\x1f\x1e", if *kind == "TD" { "Empty" } else { "" }); }
    unsafe { rs_pdf(told.as_ptr(), told.len()) }
}
fn pdf_end(id: u32) -> Vec<u8> { kept(|p| unsafe { rs_pdf_end(id, p) }) }

#[test]
fn a_pdf_of_two_pages() {
    let id = pdf_of(&[]);
    let first = pdf_page(id, 400.0, 200.0, &text_op(shape(&[plain("Findable מילה كلمة")], -1.0, 0).0, BLACK)).unwrap();
    let second = pdf_page(id, 400.0, 200.0, &glass(10.0)).unwrap();
    let bytes = [first, second, pdf_end(id)].concat();
    assert!(bytes.starts_with(b"%PDF"), "{}", why());
    assert!(bytes.windows(8).any(|w| w == b"/Count 2"));
    if let Some(f) = std::env::var_os("RALLY_SKIA_PDF") { std::fs::write(f, bytes).unwrap() }
    let mut p = null();
    assert_eq!(unsafe { rs_pdf_end(id, &mut p) }, 0, "it has ended");
    let id = pdf_of(&[]);
    assert!(pdf_page(id, 400.0, 200.0, &[1.0, 0.0]).is_none());
    assert!(why().contains("word 0"), "{}", why());
    assert!(!pdf_end(id).is_empty(), "given up");
}

/// The structure, a link in a line of text and the bookmarks are in the file. Skia does not pack a structure's own objects, so they are read as they are.
#[test]
fn a_pdf_with_its_structure() {
    let id = pdf_of(&[(0, "H1", "", 1, 1, ""), (0, "P", "", 1, 1, ""), (1, "Link", "", 1, 1, ""), (0, "Figure", "A red square", 1, 1, ""), (0, "Table", "", 1, 1, ""), (1, "TR", "", 1, 1, ""), (2, "TH", "", 2, 1, "Column"), (2, "TD", "", 1, 1, ""), (0, "Note", "A note", 1, 1, "")]);
    assert!(id > 0, "{}", why());
    let line = |words: &str| shape(&[plain(words)], -1.0, 0).0;
    let two = shape(&[plain("Read "), Run("this", 0.0, RED, [0.0; 3])], -1.0, 0).0;
    let to = b"https://example.com/";
    let ops: Vec<f64> = [
        vec![24.0, 1.0], text_op(line("The heading"), BLACK),
        vec![24.0, 2.0, 25.0, 2.0, 1.0, 5.0, 3.0], text_op(two, BLACK),
        vec![24.0, 3.0, 26.0, 40.0, 10.0, 30.0, 20.0, to.len() as f64], to.iter().map(|b| *b as f64).collect(),
        vec![24.0, 4.0], vec![1.0, 0.0, 0xFFFF0000u32 as f64, 10.0, 100.0, 20.0, 20.0],
        vec![24.0, 7.0], text_op(line("Head"), BLACK), vec![24.0, 9.0], text_op(line("A note"), BLACK), vec![24.0, -1.0, 1.0, 0.0, 0xFF000000u32 as f64, 10.0, 130.0, 20.0, 1.0],
    ].concat();
    let page = pdf_page(id, 400.0, 200.0, &ops).unwrap_or_else(|| panic!("{}", why()));
    let file = [page, pdf_end(id)].concat();
    if let Some(f) = std::env::var_os("RALLY_SKIA_PDF") { std::fs::write(f, &file).unwrap() }
    let has = |s: &str| file.windows(s.len()).any(|w| w == s.as_bytes());
    for s in ["/StructTreeRoot", "/S /H1", "/S /Link", "/Alt (A red square)", "/ColSpan 2", "/Scope /Column", "/S /TD", "/S /Note", "/ID (", "/Lang (en-CA)", "/URI (https://example.com/)", "/Outlines", "/Title (The heading)", "/Author (Somebody)", "/MarkInfo"] { assert!(has(s), "{s}"); }
    // it says nothing on pixels, and what cannot be read is refused
    let seen = Shot::of(&[vec![24.0, 2.0, 26.0, 0.0, 0.0, 9.0, 9.0, 1.0, 65.0], text_op(two, BLACK)].concat());
    assert_eq!(seen.apart(&Shot::of(&text_op(two, BLACK))), 0);
    assert_eq!(pdf_of(&[(1, "P", "", 1, 1, "")]), 0, "in an item that is not there");
    assert_eq!(unsafe { rs_pdf(null(), 0) }, 0);
}

/// A page's picture is in the bytes that come with the page, so that nothing of it has to be held for the next.
#[test]
fn a_pdf_hands_out_each_page_with_its_pictures() {
    let noise = |seed: u32| { let mut x = seed; (0..200 * 200 * 4).map(|i| { x = x.wrapping_mul(1664525).wrapping_add(1013904223); if i % 4 == 3 { 255 } else { (x >> 24) as u8 } }).collect::<Vec<u8>>() };
    let id = pdf_of(&[]);
    for seed in 1..5 {
        let im = unsafe { rs_image(noise(seed).as_ptr(), 200, 200, 800) };
        let n = pdf_page(id, 200.0, 200.0, &[13.0, im as f64, 0.0, 0.0, 200.0, 200.0, 0.0, 0.0, 200.0, 200.0]).unwrap_or_else(|| panic!("{}", why())).len();
        rs_forget(im);
        assert!(n > 100_000, "page {seed} came with {n} bytes");
    }
    assert!(pdf_end(id).len() < 20_000);
}

#[cfg(target_os = "macos")]
#[test]
fn the_gpu_draws_what_the_processor_does() {
    use crate::gpu::*;
    use std::ffi::{c_char, CStr};
    extern "C" { fn objc_getClass(n: *const c_char) -> *mut c_void; fn MTLCreateSystemDefaultDevice() -> *mut c_void; }
    #[repr(C)] struct Region { at: [usize; 3], size: [usize; 3] }
    unsafe {
        let ops = { let mut o = vec![1.0, 0.0, WHITE, 0.0, 0.0, 400.0, 200.0]; o.extend(glass(10.0)); o };
        let sel = |n: &CStr| sel_registerName(n.as_ptr());
        assert_eq!(rs_gpu_paint(null::<c_void>() as _, 1, 1, 1.0, ops.as_ptr(), ops.len(), null(), 0, 1), usize::MAX, "not open yet");
        let device = MTLCreateSystemDefaultDevice();
        if device.is_null() { eprintln!("no GPU here: not tested"); return }
        assert_eq!(rs_gpu_open(device, null::<c_void>() as _), 1, "{}", why());
        let describe: extern "C" fn(*mut c_void, *mut c_void, usize, usize, usize, bool) -> *mut c_void = std::mem::transmute(objc_msgSend as *const ());
        let d = describe(objc_getClass(c"MTLTextureDescriptor".as_ptr()), sel(c"texture2DDescriptorWithPixelFormat:width:height:mipmapped:"), 80, W, H, false);
        let set: extern "C" fn(*mut c_void, *mut c_void, usize) = std::mem::transmute(objc_msgSend as *const ());
        set(d, sel(c"setUsage:"), 1 | 4);
        set(d, sel(c"setStorageMode:"), 0);
        let make: extern "C" fn(*mut c_void, *mut c_void, *mut c_void) -> *mut c_void = std::mem::transmute(objc_msgSend as *const ());
        let texture = make(device, sel(c"newTextureWithDescriptor:"), d);
        assert!(!texture.is_null());
        assert_eq!(rs_gpu_paint(texture, W as i32, H as i32, 1.0, ops.as_ptr(), ops.len(), null(), 0, 1), 0, "{}", why());
        let read = |s: &mut Shot| {
            let get: extern "C" fn(*mut c_void, *mut c_void, *mut u8, usize, Region, usize) = std::mem::transmute(objc_msgSend as *const ());
            get(texture, sel(c"getBytes:bytesPerRow:fromRegion:mipmapLevel:"), s.0.as_mut_ptr(), W * 4, Region { at: [0; 3], size: [W, H, 1] }, 0);
        };
        let mut g = Shot::new();
        read(&mut g);
        let p = Shot::of(&ops);
        let off = g.0.iter().zip(&p.0).filter(|(a, b)| a.abs_diff(**b) > 24).count();
        assert!(off < 200, "{off} bytes differ by more than 24, at most {}", g.apart(&p));
        // points, triangles, a sweep, a blend and corners
        let more = [vec![1.0, 0.0, WHITE, 0.0, 0.0, 400.0, 200.0], shapes_page()].concat();
        assert_eq!(rs_gpu_paint(texture, W as i32, H as i32, 1.0, more.as_ptr(), more.len(), null(), 0, 1), 0, "{}", why());
        let mut m = Shot::new();
        read(&mut m);
        let p = Shot::of(&more);
        let off = m.0.iter().zip(&p.0).filter(|(a, b)| a.abs_diff(**b) > 48).count();
        assert!(off < 1500, "{off} bytes differ by more than 48, at most {}", m.apart(&p));
        assert_eq!(rs_gpu_paint(texture, W as i32, H as i32, 1.0, ops.as_ptr(), ops.len(), null(), 0, 1), 0, "{}", why());
        read(&mut g);
        // a texture keeps what it holds: a repaint of one part leaves the rest
        let dot = [1.0, 0.0, RED, 0.0, 0.0, 400.0, 200.0];
        assert_eq!(rs_gpu_paint(texture, W as i32, H as i32, 1.0, dot.as_ptr(), dot.len(), [0.0, 0.0, 10.0, 10.0].as_ptr(), 1, 1), 0);
        let mut h = Shot::new();
        read(&mut h);
        assert!(red(h.at(5, 5)) && h.at(200, 100) == g.at(200, 100));
        assert_eq!(rs_gpu_paint(texture, W as i32, H as i32, 1.0, [99.0].as_ptr(), 1, null(), 0, 1), 1);
        let mut back = Shot::new();
        assert_eq!(rs_gpu_read(texture, W as i32, H as i32, back.0.as_mut_ptr(), W * 4), 1, "{}", why());
        assert_eq!(back.apart(&h), 0, "read back by Skia as by Metal");
        rs_gpu_close();
        assert_eq!(rs_gpu_paint(texture, W as i32, H as i32, 1.0, dot.as_ptr(), dot.len(), null(), 0, 1), usize::MAX);
    }
}

/// what a call that keeps bytes for its caller answers
fn kept(call: impl FnOnce(*mut *const u8) -> usize) -> Vec<u8> { unsafe { let mut p = null(); let n = call(&mut p); many(p, n).to_vec() } }

#[test]
fn a_picture_comes_back_from_a_file() {
    let px: Vec<u8> = [[0, 0, 255, 255], [128, 64, 0, 128], [0, 0, 0, 0], [9, 8, 7, 255]].concat();
    let file = kept(|out| unsafe { rs_encode(px.as_ptr(), 2, 2, 8, 0, out) });
    assert!(file.starts_with(b"\x89PNG"), "{}", why());
    let mut size = [0; 2];
    assert_eq!(kept(|out| unsafe { rs_decode(file.as_ptr(), file.len(), 4, size.as_mut_ptr(), out) }), px);
    assert_eq!(size, [2, 2]);
    // what lets the ground through is on white in a JPEG
    let clear = [0u8; 4 * 64];
    let file = kept(|out| unsafe { rs_encode(clear.as_ptr(), 8, 8, 32, 1, out) });
    let back = kept(|out| unsafe { rs_decode(file.as_ptr(), file.len(), u64::MAX, size.as_mut_ptr(), out) });
    assert!(back.len() == 256 && back.iter().all(|b| *b > 250), "{}", why());
    assert!(kept(|out| unsafe { rs_decode(b"no picture".as_ptr(), 10, u64::MAX, size.as_mut_ptr(), out) }).is_empty());
    assert_eq!(size, [0, 0], "not one that is too large");
}

/// The sum PNG has at the end of each of its parts.
fn crc(bytes: &[u8]) -> u32 { !bytes.iter().fold(!0u32, |c, b| (0..8).fold(c ^ *b as u32, |c, _| if c & 1 == 1 { 0xEDB88320 ^ (c >> 1) } else { c >> 1 })) }

#[test]
fn a_picture_with_too_many_pixels_is_not_read() {
    let mut size = [7; 2];
    let px = [255u8; 4 * 6];
    let file = kept(|out| unsafe { rs_encode(px.as_ptr(), 3, 2, 12, 0, out) });
    assert_eq!(kept(|out| unsafe { rs_decode(file.as_ptr(), file.len(), 6, size.as_mut_ptr(), out) }).len(), 24, "as many as there may be");
    assert!(kept(|out| unsafe { rs_decode(file.as_ptr(), file.len(), 5, size.as_mut_ptr(), out) }).is_empty());
    assert_eq!(size, [3, 2]);
    // a small file that says it is large. Its width and height are bytes 16 to 24, and the sum of that part comes 5 bytes later
    for (w, h) in [(50_000u32, 50_000u32), (70_000, 70_000)] {     // 70,000 squared is more than 32 bits hold
        let mut file = file.clone();
        file[16..20].copy_from_slice(&w.to_be_bytes());
        file[20..24].copy_from_slice(&h.to_be_bytes());
        let sum = crc(&file[12..29]);
        file[29..33].copy_from_slice(&sum.to_be_bytes());
        assert!(kept(|out| unsafe { rs_decode(file.as_ptr(), file.len(), 100_000_000, size.as_mut_ptr(), out) }).is_empty());
        assert_eq!(size, [w as i32, h as i32], "{}", why());
    }
}

#[test]
fn a_turned_photograph_has_the_size_it_is_seen_at() {
    let px = [255u8; 4 * 16 * 8];
    let mut file = kept(|out| unsafe { rs_encode(px.as_ptr(), 16, 8, 64, 1, out) });
    // an EXIF part after the file's first two bytes, with the orientation 6: turned a quarter
    let mut exif = b"\xFF\xE1\x00\x22Exif\0\0MM\x00\x2A\x00\x00\x00\x08\x00\x01\x01\x12\x00\x03\x00\x00\x00\x01\x00\x06\x00\x00".to_vec();
    exif.extend([0; 4]);
    file.splice(2..2, exif);
    let mut size = [0; 2];
    assert!(kept(|out| unsafe { rs_decode(file.as_ptr(), file.len(), 100, size.as_mut_ptr(), out) }).is_empty());
    assert_eq!(size, [8, 16], "too large");
    assert_eq!(kept(|out| unsafe { rs_decode(file.as_ptr(), file.len(), 128, size.as_mut_ptr(), out) }).len(), 512);
    assert_eq!(size, [8, 16]);
}

#[test]
fn a_cleared_part_is_transparent() {
    let s = Shot::of(&[16.0, 10.0, 10.0, 20.0, 20.0]);
    let alpha = |x: usize, y: usize| s.0[4 * (x + y * W) + 3];
    assert_eq!([alpha(9, 10), alpha(10, 10), alpha(29, 29), alpha(30, 29)], [255, 0, 0, 255]);
}

#[test]
fn families_in_order_and_features() {
    shape(&[plain("a")], -1.0, -1);     // makes Inter known
    let names = String::from_utf8(kept(|out| unsafe { rs_families(out) })).unwrap();
    assert!(names.lines().any(|n| n == "Inter") && names.lines().count() > 1);
    let width = |family: &str| {
        let words = [4.0, 20.0, 400.0, family.len() as f64, 0.0, -1.0, 0.0, 0.0, 0.0];
        let mut out = [0.0; 20];
        assert!(unsafe { rs_shape(b"1171".as_ptr(), 4, words.as_ptr(), 1, family.as_ptr(), family.len(), -1.0, 0.0, 0, 0, out.as_mut_ptr(), 20) } > 0, "{}", why());
        out[6]
    };
    assert_eq!(width("No Such Font,Inter"), width("Inter"));
    assert!(width("Inter\0tnum=1") > width("Inter") + 1.0, "figures of one width");
}

#[test]
fn text_shaped_on_one_thread_is_drawn_on_another() {
    let id = std::thread::spawn(|| shape(&[plain("word")], -1.0, 0).0).join().unwrap();
    assert!(Shot::of(&text_op(id, BLACK)).count(|p| p.0 < 100) > 20);
}

#[test]
fn a_run_of_more_glyphs_than_skia_counts_is_no_end_of_the_program() {
    for n in [32_767, 32_768, 66_000] {
        for t in ["a".repeat(n), "\u{628}".repeat(n)] {
            let (id, _) = shape(&[plain(&t)], -1.0, -1);
            let mut out = vec![0.0; 6 * n];
            let told = unsafe { rs_clusters(id, out.as_mut_ptr(), out.len()) };
            if n <= 32_767 { assert_eq!(told, 6 * n) }
            Shot::of(&text_op(id, BLACK));
            rs_forget(id);
        }
    }
}

#[test]
fn a_sign_that_is_text_is_drawn_in_the_texts_colour() {
    let coloured = |(b, g, r): (u8, u8, u8)| b.abs_diff(g) > 40 || g.abs_diff(r) > 40;
    for t in ["♦", "☎", "✉", "✂", "▶", "↔", "♦\u{FE0E}", "a ☎ b", "☎☎"] {
        let s = Shot::of(&text_op(shape(&[plain(t)], -1.0, -1).0, BLACK));
        assert!(s.count(|(b, _, _)| b < 120) > 10, "{t} is there");
        assert_eq!(s.count(coloured), 0, "{t}");
    }
    let s = Shot::of(&text_op(shape(&[plain("♦\u{FE0F}")], -1.0, -1).0, BLACK));
    assert!(s.count(coloured) > 40, "U+FE0F still asks for colours");
}

/// How far the ink of the first line goes, from and to.
fn ink(s: &Shot, height: usize) -> (usize, usize) {
    let xs: Vec<usize> = (0..W).filter(|x| (10..10 + height).any(|y| s.at(*x, y).0 < 120)).collect();
    (*xs.first().unwrap(), *xs.last().unwrap())
}
#[test]
fn a_line_that_starts_with_a_tab_keeps_to_its_width() {
    let words = "several words that go on for more than a line of them";
    for t in ["\t", "\t\t"] {
        let (id, out) = shape(&[plain(&format!("{t}{words}"))], 300.0, 0);
        assert!(out[0] > 1.0);
        assert_eq!(out[4], 0.0, "the line starts at the left edge");
        let (from, to) = ink(&Shot::of(&text_op(id, BLACK)), out[7] as usize);
        assert!(to <= 311 && (to as f64 - 10.0 - out[6]).abs() < 8.0, "{to} for {}", out[6]);
        let first = clusters(id).into_iter().find(|c| c[1] == t.len() as f64).unwrap();
        assert!((from as f64 - 10.0 - first[3]).abs() < 4.0, "the first letter is drawn at {from} and told at {}", first[3]);
    }
}
#[test]
fn a_rectangle_clip_turns_with_the_drawing() {
    // a square of 40 about the middle of one of 100, turned by an eighth: its corners are 28 from the middle
    let turn = [20.0, 100.0, 100.0, 45.0, 1.0, 1.0];
    let clip = [9.0, 80.0, 80.0, 40.0, 40.0];
    let mut ops = turn.to_vec();
    ops.extend(clip);
    ops.extend([1.0, 0.0, BLACK, 50.0, 50.0, 100.0, 100.0]);
    ops.extend([12.0, 12.0]);
    let n = Shot::of(&ops).count(|(b, _, _)| b < 128);
    assert!((1500..1700).contains(&n), "{n} pixels");
}

/// An operation 21, a line in black, and 22, along two sides of a triangle, with a pen: cap, join, limit, offset, dashes.
fn dashes(at: [f64; 4], width: f64, pen: [f64; 4], lengths: &[f64]) -> Vec<f64> { [&[21.0, 0.0, BLACK, width], &at[..], &pen, &[lengths.len() as f64], lengths].concat() }
fn corner(pen: [f64; 4], lengths: &[f64]) -> Vec<f64> {
    [&[15.0, 1.0, 22.0, 0.0, BLACK, 10.0], &pen[..], &[lengths.len() as f64], lengths, &[0.0, 0.0, 9.0, 0.0, 20.0, 100.0, 1.0, 60.0, 40.0, 1.0, 100.0, 100.0]].concat()
}
const BUTT: [f64; 4] = [0.0, 0.0, 4.0, 0.0];
/// the black stretches of a row of pixels: where each starts and ends
fn stretches(s: &Shot, y: usize) -> Vec<(usize, usize)> {
    let dark: Vec<usize> = (0..W).filter(|x| s.at(*x, y).0 < 128).collect();
    dark.chunk_by(|a, b| a + 1 == *b).map(|c| (c[0], c[c.len() - 1] + 1)).collect()
}

#[test]
fn a_line_is_broken_into_dashes() {
    for edges in [0.0, 1.0] {
        let row = |pen, lengths: &[f64]| stretches(&Shot::of(&[vec![15.0, edges], dashes([10.0, 20.0, 60.0, 20.0], 4.0, pen, lengths)].concat()), 19);
        assert_eq!(row(BUTT, &[]), [(10, 60)]);
        assert_eq!(row(BUTT, &[10.0, 5.0]), [(10, 20), (25, 35), (40, 50), (55, 60)]);
        assert_eq!(row([0.0, 0.0, 4.0, 12.0], &[10.0, 5.0]), [(13, 23), (28, 38), (43, 53), (58, 60)]);
        // square ends stand out by half the width; so do the round ones of a dash of no length, which are dots
        assert_eq!(row([2.0, 0.0, 4.0, 0.0], &[]), [(8, 62)]);
        assert_eq!(row([2.0, 0.0, 4.0, 0.0], &[10.0, 10.0]), [(8, 22), (28, 42), (48, 62)]);
        assert_eq!(row([1.0, 0.0, 4.0, 0.0], &[0.0, 20.0]).len(), 3);
        // more dashes than Skia makes: the line is whole
        assert_eq!(row(BUTT, &[1e-6, 1e-6]), [(10, 60)]);
    }
}

#[test]
fn corners_of_a_stroke() {
    let top = |pen| { let s = Shot::of(&corner(pen, &[])); (0..H).find(|y| s.at(60, *y).0 < 128).unwrap() };
    let (miter, round, bevel, cut) = (top(BUTT), top([0.0, 1.0, 4.0, 0.0]), top([0.0, 2.0, 4.0, 0.0]), top([0.0, 0.0, 1.0, 0.0]));
    assert!(miter < round && round < bevel && bevel < 40, "{miter} {round} {bevel}");
    assert_eq!(cut, bevel, "a miter past its limit is cut");
}

#[test]
fn a_part_of_a_dashed_stroke_painted_again_is_as_it_was() {
    for pen in [BUTT, [1.0, 1.0, 4.0, 3.0], [2.0, 2.0, 4.0, 0.0]] {
        let ops = [vec![1.0, 0.0, WHITE, 0.0, 0.0, 400.0, 200.0], corner(pen, &[7.0, 3.5]), dashes([5.0, 30.3, 390.0, 170.0], 2.5, pen, &[7.0, 3.5]), dashes([5.0, 9.0, 390.0, 9.0], 1.0, pen, &[3.0, 1.0])].concat();
        let mut s = Shot::of(&ops);
        let whole = Shot(s.0.clone());
        for part in [[40.0, 30.0, 33.0, 21.0], [59.0, 25.0, 3.0, 13.0], [101.0, 3.0, 50.0, 90.0]] { assert_eq!(s.draw(1.0, &ops, &part), 0); }
        assert_eq!(s.apart(&whole), 0);
    }
}

#[test]
fn a_pen_that_cannot_be_read() {
    let mut s = Shot::new();
    for bad in [dashes([0.0; 4], 1.0, [3.0, 0.0, 4.0, 0.0], &[]), dashes([0.0; 4], 1.0, [0.0, 7.0, 4.0, 0.0], &[]), dashes([0.0; 4], 1.0, BUTT, &[1.0]), dashes([0.0; 4], 1.0, BUTT, &[0.0, 0.0])] {
        assert_eq!(s.draw(1.0, &bad, &[]), 1);
    }
}

/// the first and the last row of pixels with ink between two columns
fn rows(s: &Shot, from: usize, to: usize, f: impl Fn((u8, u8, u8)) -> bool) -> (usize, usize) {
    let inked: Vec<usize> = (0..H).filter(|y| (from..to).any(|x| f(s.at(x, *y)))).collect();
    (inked[0], inked[inked.len() - 1])
}

#[test]
fn raised_and_lowered_runs() {
    let dark = |p: (u8, u8, u8)| p.0 < 128;
    let at = |by: f64| {
        let (id, out) = shape_raised(&[Raised(plain("H"), 0.0, -1.0), Raised(plain("H"), by, -1.0)], -1.0, 0.0, 0, 0);
        let second = 10 + clusters(id)[1][3] as usize;
        let s = Shot::of(&text_op(id, BLACK));
        (rows(&s, 10, second, dark), rows(&s, second, 80, dark), out[7], out[8])
    };
    let level = at(0.0);
    assert_eq!(level.0, level.1);
    let (own, up, high, base) = at(6.0);
    assert_eq!(own.0 - up.0, 6);
    assert_eq!(own.1 - up.1, 6);
    // the line makes room for it above, so the letters beside it go down
    assert!((high - level.2 - 6.0).abs() < 0.01 && (base - level.3 - 6.0).abs() < 0.01);
    let (own, down, high, base) = at(-4.0);
    assert_eq!(down.1 - own.1, 4);
    assert!((high - level.2 - 4.0).abs() < 0.01 && (base - level.3).abs() < 0.01);
}

#[test]
fn lines_of_raised_text() {
    // underlined and struck: the first line goes on under a raised run, the other goes through it
    for by in [7.0, 6.4, 0.3] {
        let (id, _) = shape_raised(&[Raised(Run("HHH", 1.0, BLACK, [0.0; 3]), 0.0, RED), Raised(Run("HHH", 5.0, BLACK, [0.0; 3]), by, RED)], -1.0, 0.0, 0, 0);
        let second = 10 + clusters(id)[3][3] as usize;
        let s = Shot::of(&text_op(id, BLACK));
        let row = |x: usize| (0..H).map(|y| s.at(x, y)).enumerate().filter(|(_, p)| p.2 > p.0.saturating_add(20)).collect::<Vec<_>>();
        assert!(!row(20).is_empty());
        assert_eq!(row(20), row(second + 10), "raised by {by}");
    }
}

#[test]
fn a_wave_in_a_colour_of_its_own_under_text_that_keeps_its() {
    let runs = |flags: f64, under: f64| [Raised(Run("mum", flags, -1.0, [0.0; 3]), 0.0, under), Raised(Run("mum", flags, -1.0, [0.0; 3]), 0.0, under)];
    let (id, _) = shape_raised(&runs(17.0, RED), -1.0, 0.0, 0, 0);
    let s = Shot::of(&text_op(id, BLACK));
    let (top, bottom) = rows(&s, 0, W, |(b, g, r)| r > b.saturating_add(60) && r > g.saturating_add(60));
    assert!(bottom - top >= 2 && bottom - top <= 5, "a wave of {} rows", bottom - top + 1);
    // the letters are black
    assert!(rows(&s, 0, W, |p| p.2 < 60).1 < top);
    // no hole where the runs meet: each column has some of it
    let right = 10 + clusters(id).iter().map(|c| c[3] + c[4]).fold(0.0, f64::max) as usize;
    assert!((11..right - 1).all(|x| (top..=bottom).any(|y| s.at(x, y).0 < 200)));
}

/// A photo goes into a PDF as its file has it, and one that is turned as a JPEG too.
#[test]
fn a_pdf_holds_a_photo_as_its_file() {
    let (w, h) = (600, 400);
    let px: Vec<u8> = (0..w * h).flat_map(|i| { let (x, y) = (i % w, i / w); [(x * 7 % 251) as u8, (y * 5 % 241) as u8, ((x + y) * 3 % 239) as u8, 255] }).collect();
    let file = kept(|p| unsafe { rs_encode(px.as_ptr(), w as i32, h as i32, 4 * w, 1, p) });
    // an EXIF part that says that the photo is to be turned a quarter
    let mut turned = file[..2].to_vec();
    turned.extend(b"\xFF\xE1\x00\x22Exif\0\0MM\0\x2A\0\0\0\x08\0\x01\x01\x12\0\x03\0\0\0\x01\0\x06\0\0\0\0\0\0");
    turned.extend(&file[2..]);
    for (f, w, h, same) in [(&file, w, h, true), (&turned, h, w, false)] {
        let im = unsafe { rs_photo(f.as_ptr(), f.len()) };
        assert!(im > 0, "{}", why());
        let id = pdf_of(&[]);
        let page = pdf_page(id, 200.0, 200.0, &[13.0, im as f64, 0.0, 0.0, 200.0, 200.0, 0.0, 0.0, w as f64, h as f64]).unwrap_or_else(|| panic!("{}", why()));
        assert!(page.windows(10).any(|w| w == b"/DCTDecode"));
        let size = format!("/Width {w}");
        assert!(page.windows(size.len()).any(|p| p == size.as_bytes()), "{size}");
        assert_eq!(page.windows(file.len()).any(|w| w == &file[..]), same);
        pdf_end(id);
        rs_forget(im);
    }
    let png = kept(|p| unsafe { rs_encode(px.as_ptr(), w as i32, h as i32, 4 * w, 0, p) });
    assert_eq!(unsafe { rs_photo(png.as_ptr(), png.len()) }, 0, "a PNG is no photo");
}

#[test]
fn a_pdf_with_dashes_waves_and_raised_text() {
    let (id, _) = shape_raised(&[Raised(Run("x", 17.0, -1.0, [0.0; 3]), 0.0, RED), Raised(plain("2"), 6.0, -1.0)], -1.0, 0.0, 0, 0);
    let ops = [text_op(id, BLACK), corner([1.0, 1.0, 4.0, 0.0], &[5.0, 9.0]), dashes([10.0, 20.0, 60.0, 20.0], 4.0, BUTT, &[10.0, 5.0])].concat();
    let id = pdf_of(&[]);
    let pdf = [pdf_page(id, 200.0, 200.0, &ops).unwrap(), pdf_end(id)].concat();
    assert!(pdf.starts_with(b"%PDF"), "{}", why());
}

/// A page with some of everything, its picture as XPS says it (with mutool, where there is one) beside our own, and the text found in it.
#[test]
fn an_xps_document_shows_what_the_list_draws() {
    let words = "Findable (fi) {x} office, wrapped into lines that are justified to both edges of the column";
    let justified = shape_as(&[plain(words)], 200.0, 0.0, 0, 1).0;
    let mixed = shape(&[plain("ab "), Run("under", 1.0, RED, [0.0; 3]), plain(" "), Run("مرحبا بك", 0.0, -1.0, [0.0; 3]), plain(" 日本 é"), Run(" ❤️", 0.0, -1.0, [0.0; 3])], -1.0, 0).0;
    let ops = [
        vec![2.0, 1.0, 10.0, 0.0, 190.0, 0.0, 2.0, 0.0, RED, 1.0, 0xFF0000FFu32 as f64, 10.0, 100.0, 180.0, 30.0, 8.0],
        vec![7.0, justified as f64, -1.0, 10.0, 5.0, BLACK],
        vec![10.0, 200.0, 0.0], text_op(mixed, BLACK), vec![12.0],
        vec![20.0, 300.0, 100.0, 30.0, 1.0, 1.0], vec![9.0, 280.0, 80.0, 40.0, 40.0], vec![1.0, 0.0, 0xFF008000u32 as f64, 270.0, 70.0, 60.0, 60.0], vec![12.0], vec![12.0],
        vec![11.0, 0.5, 200.0, 140.0, 60.0, 40.0], vec![1.0, 0.0, BLACK, 200.0, 140.0, 30.0, 40.0], vec![1.0, 0.0, RED, 220.0, 150.0, 30.0, 40.0], vec![12.0],
        vec![11.0, 0.25, 300.0, 10.0, 60.0, 20.0], vec![1.0, 0.0, BLACK, 300.0, 10.0, 60.0, 20.0], vec![12.0],
        vec![8.0, 0x80000000u32 as f64, 0.0, 2.0, 8.0, 0.0, 20.0, 150.0, 60.0, 30.0, 4.0],
        vec![5.0, 0.0, BLACK, 3.0, 100.0, 150.0, 60.0, 30.0, 6.0],
        dashes([300.0, 160.0, 380.0, 160.0], 4.0, BUTT, &[10.0, 5.0]),
    ].concat();
    let id = rs_xps();
    let page = |ops: &[f64]| kept(|p| unsafe { rs_xps_page(id, W as f64, H as f64, ops.as_ptr(), ops.len(), p) });
    let end = |id| kept(|p| unsafe { rs_xps_end(id, b"A <title>".as_ptr(), 9, p) });
    let (first, second) = (page(&ops), page(&ops));
    assert!(second.len() < first.len() / 2, "the second page has its fonts from the first");
    let xps = [first, second, end(id)].concat();
    // the end says where the list of the parts is, and the list where the first of them is
    let place = u32::from_le_bytes(xps[xps.len() - 6..xps.len() - 2].try_into().unwrap()) as usize;
    assert_eq!(&xps[place..place + 4], b"PK\x01\x02");
    assert!(xps.starts_with(b"PK"), "{}", why());
    let has = |s: &str| xps.windows(s.len()).any(|w| w == s.as_bytes());
    assert!(has("A &lt;title&gt;") && has("BidiLevel=\"1\"") && has("LinearGradientBrush") && has("Opacity=\"0.25\"") && !has("Opacity=\"0.5\"") && has("RenderTransform=\"0.866,0.5,-0.5,0.866,"), "parts are missing");
    let mut p = null();
    assert_eq!(unsafe { rs_xps_end(id, null(), 0, &mut p) }, 0, "it has ended");
    let id = rs_xps();
    assert_eq!(unsafe { rs_xps_page(id, 400.0, 200.0, [1.0, 0.0].as_ptr(), 2, &mut p) }, 0);
    assert!(why().contains("word 0"), "{}", why());
    assert!(!end(id).is_empty(), "one that is given up");
    let Some(dir) = std::env::var_os("RALLY_SKIA_XPS").map(std::path::PathBuf::from) else { return };
    std::fs::write(dir.join("page.xps"), xps).unwrap();
    let mut ours = Vec::from(format!("P6 {W} {H} 255\n"));
    let s = Shot::of(&ops);
    for y in 0..H { for x in 0..W { let (b, g, r) = s.at(x, y); ours.extend([r, g, b]) } }
    std::fs::write(dir.join("ours.ppm"), ours).unwrap();
}

// ---- fills and masks -----------------------------------------------------------------------------------------------------

/// A square in a square, both drawn the same way round, after the words of a paint; `rule`: 4.0 for evenodd
fn squares(op: f64, paint: &[f64], rule: &[f64]) -> Vec<f64> {
    let square = |a: f64, b: f64| [0.0, a, a, 1.0, b, a, 1.0, b, b, 1.0, a, b, 3.0];
    let steps = [rule, &square(10.0, 90.0), &square(30.0, 70.0)].concat();
    [&[op], paint, &[0.0, 0.0, steps.len() as f64], &steps].concat()
}
const BLUE: f64 = 0xFF0000FFu32 as f64;
fn oval(focus: [f64; 2], degrees: f64, spread: f64) -> Vec<f64> { vec![1.0, 4.0, 100.0, 100.0, 80.0, 40.0, degrees, focus[0], focus[1], spread, 2.0, 0.0, RED, 1.0, BLUE, 0.0, 0.0, 200.0, 200.0] }
/// Masks a red box, 100 by 100 at 50 50, by what `mask` draws.
fn masked(light: f64, mask: &[f64]) -> Vec<f64> {
    [&[23.0, light, 50.0, 50.0, 100.0, 100.0, mask.len() as f64], mask, &[1.0, 0.0, RED, 50.0, 50.0, 100.0, 100.0, 12.0]].concat()
}

#[test]
fn a_path_by_either_rule() {
    let (all, ring) = (Shot::of(&squares(6.0, &[0.0, RED], &[])), Shot::of(&squares(6.0, &[0.0, RED], &[4.0])));
    assert!(red(all.at(50, 50)) && red(all.at(20, 20)) && !red(ring.at(50, 50)) && red(ring.at(20, 20)));
    let cut = Shot::of(&[squares(19.0, &[], &[4.0]), vec![1.0, 0.0, RED, 0.0, 0.0, 200.0, 200.0, 12.0]].concat());
    assert!(!red(cut.at(50, 50)) && red(cut.at(20, 20)) && !red(cut.at(5, 5)), "a clip has the rule too");
}

#[test]
fn a_gradient_between_two_points() {
    let bar = |spread: f64, to: f64| Shot::of(&[1.0, 3.0, 100.0, 50.0, to, 50.0, spread, 2.0, 0.0, RED, 1.0, BLUE, 0.0, 0.0, 400.0, 100.0]);
    let r = |s: &Shot, x: usize| s.at(x, 20).2;
    let pad = bar(0.0, 200.0);
    assert!(r(&pad, 10) == 255 && r(&pad, 300) == 0 && r(&pad, 150).abs_diff(128) < 4);
    let again = bar(1.0, 200.0);
    assert!(r(&again, 205) > 230 && r(&again, 295) < 25 && r(&again, 5) > 230);
    let back = bar(2.0, 200.0);
    assert!(r(&back, 205) < 25 && r(&back, 295) > 230);
    assert_eq!(bar(1.0, 100.0).at(50, 20), (255, 0, 0), "one of no length is its last colour");
    assert!(Shot::new().draw(1.0, &[1.0, 3.0, 100.0, 50.0, 0.0, 50.0, 7.0, 1.0, 0.0, RED, 0.0, 0.0, 400.0, 100.0], &[]) > 0, "no such spread");
}

#[test]
fn an_oval_gradient_turned_and_with_a_focus() {
    let level = Shot::of(&oval([0.0, 0.0], 0.0, 0.0));
    assert!(level.at(100, 100).2 > 245 && level.at(140, 100).2.abs_diff(128) < 6 && level.at(100, 120).2.abs_diff(128) < 6 && level.at(185, 100).2 == 0);
    let turned = Shot::of(&oval([0.0, 0.0], 90.0, 0.0));
    assert!(turned.at(100, 140).2.abs_diff(128) < 6 && turned.at(120, 100).2.abs_diff(128) < 6);
    let aside = Shot::of(&oval([0.5, 0.0], 0.0, 0.0));
    assert!(aside.at(140, 100).2 > 245 && aside.at(160, 100).2.abs_diff(128) < 6 && aside.at(80, 100).2.abs_diff(128) < 6);
}

#[test]
fn a_mask_by_alpha_and_by_lightness() {
    let half = |ink: u32| [1.0, 0.0, ink as f64, 50.0, 50.0, 50.0, 100.0];
    let s = Shot::of(&masked(0.0, &half(0xFF000000)));
    assert!(s.at(75, 100) == (0, 0, 255) && s.at(125, 100) == (255, 255, 255) && s.at(40, 100) == (255, 255, 255));
    let s = Shot::of(&masked(0.0, &half(0x80FFFFFF)));
    assert!(s.at(75, 100).0.abs_diff(127) < 2, "{:?}", s.at(75, 100));
    assert_eq!(Shot::of(&masked(1.0, &half(0xFF000000))).at(75, 100), (255, 255, 255), "black shows nothing");
    assert_eq!(Shot::of(&masked(1.0, &half(0xFFFFFFFF))).at(75, 100), (0, 0, 255));
    let green = Shot::of(&masked(1.0, &half(0xFF00FF00))).at(75, 100).0;
    assert!(green.abs_diff(255 - 182) < 3, "green is 0.715 light: {green}");
    // one in another, moved and turned
    let two = [&[10.0, 20.0, 0.0, 20.0, 100.0, 100.0, 45.0, 1.0, 1.0][..], &[23.0, 0.0, 50.0, 50.0, 100.0, 100.0, 7.0], &half(0xFF000000), &masked(1.0, &half(0xFFFFFFFF)), &[12.0, 12.0, 12.0]].concat();
    assert!(Shot::of(&two).count(red) > 4900);
    let mut s = Shot::new();
    assert!(s.draw(1.0, &masked(0.0, &[99.0]), &[]) > 0 && s.draw(1.0, &masked(0.0, &half(0))[..14], &[]) > 0, "a mask that cannot be read, and one with no end");
}

#[test]
fn a_part_of_a_masked_picture_painted_again_is_as_it_was() {
    let (id, _) = shape(&[plain("words in a mask")], -1.0, 0);
    let mask = [oval([0.3, 0.2], 30.0, 1.0), text_op(id, WHITE)].concat();
    let mut ops = [&[15.0, 1.0, 23.0, 1.0, 13.3, 11.7, 180.0, 160.0, mask.len() as f64][..], &mask].concat();
    ops.extend([squares(6.0, &[3.0, 10.0, 15.0, 60.0, 80.0, 2.0, 2.0, 0.0, RED, 1.0, BLUE], &[4.0]), vec![12.0]].concat());
    for scale in [1.0, 1.5] {
        let mut whole = Shot::new();
        assert_eq!(whole.draw(scale, &ops, &[]), 0, "{}", why());
        for d in [[20.0, 20.0, 40.0, 30.0], [61.0, 7.0, 13.0, 90.0], [0.0, 100.0, 200.0, 20.0]] {
            let mut part = Shot(whole.0.clone());
            assert_eq!(part.draw(scale, &[1.0, 0.0, WHITE, 0.0, 0.0, 400.0, 200.0], &d), 0);
            assert_eq!(part.draw(scale, &ops, &d), 0);
            assert!(whole.apart(&part) <= 1, "{d:?} at {scale}: {}", whole.apart(&part));
        }
    }
}

/// The same page as a PDF, as XPS and in pixels: with RALLY_SKIA_FILLS, a folder, written there to be compared.
#[test]
fn pages_have_the_same_fills_and_masks() {
    let (id, _) = shape(&[plain("masked words")], -1.0, 0);
    let fade = [1.0, 3.0, 210.0, 0.0, 330.0, 0.0, 0.0, 2.0, 0.0, 0xFFFFFFFFu32 as f64, 1.0, 0xFF000000u32 as f64, 200.0, 0.0, 200.0, 60.0];
    let faint = [1.0, 3.0, 210.0, 0.0, 330.0, 0.0, 0.0, 2.0, 0.0, 0xFF000000u32 as f64, 1.0, 0.0, 200.0, 60.0, 200.0, 60.0];
    let words = |light: f64, y: f64, mask: &[f64]| [&[23.0, light, 200.0, y, 100.0, 60.0, mask.len() as f64][..], mask, &[7.0, id as f64, -1.0, 210.0, y + 10.0, RED, 12.0]].concat();
    let shapes = [&[23.0, 0.0, 200.0, 130.0, 100.0, 60.0, 8.0, 2.0, 0.0, 0x80000000u32 as f64, 210.0, 130.0, 80.0, 60.0, 30.0][..],
                  &[1.0, 0.0, RED, 200.0, 130.0, 70.0, 40.0, 1.0, 0.0, BLUE, 230.0, 150.0, 70.0, 40.0, 12.0]].concat();
    let small = |x: f64, y: f64, focus: [f64; 2], degrees: f64, spread: f64| vec![1.0, 4.0, x + 40.0, y + 40.0, 30.0, 15.0, degrees, focus[0], focus[1], spread, 3.0, 0.0, RED, 0.5, 0x8000FF00u32 as f64, 1.0, BLUE, x, y, 80.0, 80.0];
    let ops = [squares(6.0, &[3.0, 10.0, 10.0, 50.0, 30.0, 2.0, 2.0, 0.0, RED, 1.0, BLUE], &[4.0]), small(100.0, 5.0, [0.0, 0.0], 30.0, 0.0), small(10.0, 100.0, [0.6, 0.3], 30.0, 0.0),
               small(100.0, 100.0, [0.6, 0.3], -20.0, 2.0), small(310.0, 115.0, [-0.4, 0.0], 0.0, 1.0),
               vec![1.0, 3.0, 320.0, 10.0, 330.0, 20.0, 1.0, 2.0, 0.0, RED, 1.0, BLUE, 310.0, 5.0, 60.0, 50.0], words(1.0, 0.0, &fade), words(0.0, 60.0, &faint), shapes].concat();
    let ours = Shot::of(&ops);
    let id = pdf_of(&[]);
    let pdf = [pdf_page(id, W as f64, H as f64, &ops).unwrap_or_else(|| panic!("{}", why())), pdf_end(id)].concat();
    let id = rs_xps();
    let page = kept(|p| unsafe { rs_xps_page(id, W as f64, H as f64, ops.as_ptr(), ops.len(), p) });
    let xps = [page, kept(|p| unsafe { rs_xps_end(id, null(), 0, p) })].concat();
    let has = |s: &str| xps.windows(s.len()).filter(|w| *w == s.as_bytes()).count();
    assert_eq!((has("<Path Data=\"F0"), has("SpreadMethod=\"Reflect\""), has("SpreadMethod=\"Repeat\""), has("<Canvas.OpacityMask><ImageBrush"), has("<Glyphs ")), (1, 1, 1, 2, 2), "{}", why());
    assert!(has(" Transform=\"0.866,0.5,-0.5,0.866,") == 2 && has("GradientOrigin=\"68,144.5\"") == 1, "an oval's place");
    let Some(dir) = std::env::var_os("RALLY_SKIA_FILLS").map(std::path::PathBuf::from) else { return };
    std::fs::write(dir.join("fills.pdf"), pdf).unwrap();
    std::fs::write(dir.join("fills.xps"), xps).unwrap();
    let mut out = Vec::from(format!("P6 {W} {H} 255\n"));
    for y in 0..H { for x in 0..W { let (b, g, r) = ours.at(x, y); out.extend([r, g, b]) } }
    std::fs::write(dir.join("fills.ppm"), out).unwrap();
}

/// A label (text.rs) beside the same text in more width than it needs, which takes a paragraph.
#[test]
fn a_label_is_what_a_paragraph_makes_of_it() {
    shape(&[plain("a")], -1.0, 0);
    let one = |t: &str, families: &str, size: f64, weight: f64, flags: f64, width: f64| {
        let run = [t.len() as f64, size, weight, families.len() as f64, flags, -1.0, 0.0, 0.0, 0.0, 0.0, -1.0];
        let mut out = vec![0.0; 9];
        let id = unsafe { rs_shape(t.as_ptr(), t.len(), run.as_ptr(), 1, families.as_ptr(), families.len(), width, 0.0, -1, 0, out.as_mut_ptr(), 9) };
        assert!(id > 0, "{}", why());
        (id, out)
    };
    let mut seed = 7u32;
    let mut next = |n: u32| { seed = seed.wrapping_mul(1664525).wrapping_add(1013904223); (seed >> 8) % n };
    let known = ["1,234.50", "AVA To. office fi ffl", "12:30 x 4 -> 3x4 != 5", "(1/2) 10% a--b www. Tj", " two  spaces  within", "%$#@!^&*()_+[]{}|;':\",./<>?`~"];
    let texts: Vec<String> = known.iter().map(|t| t.to_string()).chain((0..150).map(|_| {
        let n = 1 + next(24);
        (0..n).map(|_| char::from(b' ' + next(95) as u8)).collect::<String>().trim_end().to_string()
    })).filter(|t| !t.is_empty()).collect();
    for (families, size, weight, flags) in [("Inter", 13.0, 400.0, 0.0), ("Inter\0tnum=1,liga=0", 13.5, 400.0, 0.0), ("Inter", 20.0, 700.0, 2.0), ("serif,Inter", 15.0, 400.0, 0.0), ("monospace", 12.0, 700.0, 0.0), ("no such font,sans-serif", 17.25, 300.0, 2.0),
        (".AppleSystemUIFont,Segoe UI,system-ui", 13.0, 400.0, 0.0), (".AppleSystemUIFont,Segoe UI,system-ui", 28.0, 600.0, 0.0)] {
        for t in &texts {
            let (label, long) = (one(t, families, size, weight, flags, -1.0), one(t, families, size, weight, flags, 100000.0));
            let what = format!("{t:?} in {families:?} {size} {weight} {flags}");
            // asked under one lock: a font that another test adds has every text hold a paragraph
            let run = [t.len() as f64, size, weight, families.len() as f64, flags, -1.0, 0.0, 0.0, 0.0, 0.0, -1.0];
            for (width, paragraph) in [(-1.0, false), (100000.0, true)] {
                assert!(with(false, |s| Ok(text::Shaped::new(&s.fonts, t.as_bytes(), &run, families.as_bytes(), width, 0.0, -1, false)?.holds_paragraph() == paragraph)), "{what} {width}");
            }
            assert!(label.1.iter().zip(&long.1).all(|(a, b)| (a - b).abs() < 0.001), "{what}: {:?} {:?}", label.1, long.1);
            assert_eq!(Shot::of(&text_op(label.0, BLACK)).apart(&Shot::of(&text_op(long.0, BLACK))), 0, "{what}");
            assert_eq!(clusters(label.0), clusters(long.0), "{what}");
            rs_forget(label.0);
            rs_forget(long.0);
        }
    }
}

// ---- several cores, plain boxes and small pictures -------------------------------------------------------------------------

/// A list on a frame of its own size, in so many bands. -> the pixels, the answer, and whether it may be drawn in several
fn banded(wide: usize, high: usize, scale: f64, ops: &[f64], bands: usize, on: &[u8]) -> (Vec<u8>, usize, bool) {
    let several = std::cell::Cell::new(false);
    let mut px = on.to_vec();
    let frame = frame::Frame { px: px.as_mut_ptr(), wide: wide as i32, high: high as i32, stride: wide * 4 };
    let bad = with(usize::MAX, |s| unsafe { frame::paint_pixels(frame, s, scale, ops, &[], |_| { several.set(true); bands }) }.ok_or("no frame".into()));
    (px, bad, several.get())
}
fn picture(w: usize, h: usize, at: impl Fn(usize, usize) -> [u8; 4]) -> u32 {
    let px: Vec<u8> = (0..h).flat_map(|y| (0..w).map(move |x| (x, y))).flat_map(|(x, y)| at(x, y)).collect();
    unsafe { rs_image(px.as_ptr(), w as i32, h as i32, w * 4) }
}
/// Something of every kind that several threads may draw, over all of 1200 x 800 and past its edges.
fn everything() -> Vec<f64> {
    let words = shape(&[plain("Words with a "), Run("wave", 17.0, RED, [0.0; 3]), Run(" and a line", 1.0, -1.0, [0.0; 3])], 400.0, 0).0 as f64;
    let im = picture(300, 200, |x, y| [(x * 5) as u8, (y * 3) as u8, (x * y) as u8, 255]) as f64;
    let mut o = vec![1.0, 0.0, WHITE, 0.0, 0.0, 1200.0, 800.0];
    for i in 0..40 {
        let (x, y) = (i as f64 * 29.7 - 10.0, i as f64 * 20.3 - 7.0);
        o.extend([2.0, 0.0, 0x80FF0000u32 as f64, x, y, 120.5, 61.3, 9.0, 5.0, 0.0, BLACK, 1.5, 1100.0 - x, y, 90.0, 47.0, 11.0]);
        o.extend([3.0, 0.0, 0xC00000FFu32 as f64, 2.0, x, 0.0, 1200.0 - x, 799.0, 8.0, 0x60000000u32 as f64, 2.0, 5.0, 17.0, 1.0, 600.0, y, 80.0, 40.0, 6.0]);
        o.extend([7.0, words, -1.0, 40.0 + x, y, BLACK, 13.0, im, x, 780.0 - y, 131.0, 77.0, 0.0, 0.0, 300.0, 200.0]);
    }
    o.extend(oval([0.3, 0.2], 30.0, 1.0));
    o.extend([vec![20.0, 600.0, 400.0, 31.0, 1.3, 0.8], squares(6.0, &[0.0, RED], &[4.0]), squares(18.0, &[0.0, BLACK, 3.0], &[]), vec![12.0]].concat());
    o.extend([vec![9.0, 5.0, 12.0, 80.0, 55.0, 11.0, 0.5, 10.0, 15.0, 60.0, 70.0, 1.0, 0.0, BLUE, 0.0, 0.0, 200.0, 200.0, 12.0, 12.0]].concat());
    o.extend(masked(1.0, &oval([0.0, 0.0], 0.0, 0.0)));
    let many: Vec<f64> = (0..300).flat_map(|i| [(i * 97 % 1210) as f64 + 0.3, (i * 61 % 805) as f64 + 0.7]).collect();
    for (square, size) in [(0.0, 9.0), (1.0, 7.5)] { o.extend([&[27.0, square, size, 0x9000A000u32 as f64, 300.0][..], &many].concat()); }
    o.extend(triangles());
    o.extend([1.0, 5.0, 900.0, 300.0, 45.0, 2.0, 0.0, RED, 1.0, BLUE, 850.0, 180.0, 100.0, 240.0]);
    o.extend([30.0, 0.0, 500.0, 350.0, 60.0, 60.0, 1.0, 0.0, 0xFFFFFF00u32 as f64, 510.0, 360.0, 40.0, 40.0, 12.0]);
    o.extend([10.0, 300.0, 200.0, 15.0, 1.0, 1.0, 0.0, 0x80008000u32 as f64, -301.0, -200.5, 1201.0, 2.0, 1.0, 0.0, RED, 200.3, 100.7, 300.4, 200.2, 12.0]);
    o
}

#[test]
fn bands_leave_the_pixels_that_one_thread_does() {
    let ops = everything();
    let (w, h) = (1200, 800);
    let old: Vec<u8> = (0..w * h * 4).map(|i| if i % 4 == 3 { 255 } else { (i * 7) as u8 }).collect();
    let part = |b: [f64; 4]| [&[9.0][..], &b, &ops, &[12.0]].concat();
    for scale in [1.0, 1.25, 2.0] {
        for o in [ops.clone(), part([100.0, 0.0, 300.0, 390.0]), part([0.0, 33.3, 1200.0, 200.0]), [part([10.0, 0.0, 580.0, 300.0]), part([20.0, 310.0, 560.0, 85.0])].concat()] {
            let (one, bad, several) = banded(w, h, scale, &o, 1, &old);
            assert!(several && bad == 0, "{}", why());
            for n in [2, 3, 4] {
                let (many, bad, _) = banded(w, h, scale, &o, n, &old);
                assert_eq!(bad, 0);
                let apart: Vec<u8> = one.iter().zip(&many).map(|(a, b)| a.abs_diff(*b)).filter(|d| *d > 0).collect();
                assert!(apart.iter().all(|d| *d == 1) && apart.len() < w * h * 4 / 200, "{n} bands at {scale}: {} bytes, by {:?}", apart.len(), apart.iter().max());
            }
        }
    }
}

#[test]
fn bands_say_what_cannot_be_read_and_leave_glass_and_layers_to_one_thread() {
    let ground = vec![255; W * H * 4];
    let ok = vec![1.0, 0.0, WHITE, 0.0, 0.0, 400.0, 200.0];
    assert_eq!(banded(W, H, 1.0, &[ok.clone(), vec![99.0]].concat(), 4, &ground).1, 8);
    assert_eq!(banded(W, H, 1.0, &[ok.clone(), vec![7.0, 1e9, -1.0, 0.0, 0.0, BLACK]].concat(), 4, &ground).1, 8);
    let layer = [ok, vec![17.0, rs_layer() as f64, 1.0, 10.0, 10.0, 300.0, 150.0, 1.0, 0.0, 0.0, 1.0, 5.0, 5.0, 0.0, 7.0, 1.0, 0.0, RED, 10.0, 10.0, 200.0, 100.0]].concat();
    let turned = vec![20.0, 100.0, 90.0, 30.0, 1.0, 1.0, 9.0, 50.0, 50.0, 100.0, 80.0, 1.0, 0.0, RED, 0.0, 0.0, 200.0, 200.0, 12.0, 12.0];
    let path = [squares(19.0, &[], &[]), vec![2.0, 0.0, RED, 0.0, 0.0, 95.0, 95.0, 9.0, 12.0]].concat();
    let large = vec![11.0, 0.5, 0.0, 0.0, 400.0, 200.0, 1.0, 0.0, RED, 0.0, 0.0, 200.0, 200.0, 12.0];
    let corners = [&corners([0.0, 0.0, 380.0, 30.0, 330.0, 190.0, 20.0, 150.0])[..], &[1.0, 0.0, RED, 0.0, 0.0, 100.0, 100.0, 12.0]].concat();
    for o in [glass(10.0), layer, turned, path, large, corners] {
        let (one, many) = (banded(W, H, 1.0, &o, 1, &ground), banded(W, H, 1.0, &o, 4, &ground));
        assert!(one == many && one.1 == 0 && !one.2);
    }
}

#[test]
fn a_box_of_one_colour_is_what_the_other_way_draws() {
    for turned in [0.0, 33.0] {
        let of = |kind: &[f64]| Shot::of(&[&[20.0, 200.0, 100.0, turned, 1.1, 0.9, 1.0][..], kind, &[50.3, 20.7, 211.4, 99.2, 12.0]].concat());
        assert_eq!(of(&[0.0, 0xFF3366CCu32 as f64]).apart(&of(&[1.0, 0.0, 0.0, 9.0, 0.0, 2.0, 0.0, 0xFF3366CCu32 as f64, 1.0, 0xFF3366CCu32 as f64])), 0);
    }
    assert_eq!(Shot::of(&[1.0, 0.0, 0x80000000u32 as f64, 0.0, 0.0, 400.0, 200.0]).at(5, 5).0, 127);
}

#[test]
fn a_picture_shown_small_has_all_its_pixels_in_it() {
    // one line in eight is black: an eighth of the light is gone, wherever the lines fall
    let lines = picture(800, 800, |_, y| if y % 8 == 3 { [0, 0, 0, 255] } else { [255; 4] }) as f64;
    let shown = |side: f64| Shot::of(&[13.0, lines, 0.0, 0.0, side, side, 0.0, 0.0, 800.0, 800.0]);
    let s = shown(100.0);
    for y in 5..95 { assert!(s.at(50, y).0.abs_diff(223) <= 2, "row {y}: {:?}", s.at(50, y)); }
    // a part drawn again is as it was
    let mut again = Shot(s.0.clone());
    assert_eq!(again.draw(1.0, &[13.0, lines, 0.0, 0.0, 100.0, 100.0, 0.0, 0.0, 800.0, 800.0], &[13.0, 21.0, 40.0, 33.0]), 0);
    assert_eq!(s.apart(&again), 0);
}

#[test]
fn a_turned_picture_has_a_smooth_edge() {
    let black = picture(40, 40, |_, _| [0, 0, 0, 255]) as f64;
    let shown = |edges: f64, degrees: f64| vec![15.0, edges, 20.0, 200.0, 100.0, degrees, 1.0, 1.0, 13.0, black, 140.0, 60.0, 120.0, 80.0, 0.0, 0.0, 40.0, 40.0, 12.0];
    let between = |s: &Shot| s.count(|p| p != (0, 0, 0) && p != (255, 255, 255));
    for edges in [0.0, 1.0] { let n = between(&Shot::of(&shown(edges, 25.0))); assert!(n > 150, "turned, {edges}: {n}"); }
    assert_eq!(between(&Shot::of(&shown(2.0, 25.0))), 0, "not when edges are hard");
    for degrees in [0.0, 90.0] { assert_eq!(between(&Shot::of(&shown(1.0, degrees))), 0, "upright, {degrees}"); }
    // side by side between pixels, upright: no seam
    let s = Shot::of(&[15.0, 1.0, 13.0, black, 10.0, 10.0, 40.5, 40.0, 0.0, 0.0, 40.0, 40.0, 13.0, black, 50.5, 10.0, 40.0, 40.0, 0.0, 0.0, 40.0, 40.0]);
    assert!((12..88).all(|x| s.at(x, 30) == (0, 0, 0)));
    // a part drawn again, and drawn in bands
    let ops = shown(0.0, 25.0);
    let s = Shot::of(&ops);
    let mut again = Shot(s.0.clone());
    assert_eq!(again.draw(1.0, &[&[1.0, 0.0, WHITE, 0.0, 0.0, 400.0, 200.0][..], &ops].concat(), &[150.0, 47.0, 60.0, 33.0]), 0);
    assert_eq!(s.apart(&again), 0);
    let ground = vec![255; W * H * 4];
    for _ in 0..50 { assert!(banded(W, H, 1.0, &ops, 4, &ground).0.iter().zip(&s.0).all(|(a, b)| a.abs_diff(*b) <= 1)); }
}

/// A file's colours are those its profile means: the same numbers in Display P3, which phones write, are stronger colours than in sRGB.
#[test]
fn a_pictures_colour_profile_is_read() {
    use skia_safe::{named_primaries, named_transfer_fn, ColorSpace};
    let p3 = ColorSpace::new_cicp(named_primaries::CicpId::SMPTE_EG_432_1, named_transfer_fn::CicpId::IEC61966_2_1).unwrap();
    let px: Vec<u8> = [60u8, 80, 210, 255].repeat(16 * 16);      // b, g, r
    let read = |space: Option<ColorSpace>, format: EncodedImageFormat| {
        let how = ImageInfo::new((16, 16), ColorType::BGRA8888, AlphaType::Premul, space);
        let file = images::raster_from_data(&how, Data::new_copy(&px), 64).unwrap().encode(None, format, 100).unwrap();
        let mut size = [0; 2];
        let out = kept(|out| unsafe { rs_decode(file.as_ptr(), file.len(), 1000, size.as_mut_ptr(), out) });
        assert_eq!((size, out.len()), ([16, 16], 1024), "{}", why());
        [out[0], out[1], out[2], out[3]]
    };
    let near = |a: [u8; 4], b: [u8; 4]| a.iter().zip(b).all(|(a, b)| a.abs_diff(b) <= 3);
    for format in [EncodedImageFormat::PNG, EncodedImageFormat::JPEG] {
        for plain in [None, Some(ColorSpace::new_srgb())] { let c = read(plain, format); assert!(near(c, [60, 80, 210, 255]), "{format:?} without: {c:?}") }
        let c = read(Some(p3.clone()), format);
        assert!(c[2] > 220 && c[1] < 76 && c[3] == 255, "{format:?} in P3: {c:?}");
    }
}

#[test]
fn drawn_letters_have_room() {
    shape(&[plain("a")], -1.0, 0);
    assert_eq!(skia_safe::graphics::font_cache_limit(), LETTERS);
}

// ---- soft hyphens --------------------------------------------------------------------------------------------------------

const SOFT: &str = "co\u{AD}op\u{AD}er\u{AD}a\u{AD}tion";
const HEBREW: &str = "\u{5E9}\u{5DC}\u{5D5}\u{5DD}\u{AD}\u{5E2}\u{5D5}\u{5DC}\u{5DD}";
/// The lines, as from, to, x, width
fn lines(out: &[f64]) -> Vec<[f64; 4]> { out[2..2 + 7 * out[0] as usize].chunks(7).map(|l| [l[0], l[1], l[2], l[4]]).collect() }
/// What a text's glyphs say they are, by line, and how many glyphs that are
fn said(id: u32) -> Vec<(usize, String, usize)> {
    with(Vec::new(), |s| Ok(s.texts.get_mut(&id).unwrap().glyph_pieces(&s.fonts)?.into_iter().filter_map(|p| match p.mark { text::Mark::Glyphs(g) => Some((p.line, g.text, g.ids.len())), _ => None }).collect()))
}

#[test]
fn a_word_divided_at_a_soft_hyphen_shows_it() {
    let (id, out) = shape(&[plain(SOFT)], 88.0, 0);
    let (ls, cs) = (lines(&out), clusters(id));
    assert_eq!(ls.iter().map(|l| l[1]).collect::<Vec<_>>(), [11.0, 15.0]);
    // the caret has one place for it, as wide as it is, and the line ends after it
    let soft: Vec<f64> = cs.iter().filter(|c| SOFT.chars().nth(c[1] as usize) == Some('\u{AD}')).map(|c| c[4]).collect();
    assert_eq!(soft.len(), 4);
    assert!(soft[3] > 5.0 && soft[..3] == [0.0; 3], "{soft:?}");
    assert!((cs[10][3] + cs[10][4] - ls[0][3]).abs() < 0.01 && ls[0][3] <= 88.0, "{:?} in {:?}", cs[10], ls[0]);
    assert!(Shot::of(&text_op(id, BLACK)).0 != Shot::of(&text_op(shape(&[plain("cooperation")], 88.0, 0).0, BLACK)).0);
    // each soft hyphen is in the text once
    assert_eq!(said(id).into_iter().filter(|s| s.0 == 0).map(|s| s.1).collect::<String>(), "co\u{AD}op\u{AD}er\u{AD}a\u{AD}");
    // none where no line ends at it: on one line, at the end of the text, before a line break
    let wide = |t: &str, w: f64| clusters(shape(&[plain(t)], w, 0).0).iter().filter(|c| t.chars().nth(c[1] as usize) == Some('\u{AD}')).map(|c| c[4]).sum::<f64>();
    for (t, w) in [(SOFT, -1.0), (SOFT, 390.0), ("co\u{AD}", 100.0), ("co\u{AD}\nop", 100.0)] { assert_eq!(wide(t, w), 0.0, "{t:?} in {w}") }
}

#[test]
fn a_soft_hyphen_right_to_left_justified_indented_and_underlined() {
    // at the left of its line, which starts there
    let (id, out) = shape(&[plain(HEBREW)], 60.0, 1);
    let (ls, cs) = (lines(&out), clusters(id));
    assert!((cs[0][3] - ls[0][2]).abs() < 0.01 && cs[0][4] > 5.0 && (ls[0][2] + ls[0][3] - 60.0).abs() < 0.01, "{:?} in {:?}", cs[0], ls[0]);
    // justified: from edge to edge with the hyphen, either way, and in a line of both directions
    for (word, direction) in [("im\u{AD}por\u{AD}tant", 0), (HEBREW, 1), (HEBREW, 0), ("im\u{AD}por\u{AD}tant", 1)] {
        let t = [word; 8].join(" ");
        let mut hyphens = 0;
        for width in (120..200).step_by(7).map(f64::from) {
            for indent in [0.0, 20.0, -20.0] {
                let (id, out) = shape_as(&[plain(&t)], width, indent, direction, 1);
                let (ls, cs) = (lines(&out), clusters(id));
                assert_eq!(cs.iter().map(|c| c[1] as usize).collect::<std::collections::BTreeSet<_>>().len(), cs.len(), "one place for each");
                for (n, l) in ls[..ls.len() - 1].iter().enumerate() {
                    let on: Vec<_> = cs.iter().filter(|c| c[0] == n as f64).collect();
                    let (left, right) = on.iter().fold((f64::MAX, f64::MIN), |(a, b), c| (a.min(c[3]), b.max(c[3] + c[4])));
                    let edge = if direction == 0 && (n == 0) == (indent > 0.0) { indent.abs() } else { 0.0 };
                    let far = if direction == 1 && (n == 0) == (indent > 0.0) { width - indent.abs() } else { width };
                    let gaps = on.iter().any(|c| t.chars().nth(c[1] as usize) == Some(' ') && c[4] > 0.0);
                    if gaps { assert!((left - edge).abs() < 0.05 && (right - far).abs() < 0.05, "{word:?} {direction} in {width}, {indent}: line {n} from {left} to {right}, {l:?}") }
                    hyphens += (t.chars().nth(l[1] as usize - 1) == Some('\u{AD}')) as usize;
                }
            }
        }
        assert!(hyphens > 5, "{word:?} was divided {hyphens} times");
    }
    // the underline goes on under it
    let s = Shot::of(&text_op(shape(&[Run(SOFT, 1.0, RED, [0.0; 3])], 88.0, 0).0, BLACK));
    let row = (0..H).find(|y| (12..80).all(|x| red(s.at(x, *y)))).expect("an underline");
    assert!((12..96).all(|x| red(s.at(x, row))));
}

#[test]
fn a_page_of_a_pdf_and_of_xps_takes_a_drawn_hyphen() {
    let id = shape(&[plain(SOFT)], 88.0, 0).0;
    let xps = rs_xps();
    let page = kept(|p| unsafe { rs_xps_page(xps, W as f64, H as f64, text_op(id, BLACK).as_ptr(), 6, p) });
    assert!(!page.is_empty(), "{}", why());
    kept(|p| unsafe { rs_xps_end(xps, null(), 0, p) });
    let pdf = pdf_of(&[]);
    let bytes = [pdf_page(pdf, 400.0, 200.0, &text_op(id, BLACK)).unwrap(), pdf_end(pdf)].concat();
    if let Some(f) = std::env::var_os("RALLY_SKIA_PDF_SOFT") { std::fs::write(f, bytes).unwrap() }
}

// ---- points, triangles, corners, blends, and what paths say (shapes.rs) ------------------------------------------------------

/// Two triangles that share a side: a square of 100 at 200 50, red on the left and blue on the right
fn triangles() -> Vec<f64> {
    vec![28.0, 4.0, 200.0, 50.0, 300.0, 50.0, 300.0, 150.0, 200.0, 150.0, RED, BLUE, BLUE, RED, 6.0, 0.0, 1.0, 2.0, 0.0, 2.0, 3.0]
}
/// Shows a box of 100 by 100 at 0 0 with its corners elsewhere
fn corners(to: [f64; 8]) -> Vec<f64> { [&[29.0, 0.0, 0.0, 100.0, 100.0][..], &to].concat() }
fn square(a: f64, b: f64) -> Vec<f64> { vec![0.0, a, a, 1.0, b, a, 1.0, b, b, 1.0, a, b, 3.0] }

#[test]
fn many_points_are_as_one_by_one() {
    let at: Vec<f64> = (0..200).flat_map(|i| [(i % 20) as f64 * 19.0 + 12.3, (i / 20) as f64 * 18.0 + 12.6]).collect();
    for scale in [1.0, 1.5] {
        for size in [3.0, 8.0, 13.5] {
            let (mut many, mut each) = (Shot::new(), Shot::new());
            assert_eq!(many.draw(scale, &[&[27.0, 0.0, size, BLACK, 200.0][..], &at].concat(), &[]), 0, "{}", why());
            let ones: Vec<f64> = at.chunks(2).flat_map(|p| [27.0, 0.0, size, BLACK, 1.0, p[0], p[1]]).collect();
            assert_eq!(each.draw(scale, &ones, &[]), 0);
            let light = |s: &Shot| s.0.iter().map(|b| 255 - *b as u64).sum::<u64>() as f64;
            assert!((light(&many) / light(&each) - 1.0).abs() < 0.03, "size {size} at {scale}: {} for {}", light(&many), light(&each));
        }
    }
    // a dot under a matrix that turns it and is wider one way is as one that is drawn alone
    let turned = |points: Vec<f64>| Shot::of(&[&[15.0, 1.0, 20.0, 200.0, 100.0, 30.0, 2.0, 0.8][..], &points, &[12.0]].concat());
    let (many, each) = (turned([&[27.0, 1.0, 9.0, BLACK, 200.0][..], &at].concat()), turned(at.chunks(2).flat_map(|p| [27.0, 1.0, 9.0, BLACK, 1.0, p[0], p[1]]).collect()));
    // each is an eighth of a pixel from its place at the most, and an edge is that much off
    let off = many.0.iter().zip(&each.0).filter(|(a, b)| a.abs_diff(**b) > 48).count();
    assert!(off < 400 && each.count(|p| p == (0, 0, 0)) > 5000, "{off} bytes, by {}", many.apart(&each));
    // squares are whole pixels, unless edges are smooth
    let squares = [&[27.0, 1.0, 5.0, BLACK, 200.0][..], &at].concat();
    let between = |s: &Shot| s.count(|p| p != (0, 0, 0) && p != (255, 255, 255));
    assert_eq!(between(&Shot::of(&squares)), 0);
    assert!(between(&Shot::of(&[&[15.0, 1.0][..], &squares].concat())) > 200);
    assert_eq!(Shot::of(&[27.0, 0.0, 5.0, BLACK, 0.0]).apart(&Shot::new()), 0, "none at all");
    assert!(Shot::new().draw(1.0, &[27.0, 0.0, 5.0, BLACK, 3.0, 1.0], &[]) > 0);
}

#[test]
fn triangles_mix_their_corners_colours() {
    let s = Shot::of(&triangles());
    assert!(red(s.at(203, 100)) && s.at(297, 100).0 > 240 && s.at(250, 100).0.abs_diff(128) < 6 && s.at(190, 100) == (255, 255, 255));
    let each = vec![28.0, 3.0, 0.0, 0.0, 100.0, 0.0, 0.0, 100.0, RED, RED, RED, 0.0];
    assert!(red(Shot::of(&each).at(20, 20)), "without an order each three are one");
    let mut wrong = triangles();
    wrong[17] = 4.0;
    assert!(Shot::new().draw(1.0, &wrong, &[]) > 0, "no such corner");
}

#[test]
fn a_box_with_its_corners_elsewhere() {
    let fill = [1.0, 0.0, RED, 0.0, 0.0, 50.0, 100.0, 1.0, 0.0, BLUE, 50.0, 0.0, 500.0, 100.0, 12.0];
    let s = Shot::of(&[&corners([100.0, 20.0, 300.0, 70.0, 300.0, 130.0, 100.0, 180.0])[..], &fill].concat());
    // the left side is nearer, so the box's middle is seen right of the middle of its picture
    let turn = (100..300).find(|x| !red(s.at(*x, 100))).unwrap();
    assert!((225..260).contains(&turn), "{turn}");
    assert!(red(s.at(105, 30)) && s.at(295, 60) == (255, 255, 255) && s.at(310, 100) == (255, 255, 255), "and nothing outside it");
    let flat = Shot::of(&[&corners([10.0, 10.0, 110.0, 10.0, 110.0, 110.0, 10.0, 110.0])[..], &fill].concat());
    assert!(red(flat.at(30, 50)) && flat.at(80, 50) == (255, 0, 0) && flat.at(115, 50) == (255, 255, 255));
    let none = Shot::of(&[&corners([10.0; 8])[..], &fill, &[1.0, 0.0, RED, 0.0, 0.0, 9.0, 9.0]].concat());
    assert!(none.count(red) == 81, "corners in one place show nothing, and what follows is drawn");
}

#[test]
fn colours_meet_those_under_them() {
    let on = |mode: f64| Shot::of(&[1.0, 0.0, 0xFF808080u32 as f64, 0.0, 0.0, 200.0, 200.0, 30.0, mode, 50.0, 50.0, 100.0, 100.0, 1.0, 0.0, 0xFFFF4000u32 as f64, 50.0, 50.0, 100.0, 100.0, 12.0]);
    let near = |(b, g, r): (u8, u8, u8), to: [i32; 3]| [b, g, r].iter().zip(to).all(|(a, t)| (*a as i32 - t).abs() <= 2);
    assert!(near(on(0.0).at(100, 100), [0, 32, 128]) && near(on(1.0).at(100, 100), [128, 160, 255]) && near(on(9.0).at(100, 100), [128, 64, 127]));
    for mode in 0..15 { assert_eq!(on(mode as f64).at(20, 20), (128, 128, 128)); }
    assert!(Shot::new().draw(1.0, &[30.0, 15.0, 0.0, 0.0, 9.0, 9.0, 12.0], &[]) > 0, "no such mode");
}

#[test]
fn colours_go_round_a_place() {
    let s = Shot::of(&[1.0, 5.0, 100.0, 100.0, 0.0, 2.0, 0.0, RED, 1.0, BLUE, 0.0, 0.0, 200.0, 200.0]);
    let r = |x, y| s.at(x, y).2;
    assert!(r(103, 10) > 245 && r(190, 100).abs_diff(191) < 5 && r(100, 190).abs_diff(128) < 5 && r(10, 100).abs_diff(64) < 5 && r(97, 10) < 10);
    let turned = Shot::of(&[1.0, 5.0, 100.0, 100.0, 90.0, 2.0, 0.0, RED, 1.0, BLUE, 0.0, 0.0, 200.0, 200.0]);
    assert!(turned.at(190, 103).2 > 245 && turned.at(190, 97).2 < 10);
}

#[test]
fn paths_joined_and_asked() {
    let join = |a: &[f64], b: &[f64], how| {
        let out = kept(|p| unsafe { let n = rs_path_join(a.as_ptr(), a.len(), b.as_ptr(), b.len(), how, p); assert_ne!(n, usize::MAX, "{}", why()); n });
        out.chunks(8).map(|w| f64::from_ne_bytes(w.try_into().unwrap())).collect::<Vec<f64>>()
    };
    let inside = |p: &[f64], x, y| unsafe { rs_path_contains(p.as_ptr(), p.len(), x, y) == 1 };
    let (a, b) = (square(0.0, 60.0), square(40.0, 100.0));
    for (how, [first, both, second]) in [(0, [true, true, true]), (1, [false, true, false]), (2, [true, false, false])] {
        let p = join(&a, &b, how);
        assert_eq!([inside(&p, 20.0, 20.0), inside(&p, 50.0, 50.0), inside(&p, 80.0, 80.0)], [first, both, second], "{how}");
        assert!(!inside(&p, 80.0, 20.0));
    }
    assert!(join(&square(0.0, 10.0), &square(20.0, 30.0), 1).iter().all(|w| *w == 4.0), "nothing in both");
    let round = [0.0, 50.0, 0.0, 2.0, 100.0, 0.0, 100.0, 100.0, 50.0, 100.0, 3.0];
    let p = join(&round, &square(0.0, 50.0), 2);
    assert!(inside(&p, 70.0, 60.0) && !inside(&p, 45.0, 10.0), "curves too");
    let mut none = null();
    assert_eq!(unsafe { rs_path_join([9.0].as_ptr(), 1, a.as_ptr(), a.len(), 0, &mut none) }, usize::MAX);
    let along = |p: &[f64], far| { let mut at = [0.0; 4]; (unsafe { rs_path_along(p.as_ptr(), p.len(), far, at.as_mut_ptr()) }, at) };
    assert_eq!(along(&a, 90.0), (240.0, [60.0, 30.0, 0.0, 1.0]));
    let two = [&[0.0, 0.0, 0.0, 1.0, 10.0, 0.0][..], &[0.0, 100.0, 0.0, 1.0, 100.0, 30.0]].concat();
    assert_eq!(along(&two, 15.0), (40.0, [100.0, 5.0, 0.0, 1.0]));
    assert_eq!((along(&two, 99.0).1, along(&two, -5.0).1), ([100.0, 30.0, 0.0, 1.0], [0.0, 0.0, 1.0, 0.0]));
    assert_eq!(along(&[], 5.0), (0.0, [0.0; 4]));
}

/// Points, triangles, a sweep, corners and a blend
fn shapes_page() -> Vec<f64> {
    let at: Vec<f64> = (0..40).flat_map(|i| [10.0 + (i % 10) as f64 * 9.0, 10.0 + (i / 10) as f64 * 9.0]).collect();
    [vec![27.0, 0.0, 6.0, RED, 40.0], at, triangles(), vec![1.0, 5.0, 350.0, 50.0, 0.0, 2.0, 0.0, RED, 1.0, BLUE, 310.0, 10.0, 80.0, 80.0],
               corners([10.0, 80.0, 110.0, 100.0, 110.0, 160.0, 10.0, 190.0]), vec![1.0, 0.0, BLUE, 0.0, 0.0, 100.0, 100.0, 12.0],
               vec![30.0, 0.0, 280.0, 100.0, 60.0, 60.0, 1.0, 0.0, 0xFFFFFF00u32 as f64, 280.0, 100.0, 60.0, 60.0, 12.0]].concat()
}

/// The same page as a PDF, as XPS and in pixels: with RALLY_SKIA_SHAPES, a folder, written there to be compared.
#[test]
fn pages_have_points_triangles_corners_and_blends() {
    let ops = shapes_page();
    let ours = Shot::of(&ops);
    let id = pdf_of(&[]);
    let pdf = [pdf_page(id, W as f64, H as f64, &ops).unwrap_or_else(|| panic!("{}", why())), pdf_end(id)].concat();
    let within = |s: &str| pdf.windows(s.len()).any(|w| w == s.as_bytes());
    assert!(within("/Multiply") && within("/Subtype /Image"));
    let id = rs_xps();
    let page = kept(|p| unsafe { rs_xps_page(id, W as f64, H as f64, ops.as_ptr(), ops.len(), p) });
    let xps = [page, kept(|p| unsafe { rs_xps_end(id, null(), 0, p) })].concat();
    assert_eq!(xps.windows(11).filter(|w| w == b"<ImageBrush").count(), 4, "the dots, the triangles, the sweep and the box: {}", why());
    let Some(dir) = std::env::var_os("RALLY_SKIA_SHAPES").map(std::path::PathBuf::from) else { return };
    std::fs::write(dir.join("shapes.pdf"), pdf).unwrap();
    std::fs::write(dir.join("shapes.xps"), xps).unwrap();
    let mut out = Vec::from(format!("P6 {W} {H} 255\n"));
    for y in 0..H { for x in 0..W { let (b, g, r) = ours.at(x, y); out.extend([r, g, b]) } }
    std::fs::write(dir.join("shapes.ppm"), out).unwrap();
}

// ---- boundaries (breaks.rs) ----
fn breaks_of(kind: i32, text: &str) -> Vec<u32> {
    let mut out = vec![0u32; 4 * text.len() + 4];
    let n = unsafe { rs_breaks(kind, text.as_ptr(), text.len(), null(), 0, out.as_mut_ptr(), out.len()) };
    assert!(n >= 0, "{}", why());
    out.truncate(n as usize * if kind == 0 { 2 } else { 1 });
    out
}
/// The words of a text: the stretches between boundaries that are flagged as words.
fn words_of(text: &str) -> Vec<String> {
    let (b, chars) = (breaks_of(0, text), text.chars().collect::<Vec<_>>());
    b.chunks(2).zip(b.chunks(2).skip(1)).filter(|(_, to)| to[1] == 1).map(|(from, to)| chars[from[0] as usize..to[0] as usize].iter().collect()).collect()
}
#[test]
fn words_are_found_where_no_spaces_are_written() {
    assert_eq!(words_of("我们今天去图书馆看书。"), ["我们", "今天", "去", "图书", "馆", "看书"]);
    assert_eq!(words_of("สวัสดีครับผม"), ["สวัสดี", "ครับ", "ผม"]);
    assert_eq!(words_of("私は図書館で本を読みます"), ["私", "は", "図書館", "で", "本", "を", "読み", "ます"]);
}
#[test]
fn words_in_text_with_spaces() {
    assert_eq!(words_of("don't stop, snake_case 1,234.5 a-b foo.bar"), ["don't", "stop", "snake_case", "1,234.5", "a", "b", "foo", "bar"]);
    assert_eq!(breaks_of(0, ""), [0, 0]);
    assert_eq!(breaks_of(0, "a 😀b"), [0, 0, 1, 1, 2, 0, 3, 0, 4, 1]);     // a place counts a character past U+FFFF once
}
#[test]
fn sentences_lines_and_characters() {
    assert_eq!(breaks_of(1, "He came. He left."), [0, 9, 17]);
    // Unicode's rules know no abbreviations: a full stop before a capital ends a sentence
    assert_eq!(breaks_of(1, "Dr. No came at 3.5 p.m. today. He left."), [0, 4, 31, 39]);
    assert_eq!(breaks_of(2, "one two-three four"), [0, 4, 8, 14, 18]);
    assert_eq!(breaks_of(3, "ab"), [0, 1, 2]);
    assert_eq!(breaks_of(3, "e\u{301}a\r\n👨\u{200D}👩\u{200D}👧x🇫🇷"), [0, 2, 3, 5, 10, 11, 13]);
    assert_eq!(unsafe { rs_breaks(7, null(), 0, null(), 0, std::ptr::null_mut(), 0) }, -1);
}

// ---- where a caret can stand (stops.rs). The expected places are orders and joins, never numbers that follow a font. ----
fn caret(id: u32, pos: usize, after: bool) -> [f64; 5] {
    let mut out = [0.0; 5];
    assert_eq!(unsafe { rs_caret(id, pos, after as i32, out.as_mut_ptr()) }, 1, "{}", why());
    out
}
fn caret_x(id: u32, pos: usize) -> f64 { caret(id, pos, true)[0] }
fn hit(id: u32, x: f64, y: f64) -> (usize, bool) {
    let mut out = [0.0; 2];
    assert_eq!(unsafe { rs_hit(id, x, y, out.as_mut_ptr()) }, 1, "{}", why());
    (out[0] as usize, out[1] == 1.0)
}
fn range(id: u32, from: usize, to: usize) -> Vec<[f64; 4]> {
    let mut out = vec![0.0; 400];
    let n = unsafe { rs_range_rects(id, from, to, out.as_mut_ptr(), out.len()) };
    assert!(n >= 0, "{}", why());
    out[..n as usize].chunks(4).map(|r| [r[0], r[1], r[2], r[3]]).collect()
}
/// -> the place after the nth step, or None when the caret stays
fn step(id: u32, pos: usize, after: bool, right: bool, n: usize) -> Option<(usize, bool)> {
    let mut out = [0.0; 2];
    let stepped = unsafe { rs_step(id, pos, after as i32, right as i32, n, out.as_mut_ptr()) };
    assert!(stepped >= 0, "{}", why());
    (stepped == 1).then_some((out[0] as usize, out[1] == 1.0))
}
/// The positions a caret passes, stepping one way until it stays.
fn walk(id: u32, pos: usize, after: bool, right: bool) -> Vec<usize> {
    let (mut at, mut out) = ((pos, after), Vec::new());
    while let Some(to) = step(id, at.0, at.1, right, 1) { out.push(to.0); at = to; assert!(out.len() < 200) }
    out
}
fn stops(id: u32) -> Vec<Vec<f64>> {
    let mut out = vec![0.0; 600];
    let n = unsafe { rs_stops(id, out.as_mut_ptr(), out.len()) };
    out[..n].chunks(6).map(|c| c.to_vec()).collect()
}
fn rising(xs: &[f64]) -> bool { xs.windows(2).all(|w| w[0] < w[1]) }

#[test]
fn carets_in_plain_text_and_in_a_label_rise_with_the_position() {
    for (text, width) in [("plain text", -1.0), ("plain text", 500.0)] {     // a label, shaped with no paragraph, and a paragraph
        let (id, _) = shape(&[plain(text)], width, 0);
        let xs: Vec<f64> = (0..=10).map(|p| caret_x(id, p)).collect();
        assert!(xs[0] == 0.0 && rising(&xs), "{xs:?}");
        assert_eq!(caret(id, 4, false), caret(id, 4, true));
        assert_eq!(hit(id, xs[3] + 0.5, 5.0), (3, true));
        assert_eq!(hit(id, xs[4] - 0.5, 5.0), (4, false), "the right half of a letter is the place after it");
        assert_eq!(hit(id, 9999.0, 5.0).0, 10);
        assert_eq!(range(id, 2, 5).iter().map(|r| (r[0], r[0] + r[2])).collect::<Vec<_>>(), [(xs[2], xs[5])]);
        assert_eq!(range(id, 5, 2), range(id, 2, 5));
        assert!(range(id, 3, 3).is_empty());
        assert_eq!(walk(id, 0, true, true), (1..=10).collect::<Vec<_>>());
        assert_eq!(walk(id, 10, true, false), (0..10).rev().collect::<Vec<_>>());
        assert_eq!(step(id, 0, true, true, 3).map(|s| s.0), Some(3));
        assert_eq!(step(id, 8, true, true, 3), None);
    }
    // the two are placed alike
    let (label, para) = (shape(&[plain("office waffle AV To")], -1.0, 0).0, shape(&[plain("office waffle AV To")], 5000.0, 0).0);
    for p in 0..=19 { assert!((caret_x(label, p) - caret_x(para, p)).abs() < 1e-6, "position {p}") }
}
#[test]
fn a_ligature_is_shared_out_and_an_accent_joins_its_letter() {
    // Inter has no ffi ligature in every build; where the shaper joins letters, each still has a caret place of its own
    let (id, _) = shape(&[plain("office fi")], 500.0, 0);
    assert!(rising(&(0..=9).map(|p| caret_x(id, p)).collect::<Vec<_>>()));
    assert_eq!(stops(id).len(), 9);
    // a letter and a combining accent, then two accents on one letter: one stop each, and no caret inside
    let (id, _) = shape(&[plain("e\u{301}xa\u{301}\u{302}b")], 500.0, 0);
    assert_eq!(stops(id).iter().map(|c| (c[1], c[2])).collect::<Vec<_>>(), [(0.0, 2.0), (2.0, 3.0), (3.0, 6.0), (6.0, 7.0)]);
    assert_eq!(caret_x(id, 1), caret_x(id, 0), "inside a character the caret stands at its start");
    assert_eq!(walk(id, 0, true, true), [2, 3, 6, 7]);
    // an emoji of several characters and a flag
    let (id, _) = shape(&[plain("a👨\u{200D}👩\u{200D}👧b🇫🇷c")], 500.0, 0);
    assert_eq!(walk(id, 0, true, true), [1, 6, 7, 9, 10]);
    assert_eq!(range(id, 2, 3).len(), 1, "a range inside a character covers it");
}
#[test]
fn lam_and_alef_are_one_shape_with_two_stops() {
    let (id, _) = shape(&[plain("\u{633}\u{644}\u{627}\u{645}")], 500.0, -1);
    let cs = stops(id);
    assert_eq!(cs.len(), 4, "{cs:?}");
    assert!(cs.iter().all(|c| c[4] > 0.0 && c[5] == 1.0), "each letter has room of its own, and reads from the right: {cs:?}");
    // drawn from the right: the first letter is the rightmost
    let xs: Vec<f64> = (0..=4).map(|p| caret_x(id, p)).collect();
    assert!(rising(&xs.iter().rev().copied().collect::<Vec<_>>()), "{xs:?}");
    assert_eq!(walk(id, 0, true, false), [1, 2, 3, 4], "the left arrow goes on in the text");
}
#[test]
fn where_two_directions_meet_a_position_has_two_places() {
    let (id, _) = shape(&[plain("abc \u{5E9}\u{5DC}\u{5D5}\u{5DD} def")], 500.0, 0);     // abc, four Hebrew letters, def
    let (before, after) = (caret(id, 4, false), caret(id, 4, true));
    assert!(before[0] < after[0], "after the space, and at the right of the Hebrew word: {before:?} {after:?}");
    assert_eq!((before[4], after[4]), (0.0, 1.0), "the character it stands by reads from the left, or from the right");
    let (before, after) = (caret(id, 8, false), caret(id, 8, true));
    assert!(before[0] < after[0], "at the left of the Hebrew word, and before the space after it");
    assert_eq!(caret(id, 4, false)[0], caret(id, 8, false)[0], "the two places between the runs are each the other run's too");
    // every drawn place is passed once, from the left to the right
    let mut at = (0, true);
    let mut xs = vec![caret(id, 0, true)[0]];
    while let Some(to) = step(id, at.0, at.1, true, 1) { xs.push(caret(id, to.0, to.1)[0]); at = to }
    assert_eq!(xs.len(), 13);
    assert!(xs.windows(2).all(|w| w[0] <= w[1]), "{xs:?}");
    // a range over the meeting point is two rectangles, or one where they touch
    let r = range(id, 2, 6);
    assert!((1..=2).contains(&r.len()), "{r:?}");
    // a click on a Hebrew letter's right half is the position before it in the text
    let c = stops(id).into_iter().find(|c| c[1] == 5.0).unwrap();
    assert_eq!(hit(id, c[3] + 0.75 * c[4], 5.0), (5, true));
    assert_eq!(hit(id, c[3] + 0.25 * c[4], 5.0), (6, false));
}
#[test]
fn a_wrapped_lines_end_and_the_next_lines_start_are_one_position() {
    let (id, lines) = shape(&[plain("one two three four five six")], 90.0, 0);
    assert!(lines[0] >= 2.0);
    let next = lines[2 + 7] as usize;     // where the second line starts
    let (before, after) = (caret(id, next, false), caret(id, next, true));
    assert_eq!((before[3], after[3]), (0.0, 1.0), "the first line's end, or the second line's start");
    assert!(before[0] > 0.0 && after[0] == 0.0 && before[1] < after[1]);
    // stepping right off the first line arrives at the start of the second, drawn there
    assert_eq!(step(id, next - 1, true, true, 1), Some((next, true)));
    assert_eq!(step(id, next, true, false, 1).map(|s| s.0), Some(next - 1));
    // a range over both lines is a rectangle in each
    let r = range(id, next - 2, next + 2);
    assert_eq!(r.len(), 2);
    assert!(r[0][1] < r[1][1] && r[1][0] == 0.0);
    // a point below the last line is on it, and one above the first on that
    let last = lines[0] as usize - 1;
    assert_eq!(caret(id, hit(id, 0.0, 9999.0).0, true)[3], last as f64);
    assert_eq!(hit(id, 0.0, -50.0), (0, true));
}
#[test]
fn tabs_boxes_and_justified_lines_keep_their_places() {
    // a tab is as wide as to the next stop, and one stop
    let (id, _) = shape(&[plain("a\tb")], 500.0, 0);
    let xs: Vec<f64> = (0..=3).map(|p| caret_x(id, p)).collect();
    assert!(rising(&xs) && xs[2] - xs[1] > 3.0 * (xs[1] - xs[0]), "{xs:?}");
    // a box is room of the width it asks for
    let (id, _) = shape(&[plain("a"), Run("\u{FFFC}", 8.0, -1.0, [33.0, 10.0, 3.0]), plain("b")], 500.0, 0);
    assert!((caret_x(id, 2) - caret_x(id, 1) - 33.0).abs() < 0.01);
    assert_eq!(hit(id, caret_x(id, 1) + 5.0, 5.0), (1, true));
    // a justified line's last letter ends at the width, and its stops are where its clusters are
    let (id, _) = shape_as(&[plain("one two three four five six seven")], 120.0, 0.0, 0, 1);
    let first: Vec<Vec<f64>> = stops(id).into_iter().filter(|c| c[0] == 0.0).collect();
    let end = first.iter().map(|c| c[3] + c[4]).fold(0.0, f64::max);
    assert!((end - 120.0).abs() < 0.01, "{end}");
    assert_eq!(stops(id), clusters(id), "plain letters are cut no further");
    let r = range(id, 0, 3);
    assert_eq!(r.len(), 1);
}
#[test]
fn an_empty_paragraph_has_one_place_and_no_step() {
    for width in [-1.0, 80.0] {
        let (id, _) = shape(&[plain("")], width, 0);
        let c = caret(id, 0, true);
        assert!(c[0] == 0.0 && c[2] > 0.0 && c[3] == 0.0);
        assert_eq!(hit(id, 40.0, 3.0), (0, true));
        assert!(range(id, 0, 0).is_empty());
        assert_eq!(step(id, 0, true, true, 1), None);
        assert!(stops(id).is_empty());
    }
    assert_eq!(unsafe { rs_caret(987_654, 0, 1, [0.0; 5].as_mut_ptr()) }, 0);
    assert_eq!(unsafe { rs_step(987_654, 0, 1, 1, 1, [0.0; 2].as_mut_ptr()) }, -1);
}
#[test]
fn stops_of_many_paragraphs_are_let_go_of_and_made_again() {
    let text = "a".repeat(2_000) + " b";
    let ids: Vec<u32> = (0..120).map(|_| shape(&[plain(&text)], 5000.0, 0).0).collect();
    let first = caret_x(ids[0], 1500);
    for id in &ids { assert_eq!(caret_x(*id, 1500), first) }     // 240,000 stops: the first ones go
    assert_eq!(caret_x(ids[0], 1500), first);
    for id in ids { rs_forget(id) }
}
