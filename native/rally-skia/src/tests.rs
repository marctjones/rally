use crate::*;
use std::{ffi::c_void, ptr::null};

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
fn plain(t: &str) -> Run<'_> { Run(t, 0.0, -1.0, [0.0; 3]) }
fn shape(runs: &[Run], width: f64, direction: i32) -> (u32, Vec<f64>) { shape_in(runs, width, 0.0, direction) }
fn shape_in(runs: &[Run], width: f64, indent: f64, direction: i32) -> (u32, Vec<f64>) {
    static INTER: &[u8] = include_bytes!("../../../fonts/Inter-Regular.ttf");
    assert_eq!(unsafe { rs_font(INTER.as_ptr(), INTER.len(), b"Inter".as_ptr(), 5) }, 1);
    let text: String = runs.iter().map(|r| r.0).collect();
    let words: Vec<f64> = runs.iter().flat_map(|r| [r.0.len() as f64, 20.0, 400.0, 5.0, r.1, r.2, r.3[0], r.3[1], r.3[2]]).collect();
    let fams = "Inter".repeat(runs.len());
    let mut out = vec![0.0; 100];
    let id = unsafe { rs_shape(text.as_ptr(), text.len(), words.as_ptr(), runs.len(), fams.as_ptr(), fams.len(), width, indent, direction, out.as_mut_ptr(), out.len()) };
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
    let mut go = |t: &[u8], runs: &[f64]| unsafe { rs_shape(t.as_ptr(), t.len(), runs.as_ptr(), runs.len() / 9, b"Inter".as_ptr(), 5, -1.0, 0.0, 0, out.as_mut_ptr(), 9) };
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

#[test]
fn a_pdf_of_two_pages() {
    let (a, b) = (text_op(shape(&[plain("Findable מילה كلمة")], -1.0, 0).0, BLACK), glass(10.0));
    let ops: Vec<f64> = a.iter().chain(&b).copied().collect();
    let pages = [400.0, 200.0, a.len() as f64, 400.0, 200.0, b.len() as f64];
    unsafe {
        let mut p = null();
        let n = rs_pdf(pages.as_ptr(), 2, ops.as_ptr(), ops.len(), b"A title".as_ptr(), 7, &mut p);
        let bytes = many(p, n);
        assert!(bytes.starts_with(b"%PDF"), "{}", why());
        assert!(bytes.windows(8).any(|w| w == b"/Count 2"));
        if let Some(f) = std::env::var_os("RALLY_SKIA_PDF") { std::fs::write(f, bytes).unwrap() }
        assert_eq!(rs_pdf([400.0, 200.0, 9999.0].as_ptr(), 1, ops.as_ptr(), ops.len(), null(), 0, &mut p), 0);
    }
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
    assert_eq!(kept(|out| unsafe { rs_decode(file.as_ptr(), file.len(), size.as_mut_ptr(), out) }), px);
    assert_eq!(size, [2, 2]);
    // what lets the ground through is on white in a JPEG
    let clear = [0u8; 4 * 64];
    let file = kept(|out| unsafe { rs_encode(clear.as_ptr(), 8, 8, 32, 1, out) });
    let back = kept(|out| unsafe { rs_decode(file.as_ptr(), file.len(), size.as_mut_ptr(), out) });
    assert!(back.len() == 256 && back.iter().all(|b| *b > 250), "{}", why());
    assert!(kept(|out| unsafe { rs_decode(b"no picture".as_ptr(), 10, size.as_mut_ptr(), out) }).is_empty());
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
        assert!(unsafe { rs_shape(b"1171".as_ptr(), 4, words.as_ptr(), 1, family.as_ptr(), family.len(), -1.0, 0.0, 0, out.as_mut_ptr(), 20) } > 0, "{}", why());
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
