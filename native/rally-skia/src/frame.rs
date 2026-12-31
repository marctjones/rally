//! Drawing a display list: one buffer of f64 words, each operation its number and then its fields.
//!
//!   1 fill       paint x y w h             2 fill rounded   paint x y w h radius
//!   3 line       paint width x0 y0 x1 y1   4 outline        paint width x y w h
//!   5 rounded outline  paint width x y w h radius
//!   6 path       paint dx dy, the count of words that follow, then 0 x y | 1 x y | 2 x1 y1 x2 y2 x y | 3
//!                and 4 before all others in a path that is filled by the evenodd rule, and not by the winding one
//!  18 stroke     paint width dx dy, then the count and the same steps as 6
//!  21 line       as 3, and then a pen      22 stroke    as 18, but for a pen between the width and dx dy
//!  19 clip path  dx dy, the count and the steps; what follows until 12 is cut at the path
//!  20 transform  x y degrees sx sy; what follows until 12 is turned and scaled about (x, y)
//!   7 text       id line x y colour        line -1: all of it, its top left at x y; else that line, the left end of its baseline there
//!   8 shadow     colour dx dy blur spread x y w h radius
//!   9 clip x y w h     10 move the origin dx dy     11 as one picture  alpha x y w h     12 ends the last 9, 10 or 11
//!  13 picture    id x y w h, and the part of it, x y w h in its own pixels
//!  14 glass      x y w h radius sigma saturation tint     what is under it, blurred, its colours stronger or weaker, then the tint
//!  15 edges      0 on whole pixels, 1 smoothed, 2 neither; a page has no pixels, so there it is always 1. A turned picture's are smoothed with 0 too
//!  16 clear      x y w h                  makes it transparent
//!  17 layer      id version x y w h, a matrix a b c d e f, how many filters, 2 words each, then how many words its content takes, and
//!                those: drawn as one picture, all of it in the box, filtered, and moved by the matrix (x goes to ax + cy + e, y to
//!                bx + dy + f). With an id (rs_layer) the picture is kept, and its content drawn again only for another version
//!                or size; with 0 it is not. A filter is 1 blur sigma | 2 saturation | 3 tint, a colour | 4 opacity
//!  23 mask       1 by lightness or 0 by alpha, x y w h, how many words the mask takes, and those: what follows until 12, all of it in the
//!                box, is one picture that shows as much at each place as the mask is opaque there, or light and opaque
//!  24 part       the number of the item of a PDF's structure (pdf.rs) that what follows belongs to; 0 none, -1 decoration
//!  25 parts      what the next text's (7) letters belong to: a number for what comes before the first place, how many places, and for each its
//!                byte and a number, which holds from there on. After that text it is the first number again
//!  26 link       x y w h, how many bytes, and those, a word each: the address that the box goes to, on a page of a PDF
//!                24 to 26 say nothing about what is seen, and a list for anything but a PDF does without them
//!  27 points     0 round or 1 square, their size, a colour, how many, and x y of each: the middle of a dot. Square ones are whole pixels
//!                unless edges are smoothed
//!  28 triangles  how many places, x y of each, a colour for each, how many numbers follow, and those: three places' numbers for each
//!                triangle, which has their colours and between them what is between those. With none, each three places are one
//!  29 corners    x y w h, and x y of where its corners go: top left, top right, bottom right, bottom left. What follows until 12 is drawn as in
//!                a picture of the box that is seen from there. Outside the box nothing shows, nor where the corners make no such picture
//!  30 blend      a mode (MODES), x y w h; what follows until 12, all of it in the box, is one picture whose colours meet those under it
//!
//! A pen is how a line's ends and corners are and what it is broken into: cap (0 butt, 1 round, 2 square), join (0 miter, 1 round,
//! 2 bevel), the miter's limit, how far into the dashes it starts, and how many lengths, on and off in turn, follow: an even number, 0
//! for an unbroken line. Lengths are in units, as the width is.
//!
//! A paint is 0 colour | 1 x0 y0 x1 y1 stops | 2 x y radius stops; stops are how many, then a place (0 to 1) and a colour
//! for each. And 3 x0 y0 x1 y1 spread stops | 4 x y rx ry degrees fx fy spread stops: an oval, turned about its middle x y, whose colours
//! start at fx fy, a place in it as if it were a circle of radius 1 round 0 0 that is not turned. What is past the last stop is, by the
//! spread, 0 in its colour, 1 the stops again, 2 the stops there and back. And 5 x y degrees stops: the colours go round x y, with the clock, from
//! so many degrees past straight up on. A colour is 0xAARRGGBB.
use crate::{shapes, text::{Mark, Shaped}, State};
use skia_safe::{
    annotate, pdf, canvas::{SaveLayerRec, SrcRectConstraint}, color_filters, image_filters, images, luma_color_filter, surfaces, Bitmap, BlendMode, BlurStyle, Canvas, ClipOp, Color,
    ColorMatrix, Data, FilterMode, IRect, Image, ImageFilter, MaskFilter, Matrix, IPoint, Paint, PaintCap, PaintJoin, PaintStyle, Path, PathBuilder, PathEffect, PathFillType, Pixmap, Point, RRect, Rect,
    MipmapMode, Region, SamplingOptions, Shader, StrokeRec, TileMode, Contains, RoundOut,
};
use std::{collections::HashMap, ffi::c_void, panic, sync::OnceLock, thread};

/// What a list is drawn on. Blur differs: pixels in memory are blurred at a reduced size, and paper gets the tint alone.
#[derive(Clone, Copy, PartialEq)]
pub enum On { Pixels, #[cfg_attr(not(target_os = "macos"), allow(dead_code))] Gpu, Paper }

impl On { fn edges(self) -> Edges { if self == On::Paper { Edges::Smooth } else { Edges::Whole } } }

/// Whether the canvas draws on the GPU, which only macOS does
#[cfg(target_os = "macos")]
fn on_gpu(c: &Canvas) -> bool { c.recording_context().is_some() }
#[cfg(not(target_os = "macos"))]
fn on_gpu(_: &Canvas) -> bool { false }

/// What drawing reads, once `prepare` has gone over the list: texts whose glyphs are cut and pictures. Kept layers (operation 17) are the
/// only thing it changes, and None where several threads draw at once.
struct Held<'a> { texts: &'a HashMap<u32, Shaped>, images: &'a HashMap<u32, Image>, layers: Option<&'a mut HashMap<u32, Layer>> }
impl<'a> Held<'a> {
    fn own(s: &'a mut State) -> Held<'a> { Held { texts: &s.texts, images: &s.images, layers: Some(&mut s.layers) } }
}

/// -> 0, or 1 more than the word the list could not be read at
pub fn paint(c: &Canvas, s: &mut State, scale: f64, ops: &[f64], rects: &[f64], on: On) -> usize {
    prepare(s, scale, ops, on);
    let mut s = Held::own(s);
    if rects.is_empty() { return laid(c, &mut s, scale, ops, None, on, None) }
    rects.chunks_exact(4).map(|d| laid(c, &mut s, scale, ops, Some(d), on, None)).max().unwrap_or(0)
}
/// The list on c, or what of it is in a rectangle (in units) or in a band (in pixels). -> as paint
fn laid(c: &Canvas, s: &mut Held, scale: f64, ops: &[f64], part: Option<&[f64]>, on: On, band: Option<Clip>) -> usize {
    let base = c.save();
    c.scale((scale as f32, scale as f32));
    let within = if on == On::Pixels { Some(narrowed(c, band.unwrap_or_else(|| Clip::all(c)), part.map(rect))) }
                 else { if let Some(d) = part { c.clip_rect(rect(d), ClipOp::Intersect, false); } None };
    let mut start = 0;
    let whole = play(c, s, &mut Reader { ops, at: 0 }, on, within, on.edges(), &mut start).is_some();
    c.restore_to_count(base);
    if whole { 0 } else { start + 1 }
}

// ---- several cores -----------------------------------------------------------------------------------------------------
//
// A large part of a frame in memory is drawn in bands of whole rows, a thread each, which all play the whole list, each in a clip of
// its own: most of the time goes into filling pixels and not into reading the list. The pixels are the ones that a single
// thread draws, since a clip here leaves no trace (see below), but for a shade of 1 in 255 in some that an edge covers in part.
//
// Every band draws on a canvas over the whole frame, because Skia reckons a smoothed edge from where the canvas's bounds cut the shape:
// on a canvas of its own rows a band's slanted line had other pixels, by up to 24 in 255. So the threads share the frame's memory,
// and what keeps them apart is which bytes each one touches (rally #781):
//
//   the nth of n bands   its rows, top..bottom, and of the frame's first row and of its last the one pixel at x = n (Share::pins),
//                        which it reads, lets Skia draw on and then writes back
//   the first and last row   no band's: they are drawn afterwards, on this thread, when the others are done
//
// A band's canvas is made from the frame's address (Share::canvas), and Skia writes only inside the clip that the band lays round each
// drawing: its rows and those two pixels. The library's own code reads and writes the two pixels through the address as well. No slice
// or other reference to the frame's bytes exists while the threads run, so none can cover a byte that another thread writes.

/// A frame in memory: BGRA, premultiplied
#[derive(Clone, Copy)]
pub struct Frame { pub px: *mut u8, pub wide: i32, pub high: i32, pub stride: usize }
impl Frame {
    fn all(&self) -> IRect { IRect::from_wh(self.wide, self.high) }
    /// Draws on its canvas, on one thread. None when Skia takes no such frame
    /// # Safety
    /// px has stride x high bytes, and nothing else reads or writes them meanwhile.
    unsafe fn on<T>(&self, draw: impl FnOnce(&Canvas) -> T) -> Option<T> {
        let bytes = std::slice::from_raw_parts_mut(self.px, self.stride * self.high as usize);
        surfaces::wrap_pixels(&crate::info(self.wide, self.high), bytes, self.stride, None).map(|mut s| draw(s.canvas()))
    }
}

/// A band's part of a frame that several threads draw on at once: the nth, with the rows top..bottom.
#[derive(Clone, Copy)]
pub struct Share { frame: Frame, nth: i32, top: i32, bottom: i32 }
impl Share {
    /// The nth of n bands of the rows from..to. The first row of a frame and its last are in no band, and there are no more bands than
    /// the frame has pixels in a row, so that each has its own in those two rows.
    pub fn of(frame: Frame, from: i32, to: i32, nth: i32, n: i32) -> Share {
        let (from, to) = (from.max(1), to.min(frame.high - 1));
        let row = |i: i32| from + ((to - from) as i64 * i as i64 / n as i64) as i32;
        Share { frame, nth, top: row(nth), bottom: row(nth + 1) }
    }
    pub fn rows(&self) -> IRect { IRect::new(0, self.top, self.frame.wide, self.bottom) }
    /// The pixels outside its rows that are this band's: they give a region the bounds of the whole frame (Clip::pins).
    pub fn pins(&self) -> [IPoint; 2] { [(self.nth, 0).into(), (self.nth, self.frame.high - 1).into()] }
    /// The ends of its own first row, which do the same from left to right
    fn ends(&self) -> [IPoint; 2] { [(0, self.top).into(), (self.frame.wide - 1, self.top).into()] }
    /// What one of its pins or a pixel of its rows holds; and then it holds `new`. None for any other pixel.
    /// # Safety
    /// As Frame::on, but for the bytes that are this band's (see above): other threads may be at the rest.
    unsafe fn pin(&self, p: IPoint, new: Option<[u8; 4]>) -> Option<[u8; 4]> {
        if !(self.pins().contains(&p) || self.rows().contains(p)) || p.x >= self.frame.wide { return None }
        // SAFETY: inside the frame, and a pin of this band or in its rows, which no other thread reads or writes. Through the address: no
        // reference is made
        let at = self.frame.px.add(p.y as usize * self.frame.stride + 4 * p.x as usize) as *mut [u8; 4];
        let held = at.read();
        if let Some(new) = new { at.write(new); }
        Some(held)
    }
    /// A canvas over the whole frame, made from its address alone. None when Skia takes no such frame
    /// # Safety
    /// As Frame::on, but for the bytes that are this band's; what is drawn must be clipped to them (Clip::band).
    unsafe fn canvas<T>(&self, draw: impl FnOnce(&Canvas) -> T) -> Option<T> {
        let mut pixels = Bitmap::new();
        if !pixels.install_pixels(&crate::info(self.frame.wide, self.frame.high), self.frame.px as *mut c_void, self.frame.stride) { return None }
        Canvas::from_bitmap(&pixels, None).map(|c| draw(&c))
    }
}

/// What goes to another thread. The threads only read what they share, whose counts of references Skia keeps in one step each, and the
/// caller waits for them inside the library's lock. Of the frame each has bytes of its own (Share).
struct Across<T>(T);
unsafe impl<T> Send for Across<T> {}
impl<T> Across<T> { fn get(self) -> T { self.0 } }

/// How many bands for so many pixels. Each band costs a thread's start and going over the whole list, some 0.3 ms of a processor. Measured on
/// four cores, a frame of 5 million pixels takes up to 35 % less time so, for half as much processor time again to twice as much; one of 3 million little less, and one of 1 million more.
pub fn bands(pixels: usize) -> usize {
    static CORES: OnceLock<usize> = OnceLock::new();
    if pixels < LEAST { return 1 }
    *CORES.get_or_init(|| thread::available_parallelism().map_or(1, |n| n.get().min(4)))
}
const LEAST: usize = 4_000_000;

/// paint for a frame in memory, in as many bands as `bands` says for the count of pixels it may change. None: Skia took no such frame
/// # Safety
/// px has stride x high bytes, which nothing else reads or writes until this returns.
pub unsafe fn paint_pixels(f: Frame, s: &mut State, scale: f64, ops: &[f64], bands: impl Fn(usize) -> usize) -> Option<usize> {
    let all = f.all();
    let split = prepare(s, scale, ops, On::Pixels).and_then(|t| t.apart(all)).map(|(b, pixels)| (b, bands(pixels) as i32));
    let Some((b, n)) = split.filter(|(b, n)| *n > 1 && f.wide >= 2 * n && b.height() >= 4 * n) else {
        // SAFETY: the caller's word, and this thread alone draws
        return f.on(|c| laid(c, &mut Held::own(s), scale, ops, None, On::Pixels, None))
    };
    let (texts, images) = (&s.texts, &s.images);
    let band = |i: i32| {
        let share = Share::of(f, b.top, b.bottom, i, n);
        // SAFETY: the caller's word for the frame; of it this thread touches the bytes of the ith band, which are no other band's, and
        // everything drawn is inside Clip::band
        unsafe { share.canvas(|c| laid(c, &mut Held { texts, images, layers: None }, scale, ops, None, On::Pixels, Some(Clip::band(share)))) }
    };
    let mut bad = thread::scope(|scope| {
        let others: Vec<_> = (1..n).map(|i| {
            let work = Across(&band);
            (i, thread::Builder::new().name("rally-skia".into()).spawn_scoped(scope, move || Across(work.get()(i))))
        }).collect();
        let first = band(0);
        // one that could not be started is drawn here
        others.into_iter().map(|(i, t)| match t { Ok(t) => t.join().map_or_else(|e| panic::resume_unwind(e), Across::get), Err(_) => band(i) }).fold(first, |a, b| a.max(b))
    });
    // The first row and the last, of which the bands had a pixel each: the threads are over, and the frame is this thread's again
    for y in [0, f.high - 1] {
        if b.top <= y && y < b.bottom {
            let row = Clip { shown: IRect::new(0, y, f.wide, y + 1), share: None };
            // SAFETY: the caller's word, and this thread alone draws
            bad = bad.max(f.on(|c| laid(c, &mut Held { texts, images, layers: None }, scale, ops, None, On::Pixels, Some(row))));
        }
    }
    bad
}

/// What a list is, as far as drawing it in bands goes.
struct Survey { boxes: Vec<IRect>, everywhere: bool, layered: f64, alone: bool }
impl Survey {
    /// Where it may change something in the frame, and in how many pixels; None: it is for one thread. That is so for glass, which reads
    /// what the rows round it hold; for layers; for large pictures of their own, of which each band would make all; and for a clip that
    /// the canvas has itself, a path's or a turned box's, whose bounds then take pins in other bands (Clip::pins).
    fn apart(&self, all: IRect) -> Option<(IRect, usize)> {
        if self.alone { return None }
        let boxes = if self.everywhere { vec![all] } else { self.boxes.iter().filter_map(|b| IRect::intersect(b, &all)).collect() };
        let size = |b: &IRect| b.width() as f64 * b.height() as f64;
        let pixels = boxes.iter().map(size).sum::<f64>().min(size(&all));
        let around = boxes.into_iter().reduce(|a, b| IRect::new(a.left.min(b.left), a.top.min(b.top), a.right.max(b.right), a.bottom.max(b.bottom)))?;
        (self.layered <= pixels / 4.0).then_some((around, pixels as usize))
    }
}
/// Goes over a list before it is drawn: cuts the glyphs of its texts, and gives a picture that is shown small its smaller copies, so
/// that drawing changes neither. None where the list cannot be read, which drawing it will tell.
fn prepare(s: &mut State, scale: f64, ops: &[f64], on: On) -> Option<Survey> {
    let mut t = Survey { boxes: Vec::new(), everywhere: false, layered: 0.0, alone: false };
    survey(s, ops, Matrix::scale((scale as f32, scale as f32)), on, true, &mut t).map(|_| t)
}
fn survey(s: &mut State, ops: &[f64], m: Matrix, on: On, outer: bool, t: &mut Survey) -> Option<()> {
    let mut r = Reader { ops, at: 0 };
    let mut open = vec![m];
    while r.at < ops.len() {
        let m = *open.last()?;
        let first = outer && open.len() == 1;     // in no group
        let op = r.n()? as i32;
        let mut place = None;
        match op {
            1 => { r.pass_paint()?; place = Some(rect(r.take(4)?)); }
            2..=4 => { r.pass_paint()?; r.take(5)?; }
            5 => { r.pass_paint()?; r.take(6)?; }
            6 => { r.pass_paint()?; r.pass_path()?; }
            18 => { r.pass_paint()?; r.take(1)?; r.pass_path()?; }
            21 => { r.pass_paint()?; r.take(5)?; r.pass_pen()?; }
            22 => { r.pass_paint()?; r.take(1)?; r.pass_pen()?; r.pass_path()?; }
            7 => { let o = r.take(5)?; s.texts.get_mut(&(o[0] as u32))?.pieces(); }
            24 => { r.take(1)?; continue }
            25 => { r.take(1)?; let n = r.n()? as usize; r.take(n.checked_mul(2)?)?; continue }
            26 => { r.take(4)?; let n = r.n()? as usize; r.take(n)?; continue }
            8 => { r.take(10)?; }
            9 => { place = Some(rect(r.take(4)?)); t.alone |= !m.rect_stays_rect(); open.push(m); }
            10 => { r.take(2)?; open.push(m); }
            11 | 23 | 30 => {
                r.take(1)?;
                let b = m.map_rect(rect(r.take(4)?)).0;
                t.layered += b.width() as f64 * b.height() as f64;
                if op == 23 { let n = r.n()? as usize; let _ = survey(s, r.take(n)?, m, on, false, t); t.layered += b.width() as f64 * b.height() as f64; }
                open.push(m);
            }
            12 => { open.pop(); if open.is_empty() { return None } continue }
            13 => {
                let o = r.take(9)?;
                let id = o[0] as u32;
                let im = s.images.get(&id)?;
                if on != On::Paper && !im.has_mipmaps() && small(&m, &rect(&o[1..5]), &rect(&o[5..9])) {
                    if let Some(im) = im.with_default_mipmaps() { s.images.insert(id, im); }
                }
            }
            14 => { r.take(8)?; t.alone = true; }
            15 => { r.take(1)?; continue }
            16 => { place = Some(rect(r.take(4)?)); }
            27 => { r.take(3)?; let n = r.n()? as usize; r.take(n.checked_mul(2)?)?; }
            28 => { let n = r.n()? as usize; r.take(n.checked_mul(3)?)?; let n = r.n()? as usize; r.take(n)?; }
            29 => { let o = r.take(12)?; t.alone = true; open.push(shapes::seen(&rect(o), &o[4..12]).map_or(m, |by| Matrix::concat(&m, &by))); }
            17 => {
                let o = r.take(12)?;
                let n = r.n()? as usize;
                r.take(n.checked_mul(2)?)?;
                let count = r.n()? as usize;
                let own = Matrix::new_all(o[6] as f32, o[8] as f32, o[10] as f32, o[7] as f32, o[9] as f32, o[11] as f32, 0.0, 0.0, 1.0);
                t.alone = true;
                // what is wrong in it, or in a mask, matters only when it is drawn, which a kept one is not
                let _ = survey(s, r.take(count)?, Matrix::concat(&m, &own), on, false, t);
            }
            19 => { r.pass_path()?; t.alone = true; open.push(m); }
            20 => {
                let o = r.take(5)?;
                let mut turned = m;
                turned.pre_rotate(o[2] as f32, None).pre_scale((o[3] as f32, o[4] as f32), None);
                open.push(turned);
            }
            _ => return None,
        }
        if first { match place { Some(b) => t.boxes.push(m.map_rect(b).0.with_outset((1.0, 1.0)).round_out()), None => t.everywhere = true } }
    }
    (open.len() == 1).then_some(())
}

pub fn rect(o: &[f64]) -> Rect { Rect::from_xywh(o[0] as f32, o[1] as f32, o[2].max(0.0) as f32, o[3].max(0.0) as f32) }
pub fn read_path(r: &mut Reader) -> Option<Path> {
    let (dx, dy) = (r.n()?, r.n()?);
    let n = r.n()? as usize;
    read_steps(r.take(n)?, dx, dy)
}
/// The steps of a path, moved by dx dy
pub fn read_steps(steps: &[f64], dx: f64, dy: f64) -> Option<Path> {
    let n = steps.len();
    let mut w = Reader { ops: steps, at: 0 };
    let mut b = PathBuilder::new_with_fill_type(PathFillType::Winding);
    while w.at < n {
        match w.n()? as i32 {
            0 => { let o = w.take(2)?; b.move_to(point(o[0] + dx, o[1] + dy)); }
            1 => { let o = w.take(2)?; b.line_to(point(o[0] + dx, o[1] + dy)); }
            2 => { let o = w.take(6)?; b.cubic_to(point(o[0] + dx, o[1] + dy), point(o[2] + dx, o[3] + dy), point(o[4] + dx, o[5] + dy)); }
            3 => { b.close(); }
            4 => { b.set_fill_type(PathFillType::EvenOdd); }
            _ => return None,
        }
    }
    Some(b.detach())
}
pub fn color(v: f64) -> Color { Color::new(v as u32) }
pub fn point(x: f64, y: f64) -> Point { Point::new(x as f32, y as f32) }
pub fn linear() -> SamplingOptions { SamplingOptions::from(FilterMode::Linear) }
/// Whether a picture is shown at less than half its size. Four pixels of it then are not all there is under one of the canvas's, so what
/// they leave out would be missing or flicker; it is drawn from copies of it at a half, a quarter and so on of its size.
fn small(m: &Matrix, to: &Rect, of: &Rect) -> bool {
    to.width() * m.scale_x().hypot(m.skew_y()) < 0.499 * of.width() || to.height() * m.skew_x().hypot(m.scale_y()) < 0.499 * of.height()
}

/// A paint of one colour, with smooth edges. On Windows and Linux Skia has a second, older way to draw on BGRA pixels, which rounds
/// a smooth edge's pixels one way in pairs and another in runs, so a part painted again would differ from the whole by a shade. A
/// paint with a shader is never drawn that way, so there the colour is one, too. The paint is opaque then: Skia puts its alpha on what
/// the shader gives, which has the colour's already.
pub fn solid(ink: Color) -> Paint {
    let mut p = Paint::default();
    p.set_anti_alias(true);
    p.set_color(ink);
    #[cfg(not(target_os = "macos"))]
    { p.set_shader(skia_safe::shaders::color(ink)); p.set_alpha(255); }
    p
}

/// Reads words; None past the end.
pub struct Reader<'a> { pub ops: &'a [f64], pub at: usize }
impl<'a> Reader<'a> {
    pub fn n(&mut self) -> Option<f64> { let v = *self.ops.get(self.at)?; self.at += 1; Some(v) }
    pub fn f(&mut self) -> Option<f32> { self.n().map(|v| v as f32) }
    pub fn take(&mut self, n: usize) -> Option<&'a [f64]> { let r = self.ops.get(self.at..self.at.checked_add(n)?)?; self.at += n; Some(r) }
    /// The paint for what is drawn on c next
    fn paint(&mut self, c: &Canvas, on: On) -> Option<Paint> {
        let kind = self.n()? as i32;
        let at = match kind { 0 => return Some(solid(color(self.n()?))), 1 => self.take(4)?, 2 => self.take(3)?, 3 => self.take(5)?, 4 => self.take(8)?, 5 => self.take(3)?, _ => return None };
        let mut p = Paint::default();
        p.set_anti_alias(true);
        let n = self.n()? as usize;
        let stops = self.take(n.checked_mul(2)?)?;
        let (mut ps, mut cs): (Vec<f32>, Vec<Color>) = stops.chunks_exact(2).map(|s| (s[0] as f32, color(s[1]))).unzip();
        #[allow(deprecated)]
        let sh = match kind {
            1 => Shader::linear_gradient((point(at[0], at[1]), point(at[2], at[3])), &*cs, &*ps, TileMode::Clamp, None, None),
            2 => Shader::radial_gradient(point(at[0], at[1]), at[2] as f32, &*cs, &*ps, TileMode::Clamp, None, None),
            3 if at[..2] == at[2..4] => None,
            3 => Shader::linear_gradient((point(at[0], at[1]), point(at[2], at[3])), &*cs, &*ps, spread(at[4])?, None, None),
            5 => {
                let m = Matrix::rotate_deg_pivot(at[2] as f32 - 90.0, point(at[0], at[1]));     // Skia's begin on the right
                Shader::sweep_gradient(point(at[0], at[1]), &*cs, &*ps, TileMode::Clamp, None, None, &m)
            }
            _ => {
                let mut m = Matrix::translate(point(at[0], at[1]));
                m.pre_rotate(at[4] as f32, None).pre_scale((at[2] as f32, at[3] as f32), None);
                let (focus, mut tile, mut rings) = (point(at[5], at[6]), spread(at[7])?, 1.0);
                // Not every reader of PDFs can do what Skia writes there for rings. So they are told one by one, as far as the page goes
                if let (On::Paper, true, Some(back)) = (on, tile != TileMode::Clamp && !cs.is_empty(), m.invert()) {
                    rings = rings_over(focus, c.local_clip_bounds().unwrap_or_default(), &back);
                    (ps, cs) = ringed(&ps, &cs, rings as usize, tile == TileMode::Mirror);
                    tile = TileMode::Clamp;
                }
                let last = focus * (1.0 - rings);
                if focus == Point::default() { Shader::radial_gradient(focus, rings, &*cs, &*ps, tile, None, &m) }
                else { Shader::two_point_conical_gradient(focus, 0.0, last, rings, &*cs, &*ps, tile, None, &m) }
            }
        };
        match sh { Some(sh) => { p.set_shader(sh); } None => { p = solid(*cs.last()?); } }   // a gradient of no length
        Some(p)
    }
    /// Past a paint, a pen and a path
    pub fn pass_paint(&mut self) -> Option<()> {
        let n = match self.n()? as i32 { 0 => return self.take(1).map(|_| ()), 1 => 4, 2 => 3, 3 => 5, 4 => 8, 5 => 3, _ => return None };
        self.take(n)?;
        let stops = self.n()? as usize;
        self.take(stops.checked_mul(2)?).map(|_| ())
    }
    fn pass_pen(&mut self) -> Option<()> { self.take(4)?; let n = self.n()? as usize; self.take(n).map(|_| ()) }
    fn pass_path(&mut self) -> Option<()> { self.take(2)?; let n = self.n()? as usize; self.take(n).map(|_| ()) }
    /// Whether what comes next is the paint of one colour that lets nothing through
    fn opaque(&self) -> Option<Color> { match self.ops.get(self.at..self.at + 2)? { [0.0, ink] if color(*ink).a() == 255 => Some(color(*ink)), _ => None } }
    fn stroke(&mut self, c: &Canvas, on: On) -> Option<Paint> { let mut p = self.paint(c, on)?; p.set_style(PaintStyle::Stroke); p.set_stroke_width(self.f()?); Some(p) }
    /// Puts a pen's cap and join on p. -> its dashes, if it has any
    pub fn pen(&mut self, p: &mut Paint) -> Option<Option<PathEffect>> {
        let o = self.take(4)?;
        p.set_stroke_cap(match o[0] as i32 { 0 => PaintCap::Butt, 1 => PaintCap::Round, 2 => PaintCap::Square, _ => return None });
        p.set_stroke_join(match o[1] as i32 { 0 => PaintJoin::Miter, 1 => PaintJoin::Round, 2 => PaintJoin::Bevel, _ => return None });
        p.set_stroke_miter(o[2] as f32);
        let n = self.n()? as usize;
        let lengths: Vec<f32> = self.take(n)?.iter().map(|v| *v as f32).collect();
        if n == 0 { return Some(None) }
        PathEffect::dash(&lengths, o[3] as f32).map(Some)
    }
}

fn spread(v: f64) -> Option<TileMode> { Some(match v as i32 { 0 => TileMode::Clamp, 1 => TileMode::Repeat, 2 => TileMode::Mirror, _ => return None }) }

/// At which ring p lies, where the first is the circle of radius 1 round 0 0, and each next as much larger and farther from the focus: the t
/// for which p is t away from (1 - t) times the focus.
fn rings_to(focus: Point, p: Point) -> f32 {
    let q = p - focus;
    let (along, open) = (q.dot(focus), 1.0 - focus.dot(focus));
    (along + (along * along + open * q.dot(q)).sqrt()) / open
}
/// How many rings go over all of a box; back: from the box's places to where the first is that circle. No more than anyone could tell apart
pub fn rings_over(focus: Point, all: Rect, back: &Matrix) -> f32 { all.to_quad(None).iter().map(|p| rings_to(focus, back.map_point(*p))).fold(1.0, f32::max).ceil().min(500.0) }
/// The stops of so many rings as those of one, each second one the other way round if they go there and back.
pub fn ringed(ps: &[f32], cs: &[Color], rings: usize, back: bool) -> (Vec<f32>, Vec<Color>) {
    let mut one: Vec<(f32, Color)> = ps.iter().copied().zip(cs.iter().copied()).collect();
    if ps[0] > 0.0 { one.insert(0, (0.0, cs[0])); }
    if ps[ps.len() - 1] < 1.0 { one.push((1.0, cs[cs.len() - 1])); }
    let other: Vec<(f32, Color)> = if back { one.iter().rev().map(|(p, c)| (1.0 - p, *c)).collect() } else { one.clone() };
    (0..rings).flat_map(|n| (if n % 2 == 0 { &one } else { &other }).iter().map(move |(p, c)| ((n as f32 + p) / rings as f32, *c))).unzip()
}

/// How far from its path a stroke can reach: a miter goes past half the width, and so does a square end's corner.
pub fn stroke_reach(p: &Paint) -> f32 {
    let half = p.stroke_width() / 2.0;
    (half * if p.stroke_join() == PaintJoin::Miter { p.stroke_miter().max(2.0) } else { 2.0 }).max(1.0)
}
/// The dashes of a path as a path of their own, and the paint for that. They are made here and not by the canvas, which works them out
/// from where its clip is and draws some as points: so the same line has the same dashes in every part of a frame, on the GPU and on
/// paper. Skia makes no more than a million of them; a line of more is drawn unbroken.
pub fn dashed(path: Path, p: &Paint, dashes: Option<PathEffect>) -> (Path, Paint) {
    let Some(dashes) = dashes else { return (path, p.clone()) };
    let far = Rect::new(-1e9, -1e9, 1e9, 1e9);
    match dashes.filter_path(&path, &StrokeRec::from_paint(p, None, 4.0), far) {
        Some((mut b, rec)) => { let mut p = p.clone(); rec.apply_to_paint(&mut p); (b.detach(), p) }
        None => (path, p.clone()),
    }
}

// ---- clips on pixels in memory -----------------------------------------------------------------------------------------
//
// Skia reckons a smoothed edge from where the clip's bounds cut the shape, so the same shape has pixels a shade other inside
// another clip, and a part of a window painted again would not match what is round it. A clip there is therefore not the
// canvas's. `play` holds it, in the canvas's pixels, passes over what lies outside it, and lays it round one drawing at a time
// where that reaches past it: for a smoothed edge as a region with the same bounds as the whole canvas, by way of the pixels at
// two of its corners (or others: Clip::pins), which get back what they held. The GPU and paper have the canvas's own clip, and None here.

/// A clip in a canvas's pixels. share: for one of the bands that are drawn at once, while what it draws on is the frame itself and
/// no layer of the band's own.
#[derive(Clone, Copy)]
struct Clip { shown: IRect, share: Option<Share> }
impl Clip {
    fn all(c: &Canvas) -> Clip { Clip { shown: whole(c), share: None } }
    fn band(share: Share) -> Clip { Clip { shown: share.rows(), share: Some(share) } }
    fn none(self) -> Clip { Clip { shown: IRect::new_empty(), ..self } }
    /// For what is drawn on a layer inside the clip: the layer's pixels are its thread's own.
    fn on_layer(self) -> Clip { Clip { share: None, ..self } }
    /// Pixels that give a region the bounds of all the canvas: two of its corners. Those of a band are no other's: its pixel of the
    /// frame's first row and of its last, and the ends of its own first row.
    fn pins(&self, all: IRect) -> Vec<IPoint> {
        match self.share {
            Some(share) => [share.pins(), share.ends()].concat(),
            None => vec![(all.left, all.top).into(), (all.right - 1, all.bottom - 1).into()],
        }
    }
    /// What a pin holds; and then it holds `new`.
    fn pixel(&self, c: &Canvas, p: IPoint, new: Option<[u8; 4]>) -> Option<[u8; 4]> {
        match self.share {
            // SAFETY: Share::canvas's, which made the canvas that this clip is laid on
            Some(share) => unsafe { share.pin(p, new) },
            None => pixel(c, p, new),
        }
    }
}
/// All the canvas's pixels, which in a layer are the layer's.
fn whole(c: &Canvas) -> IRect { c.device_clip_bounds().unwrap_or_else(IRect::new_empty) }
/// The part of a clip that is in a rectangle too.
fn narrowed(c: &Canvas, clip: Clip, by: Option<Rect>) -> Clip {
    let Some(b) = by else { return clip };
    Clip { shown: IRect::intersect(&clip.shown, &c.local_to_device_as_3x3().map_rect(b).0.round()).unwrap_or_else(IRect::new_empty), ..clip }
}
/// The pixels that something drawn in b may change.
fn reach(c: &Canvas, b: Rect) -> IRect { c.local_to_device_as_3x3().map_rect(b).0.with_outset((2.0, 2.0)).round_out() }

/// What to go back to after a clip was laid: the canvas's saves, and what the pins held, with the clip that knows whose they are.
struct Cut { saves: usize, pins: Vec<(IPoint, [u8; 4])>, of: Option<Clip> }
impl Cut { fn none(c: &Canvas) -> Cut { Cut { saves: c.save_count(), pins: Vec::new(), of: None } } }
/// Lays the clip round something that is drawn in b. None when nothing of that is inside it.
fn cut(c: &Canvas, clip: Option<Clip>, b: Rect, smooth: bool) -> Option<Cut> {
    let mut cut = Cut { of: clip, ..Cut::none(c) };
    let Some(clip) = clip else { return Some(cut) };
    let all = whole(c);
    let b = IRect::intersect(&reach(c, b), &all)?;
    IRect::intersect(&clip.shown, &b)?;
    if clip.shown.contains(b) { return Some(cut) }
    let mut shown = Region::from_rect(clip.shown);
    if smooth {
        for p in clip.pins(all) {
            if clip.shown.contains(p) { continue }
            if let Some(held) = clip.pixel(c, p, None) {
                cut.pins.push((p, held));
                shown.op_rect(IRect::from_xywh(p.x, p.y, 1, 1), skia_safe::region::RegionOp::Union);
            }
        }
    }
    c.save();
    c.clip_region(&shown, ClipOp::Intersect);
    Some(cut)
}
fn mend(c: &Canvas, cut: Cut) {
    c.restore_to_count(cut.saves);
    if let Some(clip) = cut.of { for (p, held) in cut.pins { clip.pixel(c, p, Some(held)); } }
}
/// What a pixel of the canvas, or of the layer being drawn, holds; and then it holds `new`. For a canvas that one thread draws on.
fn pixel(c: &Canvas, p: IPoint, new: Option<[u8; 4]>) -> Option<[u8; 4]> {
    let top = c.access_top_layer_pixels()?;
    let (x, y) = (usize::try_from(p.x - top.origin.x).ok()?, usize::try_from(p.y - top.origin.y).ok()?);
    if x >= top.info.width() as usize || top.info.bytes_per_pixel() != 4 { return None }
    let at = y * top.row_bytes + 4 * x;
    let there = top.pixels.get_mut(at..at + 4)?;
    let held = [there[0], there[1], there[2], there[3]];
    if let Some(new) = new { there.copy_from_slice(&new); }
    Some(held)
}

#[derive(Clone, Copy, PartialEq)]
enum Edges { Whole, Smooth, Hard }

/// Where outlines go when edges are on whole pixels: a line an odd number of pixels wide runs through their middles, so
/// that it fills them; an even one runs between them. A box's far edges are a pixel nearer, as racket/draw has them.
struct Snap { sx: f64, sy: f64, tx: f64, ty: f64, dx: f64, dy: f64 }
impl Snap {
    /// p's lines then are whole pixels wide, one at least, as racket/draw has them.
    fn new(c: &Canvas, p: &mut Paint) -> Snap {
        let m = c.local_to_device_as_3x3();
        let (sx, sy) = (m.scale_x() as f64, m.scale_y() as f64);
        let pixels = |s: f64| (s * p.stroke_width() as f64 + 1e-3).floor().max(1.0);
        let half = |s: f64| pixels(s) % 2.0 / 2.0;
        let (dx, dy, wide) = (half(sx), half(sy), pixels(sx) / sx);
        p.set_stroke_width(wide as f32);
        Snap { sx, sy, tx: m.translate_x() as f64, ty: m.translate_y() as f64, dx, dy }
    }
    fn x(&self, v: f64) -> f64 { ((v * self.sx + self.tx + 1e-3).floor() + self.dx - self.tx) / self.sx }
    fn y(&self, v: f64) -> f64 { ((v * self.sy + self.ty + 1e-3).floor() + self.dy - self.ty) / self.sy }
    fn rect(&self, o: &[f64]) -> Rect {
        let far = |v: f64, by: f64, s: f64| v + (by - 1.0 / s).max(0.0);
        Rect::new(self.x(o[0]) as f32, self.y(o[1]) as f32, self.x(far(o[0], o[2], self.sx)) as f32, self.y(far(o[1], o[3], self.sy)) as f32)
    }
}

/// What a group goes back to at its end. picture: whether it is a picture of its own. mask: what is laid on that then
struct Open<'a> { edges: Edges, clip: Option<Clip>, cut: Cut, picture: bool, mask: Option<Mask<'a>> }
/// light: by its lightness, and not by its alpha alone
#[derive(Clone, Copy)]
pub struct Mask<'a> { pub light: bool, pub b: Rect, ops: &'a [f64] }
impl<'a> Mask<'a> {
    /// Operation 23, after its number
    pub fn read(r: &mut Reader<'a>) -> Option<Mask<'a>> {
        let light = r.n()? != 0.0;
        let b = rect(r.take(4)?);
        let n = r.n()? as usize;
        Some(Mask { light, b, ops: r.take(n)? })
    }
    /// The box of the layers: on a page a little more, or some readers of PDFs show a line of what is masked along its edge. What is drawn
    /// is cut at the box itself, for what is past the mask is not masked in a PDF
    fn layer(&self, on: On) -> Rect { if on == On::Paper { self.b.with_outset((2.0, 2.0)) } else { self.b } }
    /// Draws it on what is there, by p, with its lightness as alpha. A page is given it as a picture where that is asked for
    fn draw(&self, c: &Canvas, s: &mut Held, mut p: Paint, on: On, clip: Option<Clip>, edges: Edges) -> Option<()> {
        if self.light { p.set_color_filter(luma_color_filter::new()); }
        c.save_layer(&SaveLayerRec::default().bounds(&self.layer(on)).paint(&p));
        if on == On::Paper { c.clip_rect(self.b, ClipOp::Intersect, true); }
        let read = play(c, s, &mut Reader { ops: self.ops, at: 0 }, on, clip.map(Clip::on_layer), edges, &mut 0);
        c.restore();
        read
    }
    /// A picture of it, k pixels to a unit from the box's top left on, whose alpha is how much shows. None: it could not be read or made
    pub fn picture(&self, s: &mut State, k: f32) -> Option<Image> {
        prepare(s, k as f64, self.ops, On::Paper);
        self.pictured(&mut Held::own(s), k)
    }
    fn pictured(&self, s: &mut Held, k: f32) -> Option<Image> {
        let side = |v: f32| ((v * k).ceil() as i32).max(1);
        let mut own = surfaces::raster_n32_premul((side(self.b.width()), side(self.b.height())))?;
        let c = own.canvas();
        c.clear(Color::TRANSPARENT).scale((k, k)).translate((-self.b.left, -self.b.top));
        self.draw(c, s, Paint::default(), On::Paper, None, Edges::Smooth)?;
        Some(own.image_snapshot())
    }
    /// Leaves of the layer it is drawn on what it shows.
    fn lay(&self, c: &Canvas, s: &mut Held, on: On, clip: Option<Clip>, edges: Edges) -> Option<()> {
        let mut p = Paint::default();
        p.set_blend_mode(BlendMode::DstIn);
        // a PDF of Skia's masks by alpha alone; it would make a picture itself, of 72 dots to the inch
        if on == On::Paper && self.light {
            let k = dots(size_of(&c.local_to_device_as_3x3()), self.b);
            let im = self.pictured(s, k)?;
            let to = Rect::from_xywh(self.b.left, self.b.top, im.width() as f32 / k, im.height() as f32 / k);
            c.draw_image_rect_with_sampling_options(&im, None, to, linear(), &p);
            return Some(())
        }
        self.draw(c, s, p, if on == On::Pixels { On::Gpu } else { on }, clip, edges)
    }
}
/// Dots to the inch of what a page has as a picture, and the most a side of one has.
const DOTS: f32 = 300.0;
const MOST: f32 = 6000.0;
/// How many of a page's picture's pixels go to a unit in b, that the page shows so many times as large.
pub fn dots(larger: f32, b: Rect) -> f32 { (DOTS / 72.0 * larger).min(MOST / b.width().max(b.height()).max(1e-3)) }
/// How much larger the page shows what lies there.
pub fn size_of(m: &Matrix) -> f32 { m.scale_x().hypot(m.skew_y()).max(m.skew_x().hypot(m.scale_y())).clamp(0.05, 50.0) }

/// None when the list cannot be read; `start` is then the operation that was wrong.
fn play(c: &Canvas, s: &mut Held, r: &mut Reader, on: On, mut clip: Option<Clip>, mut edges: Edges, start: &mut usize) -> Option<()> {
    let mut open: Vec<Open> = Vec::new();
    let mut parts: Option<(f64, &[f64])> = None;     // operation 25, for the next text
    // draws in a box, inside the clip
    let within = |clip: Option<Clip>, b: Rect, smooth: bool, draw: &dyn Fn()| if let Some(held) = cut(c, clip, b, smooth) { draw(); mend(c, held); };
    while r.at < r.ops.len() {
        *start = r.at;
        match r.n()? as i32 {
            // filled the plain way, as fast as pixels can be written: a whole pixel of one colour is that colour, whoever puts it there
            1 if edges != Edges::Smooth && r.opaque().is_some() => {
                let mut p = Paint::default();
                p.set_color(r.opaque()?);
                r.pass_paint()?;
                let b = rect(r.take(4)?);
                within(clip, b, false, &|| { c.draw_rect(b, &p); });
            }
            1 => { let mut p = r.paint(c, on)?; let b = rect(r.take(4)?); p.set_anti_alias(edges == Edges::Smooth); within(clip, b, edges == Edges::Smooth, &|| { c.draw_rect(b, &p); }); }
            2 => { let mut p = r.paint(c, on)?; let b = rect(r.take(4)?); let q = r.f()?; p.set_anti_alias(edges != Edges::Hard); within(clip, b, true, &|| { c.draw_round_rect(b, q, q, &p); }); }
            op @ (3 | 21) => {
                let mut p = r.stroke(c, on)?; let o = r.take(4)?;
                let dashes = if op == 21 { r.pen(&mut p)? } else { None };
                p.set_anti_alias(edges != Edges::Hard);
                let (from, to) = if edges == Edges::Smooth { (point(o[0], o[1]), point(o[2], o[3])) }
                                 else { let n = Snap::new(c, &mut p); (point(n.x(o[0]), n.y(o[1])), point(n.x(o[2]), n.y(o[3]))) };
                let b = Rect::new(from.x.min(to.x), from.y.min(to.y), from.x.max(to.x), from.y.max(to.y));
                let far = stroke_reach(&p);
                if op == 3 { within(clip, b.with_outset((far, far)), true, &|| { c.draw_line(from, to, &p); }); continue }
                let mut line = PathBuilder::new();
                line.move_to(from).line_to(to);
                let (line, p) = dashed(line.detach(), &p, dashes);
                within(clip, b.with_outset((far, far)), true, &|| { c.draw_path(&line, &p); });
            }
            op @ (4 | 5) => {
                let mut p = r.stroke(c, on)?; let o = r.take(4)?; let q = if op == 5 { r.f()? } else { 0.0 };
                p.set_anti_alias(edges != Edges::Hard);
                let b = if edges == Edges::Smooth { rect(o) } else { Snap::new(c, &mut p).rect(o) };
                within(clip, b.with_outset((p.stroke_width(), p.stroke_width())), true, &|| { if q > 0.0 { c.draw_round_rect(b, q, q, &p); } else { c.draw_rect(b, &p); } });
            }
            6 => {
                let mut p = r.paint(c, on)?;
                p.set_anti_alias(edges != Edges::Hard);
                let path = read_path(r)?;
                within(clip, *path.bounds(), true, &|| { c.draw_path(&path, &p); });
            }
            op @ (18 | 22) => {
                let mut p = r.stroke(c, on)?;
                let dashes = if op == 22 { r.pen(&mut p)? } else { None };
                p.set_anti_alias(edges != Edges::Hard);
                let path = read_path(r)?;
                let far = stroke_reach(&p);
                let b = path.bounds().with_outset((far, far));
                let (path, p) = dashed(path, &p, dashes);
                within(clip, b, true, &|| { c.draw_path(&path, &p); });
            }
            19 => {
                open.push(Open { edges, clip, cut: Cut::none(c), picture: false, mask: None });
                c.save();
                let path = read_path(r)?;
                c.clip_path(&path, ClipOp::Intersect, true);
                if let Some(all) = clip { clip = Some(narrowed(c, all, Some(*path.bounds()))); }
            }
            20 => {
                open.push(Open { edges, clip, cut: Cut::none(c), picture: false, mask: None });
                c.save();
                let o = r.take(5)?;
                c.translate(point(o[0], o[1]));
                c.rotate(o[2] as f32, None);
                c.scale((o[3] as f32, o[4] as f32));
                c.translate(point(-o[0], -o[1]));
            }
            7 => {
                let o = r.take(5)?;
                let t = s.texts.get(&(o[0] as u32))?;
                let only = if o[1] < 0.0 { None } else { Some(o[1] as usize) };
                let (x, y) = match only { None => (o[2], o[3]), Some(l) => { let (left, base) = t.origin(l)?; (o[2] - left, o[3] - base) } };
                let mut p = Paint::default();
                p.set_anti_alias(true);
                let parts = parts.take();
                for piece in t.cut_pieces().iter().filter(|p| only.is_none_or(|l| p.line == l)) {
                    p.set_color(piece.ink.map(Color::new).unwrap_or(color(o[4])));
                    if let Some((before, places)) = parts {
                        let part = places.chunks_exact(2).take_while(|w| w[0] <= piece.at as f64).last().map_or(before, |w| w[1]);
                        pdf::set_node_id(c, part as i32);
                    }
                    match &piece.mark {
                        Mark::Glyphs(b) => within(clip, b.bounds().with_offset(point(x, y)), false, &|| { c.draw_text_blob(b, point(x, y), &p); }),
                        Mark::Wave(path, thick) => {
                            let mut p = p.clone();
                            p.set_style(PaintStyle::Stroke);
                            p.set_stroke_width(*thick);
                            within(clip, path.bounds().with_offset(point(x, y)).with_outset((*thick, *thick)), true, &|| {
                                c.save(); c.translate(point(x, y)); c.draw_path(path, &p); c.restore();
                            });
                        }
                        Mark::Bar(b) => { let b = b.with_offset(point(x, y)); within(clip, b, true, &|| { c.draw_rect(b, &p); }); }
                    }
                }
                if let Some((before, _)) = parts { pdf::set_node_id(c, before as i32); }
            }
            24 => { let part = r.n()? as i32; if on == On::Paper { pdf::set_node_id(c, part); } }
            25 => { let before = r.n()?; let n = r.n()? as usize; let places = r.take(n.checked_mul(2)?)?; if on == On::Paper { parts = Some((before, places)); } }
            26 => {
                let b = rect(r.take(4)?);
                let n = r.n()? as usize;
                // Skia wants a C string
                let to: Vec<u8> = r.take(n)?.iter().map(|w| *w as u8).chain([0]).collect();
                if on == On::Paper { annotate::rect_with_url(c, b, &Data::new_copy(&to)); }
            }
            8 => {
                let o = r.take(10)?;
                let mut p = solid(color(o[0]));
                if o[3] > 0.0 { p.set_mask_filter(MaskFilter::blur(BlurStyle::Normal, o[3] as f32 / 2.0, None)); }
                let b = rect(&o[5..9]).with_offset(point(o[1], o[2])).with_outset((o[4] as f32, o[4] as f32));
                let q = if o[9] > 0.0 { (o[9] + o[4]).max(0.0) as f32 } else { 0.0 };
                let far = 1.5 * o[3].max(0.0) as f32;     // three times the blur's sigma
                within(clip, b.with_outset((far, far)), true, &|| { c.draw_round_rect(b, q, q, &p); });
            }
            op @ (9 | 10) => {
                open.push(Open { edges, clip, cut: Cut::none(c), picture: false, mask: None });
                c.save();
                if op == 10 { let o = r.take(2)?; c.translate(point(o[0], o[1])); }
                else {
                    let b = rect(r.take(4)?);
                    // A box of pixels cannot say a turned rectangle, so that one is the canvas's own clip too, as a path's is (19)
                    let turned = clip.is_some() && !c.local_to_device_as_3x3().rect_stays_rect();
                    if turned { c.clip_rect(b, ClipOp::Intersect, true); }
                    match clip { Some(all) => clip = Some(narrowed(c, all, Some(b))), None => { c.clip_rect(b, ClipOp::Intersect, false); } }
                }
            }
            27 => {
                let o = r.take(3)?;
                let n = r.n()? as usize;
                let at: Vec<Point> = r.take(n.checked_mul(2)?)?.chunks_exact(2).map(|p| point(p[0], p[1])).collect();
                let size = o[1].max(0.0) as f32;
                let whole = o[0] != 0.0 && edges != Edges::Smooth;
                within(clip, shapes::around(&at).with_outset((size / 2.0, size / 2.0)), !whole, &|| shapes::points(c, &at, o[0] != 0.0, size, color(o[2]), whole, on));
            }
            28 => {
                let t = shapes::Triangles::read(r)?;
                within(clip, t.b, false, &|| t.draw(c, on == On::Paper));
            }
            29 => {
                open.push(Open { edges, clip, cut: Cut::none(c), picture: false, mask: None });
                c.save();
                let o = r.take(12)?;
                let b = rect(o);
                let by = shapes::seen(&b, &o[4..12]);
                // the canvas's own clip, as a path's is (19)
                if let Some(by) = &by { c.concat(by); }
                c.clip_rect(if by.is_some() { b } else { Rect::new_empty() }, ClipOp::Intersect, true);
                clip = clip.map(|all| if by.is_some() { narrowed(c, all, Some(b)) } else { all.none() });
                if edges == Edges::Whole { edges = Edges::Smooth }
            }
            op @ (11 | 30) => {
                let a = r.n()?; let b = rect(r.take(4)?);
                // where none of it shows, what is in it is read and passed over
                let held = cut(c, clip, b, true);
                let shows = held.is_some();
                open.push(Open { edges, clip, cut: held.unwrap_or(Cut::none(c)), picture: true, mask: None });
                if shows {
                    if op == 11 { c.save_layer_alpha_f(b, a.clamp(0.0, 1.0) as f32); }
                    else { c.save_layer(&SaveLayerRec::default().bounds(&b).paint(Paint::default().set_blend_mode(*shapes::MODES.get(a as usize)?))); }
                }
                clip = clip.map(|all| if shows { narrowed(c, all, Some(b)).on_layer() } else { all.none() });
            }
            23 => {
                let m = Mask::read(r)?;
                let held = cut(c, clip, m.b, true);
                let shows = held.is_some();
                open.push(Open { edges, clip, cut: held.unwrap_or(Cut::none(c)), picture: true, mask: shows.then_some(m) });
                if shows { c.save_layer(&SaveLayerRec::default().bounds(&m.layer(on))); }
                if shows && on == On::Paper { c.save(); c.clip_rect(m.b, ClipOp::Intersect, true); }
                clip = clip.map(|all| if shows { narrowed(c, all, Some(m.b)).on_layer() } else { all.none() });
            }
            12 => {
                let g = open.pop()?;
                if let Some(m) = g.mask {
                    if on == On::Paper { c.restore(); }
                    m.lay(c, s, on, clip, g.edges)?;
                }
                (edges, clip) = (g.edges, g.clip);
                mend(c, g.cut);
            }
            13 => {
                let o = r.take(9)?;
                let im = s.images.get(&(o[0] as u32))?;
                let to = rect(&o[1..5]);
                let of = rect(&o[5..9]);
                let how = if on != On::Paper && small(&c.local_to_device_as_3x3(), &to, &of) { SamplingOptions::new(FilterMode::Linear, MipmapMode::Linear) } else { linear() };
                // upright, it ends at whole pixels, so that pictures side by side show no seam. Turned it can't, and its edge is smoothed as a path's is
                let mut p = Paint::default();
                p.set_anti_alias(on != On::Paper && edges != Edges::Hard && !c.local_to_device_as_3x3().rect_stays_rect());
                within(clip, to, p.is_anti_alias(), &|| { c.draw_image_rect_with_sampling_options(im, Some((&of, SrcRectConstraint::Fast)), to, how, &p); });
            }
            14 => {
                let o = r.take(8)?;
                let layered = open.iter().any(|g| g.picture);
                glass(c, rect(o), o[4] as f32, o[5].max(0.0) as f32, o[6] as f32, color(o[7]), if on == On::Pixels && layered { On::Gpu } else { on }, clip);
            }
            15 => {
                let told = match r.n()? as i32 { 0 => Edges::Whole, 1 => Edges::Smooth, 2 => Edges::Hard, _ => return None };
                // whole pixels mean nothing in a box seen from the side (29)
                if on != On::Paper { edges = if told == Edges::Whole && c.local_to_device_as_3x3().has_perspective() { Edges::Smooth } else { told } }
            }
            16 => { let mut p = Paint::default(); p.set_blend_mode(BlendMode::Clear); let b = rect(r.take(4)?); within(clip, b, false, &|| { c.draw_rect(b, &p); }); }
            17 => {
                let o = r.take(12)?;
                let n = r.n()? as usize;
                let filters = r.take(n.checked_mul(2)?)?;
                let count = r.n()? as usize;
                layer(c, s, o, filters, r.take(count)?, on, clip)?;
            }
            _ => return None,
        }
    }
    *start = r.at;
    open.is_empty().then_some(())
}

/// A picture kept from one frame to the next, with what it was made for.
pub struct Layer { made: [f64; 7], image: Image }

/// Filters in their order, as one; k: how many of the units a sigma is given in make one of the canvas's.
fn filtered(filters: &[f64], k: f32) -> Option<ImageFilter> {
    filters.chunks_exact(2).fold(None, |f, w| {
        let v = w[1] as f32;
        let mut m = ColorMatrix::default();
        match w[0] as i32 {
            1 if v > 0.0 => image_filters::blur((v * k, v * k), TileMode::Decal, f, None),
            2 => { m.set_saturation(v.max(0.0)); image_filters::color_filter(color_filters::matrix(&m, None), f, None) }
            3 => match color_filters::blend(color(w[1]), BlendMode::SrcATop) { Some(t) => image_filters::color_filter(t, f, None), None => f },
            4 => { m.set_scale(1.0, 1.0, 1.0, Some(v.clamp(0.0, 1.0))); image_filters::color_filter(color_filters::matrix(&m, None), f, None) }
            _ => f,
        }
    })
}
/// Operation 17. One that is neither kept nor moved is a layer of the canvas itself. Any other is drawn upright on a surface of
/// its own, on the canvas's pixels, and that is laid through the matrix.
fn layer(c: &Canvas, s: &mut Held, o: &[f64], filters: &[f64], content: &[f64], on: On, clip: Option<Clip>) -> Option<()> {
    let mut inner = Reader { ops: content, at: 0 };
    let mut at = 0;
    let (id, b, t) = (o[0] as u32, rect(&o[2..6]), &o[6..12]);
    let moved = t != [1.0, 0.0, 0.0, 1.0, 0.0, 0.0];
    let matrix = Matrix::new_all(t[0] as f32, t[2] as f32, t[4] as f32, t[1] as f32, t[3] as f32, t[5] as f32, 0.0, 0.0, 1.0);
    let blurred: f32 = filters.chunks_exact(2).filter(|f| f[0] == 1.0).map(|f| 3.0 * f[1].max(0.0) as f32).sum();
    let Some(held) = cut(c, clip, matrix.map_rect(b.with_outset((blurred, blurred))).0, true) else { return Some(()) };
    if on == On::Paper || (id == 0 && !moved) {
        let mut p = Paint::default();
        p.set_image_filter(filtered(filters, 1.0));
        c.save();
        c.concat(&matrix);
        c.save_layer(&SaveLayerRec::default().bounds(&b).paint(&p));
        let read = play(c, s, &mut inner, if on == On::Pixels { On::Gpu } else { on }, clip.map(|_| Clip::all(c)), on.edges(), &mut at);
        c.restore();
        c.restore();
        mend(c, held);
        return read;
    }
    let m = c.local_to_device_as_3x3();
    let upright = m.skew_x() == 0.0 && m.skew_y() == 0.0;
    let long = |x: f64, y: f64| x.hypot(y).max(1e-3);
    let (sx, sy) = (long(m.scale_x() as f64, m.skew_y() as f64), long(m.skew_x() as f64, m.scale_y() as f64));
    // on the canvas's own pixels, so that what is not moved looks as it would without a layer
    let (left, top) = if upright {
        let on_pixel = |v: f64, k: f64, d: f64| ((v * k + d + 1e-3).floor() - d) / k;
        (on_pixel(o[2], sx, m.translate_x() as f64), on_pixel(o[3], sy, m.translate_y() as f64))
    } else { (o[2], o[3]) };
    // one that is not kept is drawn as large as it shows, so that its text is sharp; one that is kept may be on its way through sizes
    let larger = if id == 0 { long(t[0], t[1]).max(long(t[2], t[3])).clamp(1.0, 4.0) } else { 1.0 };
    let (wide, high) = ((o[2] + o[4] - left).max(0.0), (o[3] + o[5] - top).max(0.0));
    let fit = (8192.0 / (wide * sx).max(high * sy).max(1.0)).min(larger);
    let (kx, ky) = (sx * fit, sy * fit);
    let made = [o[1], left, top, wide, high, kx, ky];
    let kept = s.layers.as_ref()?.get(&id).filter(|l| id != 0 && l.made == made && l.image.is_texture_backed() == on_gpu(c)).map(|l| l.image.clone());
    let image = match kept {
        Some(image) => image,
        None => {
            let size = (((wide * kx).ceil() as i32).max(1), ((high * ky).ceil() as i32).max(1));
            let mut own = c.new_surface(&crate::info(size.0, size.1), None).or_else(|| surfaces::raster_n32_premul(size))?;
            let canvas = own.canvas();
            canvas.clear(Color::TRANSPARENT);
            canvas.scale((kx as f32, ky as f32));
            canvas.translate(point(-left, -top));
            play(canvas, s, &mut inner, on, clip.map(|_| Clip::all(canvas)), on.edges(), &mut at)?;
            let image = own.image_snapshot();
            if id != 0 { s.layers.as_mut()?.insert(id, Layer { made, image: image.clone() }); }
            image
        }
    };
    let mut p = Paint::default();
    p.set_anti_alias(true);
    p.set_image_filter(filtered(filters, kx as f32));
    c.save();
    c.concat(&matrix);
    c.translate(point(left, top));
    c.scale((1.0 / kx as f32, 1.0 / ky as f32));
    c.draw_image_with_sampling_options(&image, (0, 0), linear(), Some(&p));
    c.restore();
    mend(c, held);
    Some(())
}

/// Glass. On::Gpu here means: let Skia blur what is there at its full size, which on the processor takes 5 to 10 times as long.
fn glass(c: &Canvas, b: Rect, radius: f32, sigma: f32, saturation: f32, tint: Color, on: On, clip: Option<Clip>) {
    c.save();
    c.clip_rrect(RRect::new_rect_xy(b, radius, radius), ClipOp::Intersect, true);
    if let Some(clip) = clip { c.clip_region(&Region::from_rect(clip.shown), ClipOp::Intersect); }     // after its round corners, which are then whole
    let stronger = |f: Option<ImageFilter>| {
        if (saturation - 1.0).abs() < 1e-3 { return f }
        let mut m = ColorMatrix::default();
        m.set_saturation(saturation);
        image_filters::color_filter(color_filters::matrix(&m, None), f, None)
    };
    match on {
        On::Paper => {}
        On::Gpu => {
            if let Some(f) = stronger(image_filters::blur((sigma, sigma), TileMode::Mirror, None, None)) {
                c.save_layer(&SaveLayerRec::default().bounds(&b).backdrop(&f));
                c.restore();
            }
        }
        On::Pixels => { reduced(c, b, sigma, &stronger); }
    }
    c.draw_color(tint, None);
    c.restore();
}
/// The blur of what is under b, made at half or a quarter of the size where the blur is wide enough to hide it.
fn reduced(c: &Canvas, b: Rect, sigma: f32, stronger: &dyn Fn(Option<ImageFilter>) -> Option<ImageFilter>) -> Option<()> {
    let m = c.local_to_device_as_3x3();
    let all = c.peek_pixels()?;
    let wide = sigma * m.scale_x();
    let halvings = if wide >= 8.0 { 2 } else if wide >= 4.0 { 1 } else { 0 };
    let step = 1 << halvings;
    // as far as the blur reaches from what shows, on a grid that does not move with the clip, so that part of the glass
    // painted again is as it was
    let shown = IRect::intersect(&m.map_rect(b).0.round(), &c.device_clip_bounds()?)?;
    let reach = (3.0 * wide).ceil() as i32 + step;
    let down = |v: i32| v.max(0) / step * step;
    let up = |v: i32, most: i32| ((v + step - 1) / step * step).min(most);
    let from = IRect::new(down(shown.left - reach), down(shown.top - reach), up(shown.right + reach, all.width()), up(shown.bottom + reach, all.height()));
    let small = halved(&all.extract_subset(from)?, halvings)?;
    let mut p = Paint::default();
    let k = wide / step as f32;
    p.set_image_filter(stronger(image_filters::blur((k, k), TileMode::Mirror, None, None)));
    let mut blurred = surfaces::raster_n32_premul((small.width(), small.height()))?;
    blurred.canvas().draw_image(&small, (0, 0), Some(&p));
    c.save();
    c.reset_matrix();
    let to = Rect::from_xywh(from.left as f32, from.top as f32, (small.width() * step) as f32, (small.height() * step) as f32);
    c.draw_image_rect_with_sampling_options(blurred.image_snapshot(), None, to, linear(), &Paint::default());
    c.restore();
    Some(())
}
/// Pixels halved so many times, each pixel the mean of four.
fn halved(pm: &Pixmap, times: usize) -> Option<Image> {
    let mut im = images::raster_from_data(pm.info(), Data::new_copy(pm.bytes()?), pm.row_bytes())?;
    for _ in 0..times {
        let (w, h) = ((im.width() + 1) / 2, (im.height() + 1) / 2);
        let mut s = surfaces::raster_n32_premul((w, h))?;
        s.canvas().draw_image_rect_with_sampling_options(&im, None, Rect::from_iwh(im.width(), im.height()).with_scale(0.5), linear(), &Paint::default());
        im = s.image_snapshot();
    }
    Some(im)
}
trait Scaled { fn with_scale(self, k: f32) -> Rect; }
impl Scaled for Rect { fn with_scale(self, k: f32) -> Rect { Rect::new(self.left * k, self.top * k, self.right * k, self.bottom * k) } }
