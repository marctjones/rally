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
//!  15 edges      0 on whole pixels, 1 smoothed, 2 neither; a page has no pixels, so there it is always 1
//!  16 clear      x y w h                  makes it transparent
//!  17 layer      id version x y w h, a matrix a b c d e f, how many filters, 2 words each, then how many words its content takes, and
//!                those: drawn as one picture, all of it in the box, filtered, and moved by the matrix (x goes to ax + cy + e, y to
//!                bx + dy + f). With an id (rs_layer) the picture is kept, and its content drawn again only for another version
//!                or size; with 0 it is not. A filter is 1 blur sigma | 2 saturation | 3 tint, a colour | 4 opacity
//!  23 mask       1 by lightness or 0 by alpha, x y w h, how many words the mask takes, and those: what follows until 12, all of it in the
//!                box, is one picture that shows as much at each place as the mask is opaque there, or light and opaque
//!
//! A pen is how a line's ends and corners are and what it is broken into: cap (0 butt, 1 round, 2 square), join (0 miter, 1 round,
//! 2 bevel), the miter's limit, how far into the dashes it starts, and how many lengths, on and off in turn, follow: an even number, 0
//! for an unbroken line. Lengths are in units, as the width is.
//!
//! A paint is 0 colour | 1 x0 y0 x1 y1 stops | 2 x y radius stops; stops are how many, then a place (0 to 1) and a colour
//! for each. And 3 x0 y0 x1 y1 spread stops | 4 x y rx ry degrees fx fy spread stops: an oval, turned about its middle x y, whose colours
//! start at fx fy, a place in it as if it were a circle of radius 1 round 0 0 that is not turned. What is past the last stop is, by the
//! spread, 0 in its colour, 1 the stops again, 2 the stops there and back. A colour is 0xAARRGGBB.
use crate::{text::Mark, State};
use skia_safe::{
    canvas::{SaveLayerRec, SrcRectConstraint}, color_filters, image_filters, images, luma_color_filter, surfaces, BlendMode, BlurStyle, Canvas, ClipOp, Color,
    ColorMatrix, Data, FilterMode, IRect, Image, ImageFilter, MaskFilter, Matrix, IPoint, Paint, PaintCap, PaintJoin, PaintStyle, Path, PathBuilder, PathEffect, PathFillType, Pixmap, Point, RRect, Rect,
    Region, SamplingOptions, Shader, StrokeRec, TileMode, Contains, RoundOut,
};

/// What a list is drawn on. Blur differs: pixels in memory are blurred at a reduced size, and paper gets the tint alone.
#[derive(Clone, Copy, PartialEq)]
pub enum On { Pixels, #[cfg_attr(not(target_os = "macos"), allow(dead_code))] Gpu, Paper }

impl On { fn edges(self) -> Edges { if self == On::Paper { Edges::Smooth } else { Edges::Whole } } }

/// Whether the canvas draws on the GPU, which only macOS does
#[cfg(target_os = "macos")]
fn on_gpu(c: &Canvas) -> bool { c.recording_context().is_some() }
#[cfg(not(target_os = "macos"))]
fn on_gpu(_: &Canvas) -> bool { false }

/// -> 0, or 1 more than the word the list could not be read at
pub fn paint(c: &Canvas, s: &mut State, scale: f64, ops: &[f64], rects: &[f64], on: On) -> usize {
    let mut run = |clip: Option<&[f64]>| {
        let base = c.save();
        c.scale((scale as f32, scale as f32));
        let within = if on == On::Pixels { Some(narrowed(c, whole(c), clip.map(rect))) }
                     else { if let Some(d) = clip { c.clip_rect(rect(d), ClipOp::Intersect, false); } None };
        let mut r = Reader { ops, at: 0 };
        let mut start = 0;
        let whole = play(c, s, &mut r, on, within, on.edges(), &mut start).is_some();
        c.restore_to_count(base);
        if whole { 0 } else { start + 1 }
    };
    if rects.is_empty() { return run(None) }
    rects.chunks_exact(4).map(|d| run(Some(d))).max().unwrap_or(0)
}

pub fn rect(o: &[f64]) -> Rect { Rect::from_xywh(o[0] as f32, o[1] as f32, o[2].max(0.0) as f32, o[3].max(0.0) as f32) }
pub fn read_path(r: &mut Reader) -> Option<Path> {
    let (dx, dy) = (r.n()?, r.n()?);
    let n = r.n()? as usize;
    let mut w = Reader { ops: r.take(n)?, at: 0 };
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
fn linear() -> SamplingOptions { SamplingOptions::from(FilterMode::Linear) }

/// A paint of one colour, with smooth edges. On Windows and Linux Skia has a second, older way to draw on BGRA pixels, which rounds
/// a smooth edge's pixels one way in pairs and another in runs, so a part painted again would differ from the whole by a shade. A
/// paint with a shader is never drawn that way, so there the colour is one, too. The paint is opaque then: Skia puts its alpha on what
/// the shader gives, which has the colour's already.
fn solid(ink: Color) -> Paint {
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
        let at = match kind { 0 => return Some(solid(color(self.n()?))), 1 => self.take(4)?, 2 => self.take(3)?, 3 => self.take(5)?, 4 => self.take(8)?, _ => return None };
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
fn stroke_reach(p: &Paint) -> f32 {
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
// two of its corners, which get back what they held. The GPU and paper have the canvas's own clip, and None here.

/// All the canvas's pixels, which in a layer are the layer's.
fn whole(c: &Canvas) -> IRect { c.device_clip_bounds().unwrap_or_else(IRect::new_empty) }
/// The part of a clip that is in a rectangle too.
fn narrowed(c: &Canvas, clip: IRect, by: Option<Rect>) -> IRect {
    let Some(b) = by else { return clip };
    IRect::intersect(&clip, &c.local_to_device_as_3x3().map_rect(b).0.round()).unwrap_or_else(IRect::new_empty)
}
/// The pixels that something drawn in b may change.
fn reach(c: &Canvas, b: Rect) -> IRect { c.local_to_device_as_3x3().map_rect(b).0.with_outset((2.0, 2.0)).round_out() }

/// What to go back to after a clip was laid: the canvas's saves, and what the corners held.
struct Cut { saves: usize, corners: Vec<(IPoint, [u8; 4])> }
/// Lays the clip round something that is drawn in b. None when nothing of that is inside it.
fn cut(c: &Canvas, clip: Option<IRect>, b: Rect, smooth: bool) -> Option<Cut> {
    let mut cut = Cut { saves: c.save_count(), corners: Vec::new() };
    let Some(clip) = clip else { return Some(cut) };
    let all = whole(c);
    let b = IRect::intersect(&reach(c, b), &all)?;
    IRect::intersect(&clip, &b)?;
    if clip.contains(b) { return Some(cut) }
    let mut shown = Region::from_rect(clip);
    if smooth {
        for p in [IPoint::new(all.left, all.top), IPoint::new(all.right - 1, all.bottom - 1)] {
            if clip.contains(p) { continue }
            if let Some(held) = pixel(c, p, None) {
                cut.corners.push((p, held));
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
    for (p, held) in cut.corners { pixel(c, p, Some(held)); }
}
/// What a pixel of the canvas, or of the layer being drawn, holds; and then it holds `new`.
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
struct Open<'a> { edges: Edges, clip: Option<IRect>, cut: Cut, picture: bool, mask: Option<Mask<'a>> }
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
    fn draw(&self, c: &Canvas, s: &mut State, mut p: Paint, on: On, clip: Option<IRect>, edges: Edges) -> Option<()> {
        if self.light { p.set_color_filter(luma_color_filter::new()); }
        c.save_layer(&SaveLayerRec::default().bounds(&self.layer(on)).paint(&p));
        if on == On::Paper { c.clip_rect(self.b, ClipOp::Intersect, true); }
        let read = play(c, s, &mut Reader { ops: self.ops, at: 0 }, on, clip, edges, &mut 0);
        c.restore();
        read
    }
    /// A picture of it, k pixels to a unit from the box's top left on, whose alpha is how much shows. None: it could not be read or made
    pub fn picture(&self, s: &mut State, k: f32) -> Option<Image> {
        let side = |v: f32| ((v * k).ceil() as i32).max(1);
        let mut own = surfaces::raster_n32_premul((side(self.b.width()), side(self.b.height())))?;
        let c = own.canvas();
        c.clear(Color::TRANSPARENT).scale((k, k)).translate((-self.b.left, -self.b.top));
        self.draw(c, s, Paint::default(), On::Paper, None, Edges::Smooth)?;
        Some(own.image_snapshot())
    }
    /// Leaves of the layer it is drawn on what it shows.
    fn lay(&self, c: &Canvas, s: &mut State, on: On, clip: Option<IRect>, edges: Edges) -> Option<()> {
        let mut p = Paint::default();
        p.set_blend_mode(BlendMode::DstIn);
        // a PDF of Skia's masks by alpha alone; it would make a picture itself, of 72 dots to the inch
        if on == On::Paper && self.light {
            let k = dots(size_of(&c.local_to_device_as_3x3()), self.b);
            let im = self.picture(s, k)?;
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
fn play(c: &Canvas, s: &mut State, r: &mut Reader, on: On, mut clip: Option<IRect>, mut edges: Edges, start: &mut usize) -> Option<()> {
    let mut open: Vec<Open> = Vec::new();
    // draws in a box, inside the clip
    let within = |clip: Option<IRect>, b: Rect, smooth: bool, draw: &dyn Fn()| if let Some(held) = cut(c, clip, b, smooth) { draw(); mend(c, held); };
    while r.at < r.ops.len() {
        *start = r.at;
        match r.n()? as i32 {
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
                open.push(Open { edges, clip, cut: Cut { saves: c.save_count(), corners: Vec::new() }, picture: false, mask: None });
                c.save();
                let path = read_path(r)?;
                c.clip_path(&path, ClipOp::Intersect, true);
                if let Some(all) = clip { clip = Some(narrowed(c, all, Some(*path.bounds()))); }
            }
            20 => {
                open.push(Open { edges, clip, cut: Cut { saves: c.save_count(), corners: Vec::new() }, picture: false, mask: None });
                c.save();
                let o = r.take(5)?;
                c.translate(point(o[0], o[1]));
                c.rotate(o[2] as f32, None);
                c.scale((o[3] as f32, o[4] as f32));
                c.translate(point(-o[0], -o[1]));
            }
            7 => {
                let o = r.take(5)?;
                let t = s.texts.get_mut(&(o[0] as u32))?;
                let only = if o[1] < 0.0 { None } else { Some(o[1] as usize) };
                let (x, y) = match only { None => (o[2], o[3]), Some(l) => { let (left, base) = t.origin(l)?; (o[2] - left, o[3] - base) } };
                let mut p = Paint::default();
                p.set_anti_alias(true);
                for piece in t.pieces().iter().filter(|p| only.is_none_or(|l| p.line == l)) {
                    p.set_color(piece.ink.map(Color::new).unwrap_or(color(o[4])));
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
                open.push(Open { edges, clip, cut: Cut { saves: c.save_count(), corners: Vec::new() }, picture: false, mask: None });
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
            11 => {
                let a = r.f()?; let b = rect(r.take(4)?);
                // where none of it shows, what is in it is read and passed over
                let held = cut(c, clip, b, true);
                let shows = held.is_some();
                open.push(Open { edges, clip, cut: held.unwrap_or(Cut { saves: c.save_count(), corners: Vec::new() }), picture: true, mask: None });
                if shows { c.save_layer_alpha_f(b, a.clamp(0.0, 1.0)); }
                clip = clip.map(|all| if shows { narrowed(c, all, Some(b)) } else { IRect::new_empty() });
            }
            23 => {
                let m = Mask::read(r)?;
                let held = cut(c, clip, m.b, true);
                let shows = held.is_some();
                open.push(Open { edges, clip, cut: held.unwrap_or(Cut { saves: c.save_count(), corners: Vec::new() }), picture: true, mask: shows.then_some(m) });
                if shows { c.save_layer(&SaveLayerRec::default().bounds(&m.layer(on))); }
                if shows && on == On::Paper { c.save(); c.clip_rect(m.b, ClipOp::Intersect, true); }
                clip = clip.map(|all| if shows { narrowed(c, all, Some(m.b)) } else { IRect::new_empty() });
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
                within(clip, to, false, &|| { c.draw_image_rect_with_sampling_options(im, Some((&rect(&o[5..9]), SrcRectConstraint::Fast)), to, linear(), &Paint::default()); });
            }
            14 => {
                let o = r.take(8)?;
                let layered = open.iter().any(|g| g.picture);
                glass(c, rect(o), o[4] as f32, o[5].max(0.0) as f32, o[6] as f32, color(o[7]), if on == On::Pixels && layered { On::Gpu } else { on }, clip);
            }
            15 => {
                let told = match r.n()? as i32 { 0 => Edges::Whole, 1 => Edges::Smooth, 2 => Edges::Hard, _ => return None };
                if on != On::Paper { edges = told }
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
fn layer(c: &Canvas, s: &mut State, o: &[f64], filters: &[f64], content: &[f64], on: On, clip: Option<IRect>) -> Option<()> {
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
        let read = play(c, s, &mut inner, if on == On::Pixels { On::Gpu } else { on }, clip.map(|_| whole(c)), on.edges(), &mut at);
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
    let kept = s.layers.get(&id).filter(|l| id != 0 && l.made == made && l.image.is_texture_backed() == on_gpu(c)).map(|l| l.image.clone());
    let image = match kept {
        Some(image) => image,
        None => {
            let size = (((wide * kx).ceil() as i32).max(1), ((high * ky).ceil() as i32).max(1));
            let mut own = c.new_surface(&crate::info(size.0, size.1), None).or_else(|| surfaces::raster_n32_premul(size))?;
            let canvas = own.canvas();
            canvas.clear(Color::TRANSPARENT);
            canvas.scale((kx as f32, ky as f32));
            canvas.translate(point(-left, -top));
            play(canvas, s, &mut inner, on, clip.map(|_| whole(canvas)), on.edges(), &mut at)?;
            let image = own.image_snapshot();
            if id != 0 { s.layers.insert(id, Layer { made, image: image.clone() }); }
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
fn glass(c: &Canvas, b: Rect, radius: f32, sigma: f32, saturation: f32, tint: Color, on: On, clip: Option<IRect>) {
    c.save();
    c.clip_rrect(RRect::new_rect_xy(b, radius, radius), ClipOp::Intersect, true);
    if let Some(clip) = clip { c.clip_region(&Region::from_rect(clip), ClipOp::Intersect); }     // after its round corners, which are then whole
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
