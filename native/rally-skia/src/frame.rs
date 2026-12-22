//! Drawing a display list: one buffer of f64 words, each operation its number and then its fields.
//!
//!   1 fill       paint x y w h             2 fill rounded   paint x y w h radius
//!   3 line       paint width x0 y0 x1 y1   4 outline        paint width x y w h
//!   5 rounded outline  paint width x y w h radius
//!   6 path       paint dx dy, the count of words that follow, then 0 x y | 1 x y | 2 x1 y1 x2 y2 x y | 3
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
//!
//! A paint is 0 colour | 1 x0 y0 x1 y1 stops | 2 x y radius stops; stops are how many, then a place (0 to 1) and a colour
//! for each. A colour is 0xAARRGGBB.
use crate::{text::Mark, State};
use skia_safe::{
    canvas::{SaveLayerRec, SrcRectConstraint}, color_filters, image_filters, images, surfaces, BlendMode, BlurStyle, Canvas, ClipOp, Color,
    ColorMatrix, Data, FilterMode, IRect, Image, ImageFilter, MaskFilter, Matrix, Paint, PaintStyle, PathBuilder, PathFillType, Pixmap, Point, RRect, Rect,
    SamplingOptions, Shader, TileMode,
};

/// What a list is drawn on. Blur differs: pixels in memory are blurred at a reduced size, and paper gets the tint alone.
#[derive(Clone, Copy, PartialEq)]
pub enum On { Pixels, #[cfg_attr(not(target_os = "macos"), allow(dead_code))] Gpu, Paper }

/// -> 0, or 1 more than the word the list could not be read at
pub fn paint(c: &Canvas, s: &mut State, scale: f64, ops: &[f64], rects: &[f64], on: On) -> usize {
    let mut run = |clip: Option<&[f64]>| {
        let base = c.save();
        c.scale((scale as f32, scale as f32));
        if let Some(d) = clip { c.clip_rect(rect(d), ClipOp::Intersect, false); }
        let mut r = Reader { ops, at: 0 };
        let mut start = 0;
        let whole = play(c, s, &mut r, on, &mut start).is_some();
        c.restore_to_count(base);
        if whole { 0 } else { start + 1 }
    };
    if rects.is_empty() { return run(None) }
    rects.chunks_exact(4).map(|d| run(Some(d))).max().unwrap_or(0)
}

fn rect(o: &[f64]) -> Rect { Rect::from_xywh(o[0] as f32, o[1] as f32, o[2].max(0.0) as f32, o[3].max(0.0) as f32) }
fn color(v: f64) -> Color { Color::new(v as u32) }
fn point(x: f64, y: f64) -> Point { Point::new(x as f32, y as f32) }
fn linear() -> SamplingOptions { SamplingOptions::from(FilterMode::Linear) }

/// Reads words; None past the end.
struct Reader<'a> { ops: &'a [f64], at: usize }
impl<'a> Reader<'a> {
    fn n(&mut self) -> Option<f64> { let v = *self.ops.get(self.at)?; self.at += 1; Some(v) }
    fn f(&mut self) -> Option<f32> { self.n().map(|v| v as f32) }
    fn take(&mut self, n: usize) -> Option<&'a [f64]> { let r = self.ops.get(self.at..self.at.checked_add(n)?)?; self.at += n; Some(r) }
    fn paint(&mut self) -> Option<Paint> {
        let mut p = Paint::default();
        p.set_anti_alias(true);
        let kind = self.n()? as i32;
        let at = match kind { 0 => { p.set_color(color(self.n()?)); return Some(p) } 1 => self.take(4)?, 2 => self.take(3)?, _ => return None };
        let n = self.n()? as usize;
        let stops = self.take(n.checked_mul(2)?)?;
        let (ps, cs): (Vec<f32>, Vec<Color>) = stops.chunks_exact(2).map(|s| (s[0] as f32, color(s[1]))).unzip();
        #[allow(deprecated)]
        let sh = if kind == 1 { Shader::linear_gradient((point(at[0], at[1]), point(at[2], at[3])), cs.as_slice(), ps.as_slice(), TileMode::Clamp, None, None) }
                 else { Shader::radial_gradient(point(at[0], at[1]), at[2] as f32, cs.as_slice(), ps.as_slice(), TileMode::Clamp, None, None) };
        match sh { Some(sh) => { p.set_shader(sh); } None => { p.set_color(*cs.last()?); } }   // a gradient of no length
        Some(p)
    }
    fn stroke(&mut self) -> Option<Paint> { let mut p = self.paint()?; p.set_style(PaintStyle::Stroke); p.set_stroke_width(self.f()?); Some(p) }
}

#[derive(Clone, Copy, PartialEq)]
enum Edges { Whole, Smooth, Hard }

/// Where outlines go when edges are on whole pixels: a line an odd number of pixels wide runs through their middles, so
/// that it fills them; an even one runs between them. A box's far edges are a pixel nearer, as racket/draw has them.
struct Snap { sx: f64, sy: f64, tx: f64, ty: f64, dx: f64, dy: f64 }
impl Snap {
    fn new(c: &Canvas, width: f32) -> Snap {
        let m = c.local_to_device_as_3x3();
        let (sx, sy) = (m.scale_x() as f64, m.scale_y() as f64);
        let half = |s: f64| ((s * width as f64 + 1e-3).floor() as i64).max(1) % 2;
        Snap { sx, sy, tx: m.translate_x() as f64, ty: m.translate_y() as f64, dx: half(sx) as f64 / 2.0, dy: half(sy) as f64 / 2.0 }
    }
    fn x(&self, v: f64) -> f64 { ((v * self.sx + self.tx + 1e-3).floor() + self.dx - self.tx) / self.sx }
    fn y(&self, v: f64) -> f64 { ((v * self.sy + self.ty + 1e-3).floor() + self.dy - self.ty) / self.sy }
    fn rect(&self, o: &[f64]) -> Rect {
        let far = |v: f64, by: f64, s: f64| v + (by - 1.0 / s).max(0.0);
        Rect::new(self.x(o[0]) as f32, self.y(o[1]) as f32, self.x(far(o[0], o[2], self.sx)) as f32, self.y(far(o[1], o[3], self.sy)) as f32)
    }
}

/// None when the list cannot be read; `start` is then the operation that was wrong.
fn play(c: &Canvas, s: &mut State, r: &mut Reader, on: On, start: &mut usize) -> Option<()> {
    let mut edges = if on == On::Paper { Edges::Smooth } else { Edges::Whole };
    let mut open: Vec<(Edges, bool)> = Vec::new();     // the edges to go back to, and whether it is a picture of its own
    while r.at < r.ops.len() {
        *start = r.at;
        match r.n()? as i32 {
            1 => { let mut p = r.paint()?; p.set_anti_alias(edges == Edges::Smooth); c.draw_rect(rect(r.take(4)?), &p); }
            2 => { let mut p = r.paint()?; let b = rect(r.take(4)?); let q = r.f()?; p.set_anti_alias(edges != Edges::Hard); c.draw_round_rect(b, q, q, &p); }
            3 => {
                let mut p = r.stroke()?; let o = r.take(4)?;
                p.set_anti_alias(edges != Edges::Hard);
                if edges == Edges::Smooth { c.draw_line(point(o[0], o[1]), point(o[2], o[3]), &p); }
                else { let n = Snap::new(c, p.stroke_width()); c.draw_line(point(n.x(o[0]), n.y(o[1])), point(n.x(o[2]), n.y(o[3])), &p); }
            }
            op @ (4 | 5) => {
                let mut p = r.stroke()?; let o = r.take(4)?; let q = if op == 5 { r.f()? } else { 0.0 };
                p.set_anti_alias(edges != Edges::Hard);
                let b = if edges == Edges::Smooth { rect(o) } else { Snap::new(c, p.stroke_width()).rect(o) };
                if q > 0.0 { c.draw_round_rect(b, q, q, &p); } else { c.draw_rect(b, &p); }
            }
            6 => {
                let mut p = r.paint()?; let (dx, dy) = (r.n()?, r.n()?);
                p.set_anti_alias(edges != Edges::Hard);
                let n = r.n()? as usize;
                let mut w = Reader { ops: r.take(n)?, at: 0 };
                let mut b = PathBuilder::new_with_fill_type(PathFillType::Winding);
                while w.at < n {
                    match w.n()? as i32 {
                        0 => { let o = w.take(2)?; b.move_to(point(o[0] + dx, o[1] + dy)); }
                        1 => { let o = w.take(2)?; b.line_to(point(o[0] + dx, o[1] + dy)); }
                        2 => { let o = w.take(6)?; b.cubic_to(point(o[0] + dx, o[1] + dy), point(o[2] + dx, o[3] + dy), point(o[4] + dx, o[5] + dy)); }
                        3 => { b.close(); }
                        _ => return None,
                    }
                }
                c.draw_path(&b.detach(), &p);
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
                    match &piece.mark { Mark::Glyphs(b) => { c.draw_text_blob(b, point(x, y), &p); } Mark::Bar(b) => { c.draw_rect(b.with_offset(point(x, y)), &p); } }
                }
            }
            8 => {
                let o = r.take(10)?;
                let mut p = Paint::default();
                p.set_anti_alias(true);
                p.set_color(color(o[0]));
                if o[3] > 0.0 { p.set_mask_filter(MaskFilter::blur(BlurStyle::Normal, o[3] as f32 / 2.0, None)); }
                let b = rect(&o[5..9]).with_offset(point(o[1], o[2])).with_outset((o[4] as f32, o[4] as f32));
                let q = if o[9] > 0.0 { (o[9] + o[4]).max(0.0) as f32 } else { 0.0 };
                c.draw_round_rect(b, q, q, &p);
            }
            9 => { let b = rect(r.take(4)?); open.push((edges, false)); c.save(); c.clip_rect(b, ClipOp::Intersect, false); }
            10 => { let o = r.take(2)?; open.push((edges, false)); c.save(); c.translate(point(o[0], o[1])); }
            11 => { let a = r.f()?; let b = rect(r.take(4)?); open.push((edges, true)); c.save_layer_alpha_f(b, a.clamp(0.0, 1.0)); }
            12 => { edges = open.pop()?.0; c.restore(); }
            13 => {
                let o = r.take(9)?;
                let im = s.images.get(&(o[0] as u32))?;
                c.draw_image_rect_with_sampling_options(im, Some((&rect(&o[5..9]), SrcRectConstraint::Fast)), rect(&o[1..5]), linear(), &Paint::default());
            }
            14 => {
                let o = r.take(8)?;
                let layered = open.iter().any(|g| g.1);
                glass(c, rect(o), o[4] as f32, o[5].max(0.0) as f32, o[6] as f32, color(o[7]), if on == On::Pixels && layered { On::Gpu } else { on });
            }
            15 => {
                let told = match r.n()? as i32 { 0 => Edges::Whole, 1 => Edges::Smooth, 2 => Edges::Hard, _ => return None };
                if on != On::Paper { edges = told }
            }
            16 => { let mut p = Paint::default(); p.set_blend_mode(BlendMode::Clear); c.draw_rect(rect(r.take(4)?), &p); }
            17 => {
                let o = r.take(12)?;
                let n = r.n()? as usize;
                let filters = r.take(n.checked_mul(2)?)?;
                let count = r.n()? as usize;
                layer(c, s, o, filters, r.take(count)?, on)?;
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
fn layer(c: &Canvas, s: &mut State, o: &[f64], filters: &[f64], content: &[f64], on: On) -> Option<()> {
    let mut inner = Reader { ops: content, at: 0 };
    let mut at = 0;
    let (id, b, t) = (o[0] as u32, rect(&o[2..6]), &o[6..12]);
    let moved = t != [1.0, 0.0, 0.0, 1.0, 0.0, 0.0];
    let matrix = Matrix::new_all(t[0] as f32, t[2] as f32, t[4] as f32, t[1] as f32, t[3] as f32, t[5] as f32, 0.0, 0.0, 1.0);
    if on == On::Paper || (id == 0 && !moved) {
        let mut p = Paint::default();
        p.set_image_filter(filtered(filters, 1.0));
        c.save();
        c.concat(&matrix);
        c.save_layer(&SaveLayerRec::default().bounds(&b).paint(&p));
        let read = play(c, s, &mut inner, if on == On::Pixels { On::Gpu } else { on }, &mut at);
        c.restore();
        c.restore();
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
    let kept = s.layers.get(&id).filter(|l| id != 0 && l.made == made && l.image.is_texture_backed() == c.recording_context().is_some()).map(|l| l.image.clone());
    let image = match kept {
        Some(image) => image,
        None => {
            let size = (((wide * kx).ceil() as i32).max(1), ((high * ky).ceil() as i32).max(1));
            let mut own = c.new_surface(&crate::info(size.0, size.1), None).or_else(|| surfaces::raster_n32_premul(size))?;
            let canvas = own.canvas();
            canvas.clear(Color::TRANSPARENT);
            canvas.scale((kx as f32, ky as f32));
            canvas.translate(point(-left, -top));
            play(canvas, s, &mut inner, on, &mut at)?;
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
    Some(())
}

/// Glass. On::Gpu here means: let Skia blur what is there at its full size, which on the processor takes 5 to 10 times as long.
fn glass(c: &Canvas, b: Rect, radius: f32, sigma: f32, saturation: f32, tint: Color, on: On) {
    c.save();
    c.clip_rrect(RRect::new_rect_xy(b, radius, radius), ClipOp::Intersect, true);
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
