//! What paths say of themselves, and the drawing of many points, of triangles, and of a box seen from the side (frame.rs, operations 27 to 30).
use crate::frame::{color, dots, linear, point, read_steps, size_of, solid, On, Reader};
use skia_safe::{
    canvas::PointMode, surfaces, vertices::VertexMode, BlendMode, Canvas, Color, Image, Matrix, Paint, PaintCap, PaintStyle, Path, PathFillType, PathMeasure, PathOp, PathVerb,
    Point, RSXform, Rect, Vertices,
};

/// How the colours of operation 30 meet those under them, by their numbers. A PDF has all of these too
pub const MODES: [BlendMode; 15] = [
    BlendMode::Multiply, BlendMode::Screen, BlendMode::Overlay, BlendMode::Darken, BlendMode::Lighten, BlendMode::ColorDodge, BlendMode::ColorBurn, BlendMode::HardLight,
    BlendMode::SoftLight, BlendMode::Difference, BlendMode::Exclusion, BlendMode::Hue, BlendMode::Saturation, BlendMode::Color, BlendMode::Luminosity,
];

// ---- paths -------------------------------------------------------------------------------------------------------------

/// As rs_path_join says
pub fn joined(a: &[f64], b: &[f64], how: i32) -> Result<Vec<f64>, String> {
    let read = |w| read_steps(w, 0.0, 0.0).ok_or("no path");
    let how = match how { 0 => PathOp::Union, 1 => PathOp::Intersect, 2 => PathOp::Difference, _ => return Err("no such way to join paths".into()) };
    Ok(steps(&read(a)?.op(&read(b)?, how).ok_or("Skia could not join these paths")?))
}
/// A path's steps, as read_steps reads them
fn steps(path: &Path) -> Vec<f64> {
    let mut out = if path.fill_type() == PathFillType::EvenOdd { vec![4.0] } else { vec![] };
    let mut say = |verb: f64, ps: &[Point]| { out.push(verb); out.extend(ps.iter().flat_map(|p| [p.x as f64, p.y as f64])); };
    // a curve towards one point, as one towards two
    let raised = |a: Point, b: Point, c: Point| [a + (b - a) * (2.0 / 3.0), c + (b - c) * (2.0 / 3.0), c];
    for piece in path.iter() {
        let ps = piece.points();
        match piece.verb() {
            PathVerb::Move => say(0.0, &ps[..1]),
            PathVerb::Line => say(1.0, &ps[1..2]),
            PathVerb::Quad => say(2.0, &raised(ps[0], ps[1], ps[2])),
            PathVerb::Cubic => say(2.0, &ps[1..4]),
            // a path here has none to begin with
            PathVerb::Conic => {
                let mut q = [Point::default(); 9];
                if Path::convert_conic_to_quads(ps[0], ps[1], ps[2], piece.conic_weight(), &mut q, 2).is_some() { for i in (0..8).step_by(2) { say(2.0, &raised(q[i], q[i + 1], q[i + 2])); } }
                else { say(1.0, &ps[2..3]) }
            }
            PathVerb::Close => say(3.0, &[]),
        }
    }
    out
}
/// How long a path is, all its parts one after the other, and the place `far` along it and the way it goes there
pub fn along(a: &[f64], far: f64) -> Result<(f64, [f64; 4]), String> {
    let mut m = PathMeasure::new(&read_steps(a, 0.0, 0.0).ok_or("no path")?, false, None);
    let (mut long, mut at) = (0.0, [0.0; 4]);
    loop {
        let part = m.length() as f64;
        if part > 0.0 && (long == 0.0 || far > long) {
            if let Some((p, way)) = m.pos_tan((far - long).clamp(0.0, part) as f32) { at = [p.x as f64, p.y as f64, way.x as f64, way.y as f64]; }
        }
        long += part;
        if !m.next_contour() { return Ok((long, at)) }
    }
}

// ---- points ------------------------------------------------------------------------------------------------------------

/// The box round places
pub fn around(at: &[Point]) -> Rect {
    let Some(first) = at.first() else { return Rect::new_empty() };
    at.iter().fold(Rect::new(first.x, first.y, first.x, first.y), |b, p| Rect::new(b.left.min(p.x), b.top.min(p.y), b.right.max(p.x), b.bottom.max(p.y)))
}
/// The largest dot that is drawn as copies of small pictures, in pixels
const COPIED: f32 = 64.0;
/// Pixels in memory get a dot at the nearest of so many places in a pixel, across and down
const PLACES: usize = 4;
/// Dots of a size round places. whole: on whole pixels, without smooth edges
pub fn points(c: &Canvas, at: &[Point], square: bool, size: f32, ink: Color, whole: bool, on: On) {
    let mut p = solid(ink);
    let m = c.local_to_device_as_3x3();
    if whole || on == On::Paper {
        p.set_anti_alias(!whole);
        p.set_style(PaintStyle::Stroke).set_stroke_width(size).set_stroke_cap(if square { PaintCap::Square } else { PaintCap::Round });
        c.draw_points(PointMode::Points, at, &p);
        return
    }
    let half = size / 2.0;
    let dot = |c: &Canvas, q: Point| { if square { c.draw_rect(Rect::new(q.x - half, q.y - half, q.x + half, q.y + half), &p); } else { c.draw_circle(q, half, &p); } };
    let one_by_one = || for q in at { dot(c, *q); };
    if at.len() < 32 || m.has_perspective() { return one_by_one() }
    // the dot at 0 0 as the canvas has it, but for where the canvas is
    let mut lies = m;
    lies.set_translate_x(0.0).set_translate_y(0.0);
    let b = lies.map_rect(Rect::new(-half, -half, half, half)).0;
    let side = b.width().max(b.height());
    if !(side > 0.0 && side <= COPIED) { return one_by_one() }
    let wide = side.ceil() as i32 + 4;       // an empty pixel round it at the least, for the edges between pixels
    let picture = |x: f32, y: f32| {
        let mut s = surfaces::raster_n32_premul((wide, wide))?;
        s.canvas().translate((x, y)).concat(&lies);
        dot(s.canvas(), Point::default());
        Some(s.image_snapshot())
    };
    if on == On::Gpu {
        let (middle, k) = (wide as f32 / 2.0, m.scale_x().hypot(m.skew_y()));
        // one picture for all, that a GPU draws in one go: only for a dot that it can put back as it was
        let even = (m.scale_x() - m.scale_y()).abs() < 1e-4 * k && (m.skew_x() + m.skew_y()).abs() < 1e-4 * k;
        let Some(im) = (if even { picture(middle, middle) } else { None }) else { return one_by_one() };
        let forms: Vec<RSXform> = at.iter().map(|q| { let q = m.map_point(*q); RSXform::new(1.0, 0.0, (q.x - middle, q.y - middle)) }).collect();
        let parts = vec![Rect::from_wh(wide as f32, wide as f32); at.len()];
        c.save();
        c.reset_matrix();
        c.draw_atlas(&im, &forms, &parts, None, BlendMode::SrcOver, linear(), None, None);
        c.restore();
        return
    }
    // a picture on whole pixels is laid down several times faster than one between them, so there is one for each place in a pixel
    let middle = (wide / 2) as f32;
    let mut made: [Option<Image>; PLACES * PLACES] = Default::default();
    c.save();
    c.reset_matrix();
    for q in at {
        let q = m.map_point(*q);
        if !q.is_finite() { continue }
        let (x, y) = (q.x.floor(), q.y.floor());
        let place = |v: f32| ((v * PLACES as f32) as usize).min(PLACES - 1);
        let (i, j) = (place(q.x - x), place(q.y - y));
        let im = &mut made[i + PLACES * j];
        let mid = |i: usize| middle + (i as f32 + 0.5) / PLACES as f32;
        if im.is_none() { *im = picture(mid(i), mid(j)); }
        if let Some(im) = im { c.draw_image(&*im, (x - middle, y - middle), None); }
    }
    c.restore();
}

// ---- triangles ---------------------------------------------------------------------------------------------------------

pub struct Triangles { pub b: Rect, made: Vertices }
impl Triangles {
    /// Operation 28, after its number
    pub fn read(r: &mut Reader) -> Option<Triangles> {
        let n = r.n()? as usize;
        let at: Vec<Point> = r.take(n.checked_mul(2)?)?.chunks_exact(2).map(|p| point(p[0], p[1])).collect();
        let inks: Vec<Color> = r.take(n)?.iter().map(|v| color(*v)).collect();
        let m = r.n()? as usize;
        let order = r.take(m)?;
        if order.iter().any(|i| *i < 0.0 || *i as usize >= n) { return None }
        let make = |at: &[Point], inks: &[Color], order: Option<&[u16]>| Vertices::new_copy(VertexMode::Triangles, at, at, inks, order);
        let made = if order.is_empty() { make(&at, &inks, None) }
            // Skia numbers places in 16 bits
            else if n <= 1 << 16 { make(&at, &inks, Some(&order.iter().map(|i| *i as u16).collect::<Vec<_>>())) }
            else {
                let (at, inks): (Vec<Point>, Vec<Color>) = order.iter().map(|i| (at[*i as usize], inks[*i as usize])).unzip();
                make(&at, &inks, None)
            };
        Some(Triangles { b: around(&at), made })
    }
    pub fn draw(&self, c: &Canvas, paper: bool) {
        let b = self.b;
        if b.is_empty() || !b.is_finite() { return }
        // Skia leaves these out of a PDF, without a word, so that gets a picture of them
        if paper {
            let k = dots(size_of(&c.local_to_device_as_3x3()), b);
            let (w, h) = ((b.width() * k).ceil().max(1.0), (b.height() * k).ceil().max(1.0));
            let Some(mut on) = surfaces::raster_n32_premul((w as i32, h as i32)) else { return };
            on.canvas().scale((k, k)).translate((-b.left, -b.top)).draw_vertices(&self.made, BlendMode::Dst, &Paint::default());
            c.draw_image_rect_with_sampling_options(on.image_snapshot(), None, Rect::from_xywh(b.left, b.top, w / k, h / k), linear(), &Paint::default());
        } else { c.draw_vertices(&self.made, BlendMode::Dst, &Paint::default()); }
    }
}

// ---- a box seen from the side ------------------------------------------------------------------------------------------

/// What takes a box's corners to four places, from the top left on with the clock. None where nothing does
pub fn seen(b: &Rect, to: &[f64]) -> Option<Matrix> {
    let to: Vec<Point> = to.chunks_exact(2).map(|p| point(p[0], p[1])).collect();
    let m = Matrix::from_poly_to_poly(&b.to_quad(None), &to)?;
    m.invert().filter(|_| m.is_finite()).map(|_| m)
}
