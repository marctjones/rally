//! TRIAL. Skia behind a dozen C functions, for Rally's renderer (docs of the interface: the README beside this).
//! Everything runs on the thread that called it first; state is per thread. A frame is one buffer of f64 words.
use skia_safe::{
    canvas::{SaveLayerRec, SrcRectConstraint}, font_style, image_filters, images, surfaces, textlayout::*, AlphaType, BlurStyle,
    Canvas, ClipOp, Color, ColorType, Data, FontMgr, FontStyle, Image, ImageInfo, MaskFilter, Paint, PaintStyle,
    PathBuilder, PathFillType, Point, RRect, Rect, SamplingOptions, Shader, TextBlob, TextBlobBuilder, TileMode,
};
use std::{cell::RefCell, collections::HashMap, ffi::c_int, slice};

#[cfg(feature = "metal")]
mod gpu;

struct Run { line: usize, blob: TextBlob }
struct Shaped { para: Paragraph, runs: Option<Vec<Run>>, baselines: Vec<(f32, f32)> }

struct State {
    fonts: FontCollection,
    provider: TypefaceFontProvider,
    paras: HashMap<u32, Shaped>,
    images: HashMap<u32, Image>,
    next: u32,
}
impl State {
    fn new() -> State {
        let mut fonts = FontCollection::new();
        fonts.set_default_font_manager(FontMgr::new(), None);
        let provider = TypefaceFontProvider::new();
        fonts.set_asset_font_manager(Some(provider.clone().into()));
        State { fonts, provider, paras: HashMap::new(), images: HashMap::new(), next: 1 }
    }
    fn id(&mut self) -> u32 { let i = self.next; self.next += 1; i }
}
thread_local! { static STATE: RefCell<State> = RefCell::new(State::new()); }
fn with<R>(f: impl FnOnce(&mut State) -> R) -> R { STATE.with(|s| f(&mut s.borrow_mut())) }
unsafe fn text<'a>(p: *const u8, n: usize) -> std::borrow::Cow<'a, str> { String::from_utf8_lossy(slice::from_raw_parts(p, n)) }

/// A font file's bytes, usable from now on under the family name. 1 when it was read.
#[no_mangle]
pub unsafe extern "C" fn rs_font(bytes: *const u8, len: usize, family: *const u8, family_len: usize) -> c_int {
    with(|s| match FontMgr::new().new_from_data(Data::new_copy(slice::from_raw_parts(bytes, len)), None) {
        Some(tf) => { let name = text(family, family_len); s.provider.register_typeface(tf, Some(name.as_ref())); s.fonts.clear_caches(); 1 }
        None => 0,
    })
}

/// Shapes a paragraph. runs: for each run 4 words: bytes of text, size, weight, bytes of its family (in `families`, one
/// after another). width < 0: no wrapping. direction: 0 ltr, 1 rtl. out: words, first the count of lines, then for each
/// line: from, to (characters), x, top, width, height, baseline. -> an id, or 0.
#[no_mangle]
pub unsafe extern "C" fn rs_shape(
    bytes: *const u8, len: usize, runs: *const f64, nruns: usize, families: *const u8, families_len: usize,
    width: f64, direction: c_int, out: *mut f64, out_lines: usize,
) -> u32 {
    let all = text(bytes, len);
    let fams = text(families, families_len);
    with(|s| {
        let mut ps = ParagraphStyle::new();
        ps.set_apply_rounding_hack(false);
        ps.set_text_direction(if direction == 1 { TextDirection::RTL } else { TextDirection::LTR });
        let mut b = ParagraphBuilder::new(&ps, s.fonts.clone());
        let (mut at, mut fat) = (0usize, 0usize);
        for r in slice::from_raw_parts(runs, nruns * 4).chunks_exact(4) {
            let (n, fl) = (r[0] as usize, r[3] as usize);
            let mut ts = TextStyle::new();
            ts.set_font_families(&[&fams[fat..fat + fl]]);
            ts.set_font_size(r[1] as f32);
            ts.set_font_style(FontStyle::new(font_style::Weight::from(r[2] as i32), font_style::Width::NORMAL, font_style::Slant::Upright));
            ts.set_color(Color::BLACK);
            b.push_style(&ts);
            b.add_text(&all[at..at + n]);
            b.pop();
            at += n; fat += fl;
        }
        let mut para = b.build();
        para.layout(if width < 0.0 { f32::INFINITY } else { width as f32 });
        let ascii = all.is_ascii();
        let lines = para.get_line_metrics();
        let out = slice::from_raw_parts_mut(out, 1 + 7 * out_lines);
        out[0] = lines.len() as f64;
        let mut top = 0.0;
        let mut baselines = Vec::with_capacity(lines.len());
        for (i, l) in lines.iter().enumerate() {
            baselines.push((l.left as f32, l.baseline as f32));
            if i < out_lines {
                let o = &mut out[1 + 7 * i..8 + 7 * i];
                o[0] = chars(&all, ascii, l.start_index) as f64;
                o[1] = chars(&all, ascii, l.end_index) as f64;
                o[2] = l.left; o[3] = top; o[4] = l.width; o[5] = l.height; o[6] = l.baseline;
            }
            top += l.height;
        }
        drop(lines);
        let id = s.id();
        s.paras.insert(id, Shaped { para, runs: None, baselines });
        id
    })
}
/// SkParagraph counts UTF-16 units; Racket counts characters.
fn chars(t: &str, ascii: bool, utf16: usize) -> usize {
    if ascii { return utf16 }
    let mut u = 0;
    for (i, c) in t.chars().enumerate() { if u >= utf16 { return i } u += c.len_utf16(); }
    t.chars().count()
}
/// Glyph clusters, read only when asked for: for each glyph line, byte in the text, x, width. -> how many there are.
#[no_mangle]
pub unsafe extern "C" fn rs_clusters(id: u32, out: *mut f64, room: usize) -> usize {
    with(|s| {
        let Some(p) = s.paras.get_mut(&id) else { return 0 };
        let out = slice::from_raw_parts_mut(out, room * 4);
        let mut n = 0;
        p.para.visit(|line, info| if let Some(i) = info {
            let (ps, starts) = (i.positions(), i.utf8_starts());
            for g in 0..i.count() {
                if n < room {
                    let next = if g + 1 < i.count() { ps[g + 1].x } else { i.advance_x() };
                    out[n * 4..n * 4 + 4].copy_from_slice(&[line as f64, starts[g] as f64, (i.origin().x + ps[g].x) as f64, (next - ps[g].x) as f64]);
                }
                n += 1;
            }
        });
        n
    })
}
#[no_mangle]
pub extern "C" fn rs_forget(id: u32) { with(|s| { s.paras.remove(&id); s.images.remove(&id); }) }
/// Pixels (premultiplied BGRA) as an image to draw; copied.
#[no_mangle]
pub unsafe extern "C" fn rs_image(px: *const u8, w: c_int, h: c_int, stride: usize) -> u32 {
    let info = ImageInfo::new((w, h), ColorType::BGRA8888, AlphaType::Premul, None);
    let Some(im) = images::raster_from_data(&info, Data::new_copy(slice::from_raw_parts(px, stride * h as usize)), stride) else { return 0 };
    with(|s| { let id = s.id(); s.images.insert(id, im); id })
}

/// Lays the display list on a frame of w x h device pixels, `scale` of them to a unit. rects: the damage, 4 words each, in
/// units (none: all of it). -> 0, or the word where the list could not be read, plus 1.
#[no_mangle]
pub unsafe extern "C" fn rs_paint(px: *mut u8, w: c_int, h: c_int, stride: usize, scale: f64, ops: *const f64, len: usize, rects: *const f64, nrects: usize) -> usize {
    let info = ImageInfo::new((w, h), ColorType::BGRA8888, AlphaType::Premul, None);
    let Some(mut surface) = surfaces::wrap_pixels(&info, slice::from_raw_parts_mut(px, stride * h as usize), stride, None) else { return 1 };
    frame(surface.canvas(), scale, slice::from_raw_parts(ops, len), if nrects == 0 { &[] } else { slice::from_raw_parts(rects, nrects * 4) })
}
fn frame(c: &Canvas, scale: f64, ops: &[f64], rects: &[f64]) -> usize {
    c.save();
    c.scale((scale as f32, scale as f32));
    let mut r = 0;
    with(|s| {
        if rects.is_empty() { r = play(c, s, ops) }
        for d in rects.chunks_exact(4) {
            c.save();
            c.clip_rect(rect(d), ClipOp::Intersect, false);
            r = play(c, s, ops);
            c.restore();
        }
    });
    c.restore();
    r
}
/// One page of a PDF from the same display list. The bytes are kept until the next call.
#[no_mangle]
pub unsafe extern "C" fn rs_pdf(w: f64, h: f64, ops: *const f64, len: usize, out: *mut *const u8) -> usize {
    thread_local! { static LAST: RefCell<Vec<u8>> = const { RefCell::new(Vec::new()) }; }
    let mut bytes = Vec::new();
    let doc = skia_safe::pdf::new_document(&mut bytes, None);
    let mut page = doc.begin_page((w as f32, h as f32), None);
    with(|s| play(page.canvas(), s, slice::from_raw_parts(ops, len)));
    page.end_page().close();
    LAST.with(|l| { *l.borrow_mut() = bytes; let l = l.borrow(); *out = l.as_ptr(); l.len() })
}

fn rect(o: &[f64]) -> Rect { Rect::from_xywh(o[0] as f32, o[1] as f32, o[2] as f32, o[3] as f32) }
fn color(v: f64) -> Color { Color::new(v as u32) }

struct Reader<'a> { o: &'a [f64], at: usize }
impl<'a> Reader<'a> {
    fn n(&mut self) -> f64 { let v = self.o[self.at]; self.at += 1; v }
    fn f(&mut self) -> f32 { self.n() as f32 }
    fn take(&mut self, n: usize) -> &'a [f64] { let r = &self.o[self.at..self.at + n]; self.at += n; r }
    /// A paint: 0 colour | 1 x0 y0 x1 y1 stops | 2 x y r stops; stops: n, then n of (place colour)
    fn paint(&mut self) -> Paint {
        let mut p = Paint::default();
        p.set_anti_alias(true);
        let kind = self.n() as i32;
        if kind == 0 { p.set_color(color(self.n())); return p }
        let at = self.take(if kind == 1 { 4 } else { 3 });
        let n = self.n() as usize;
        let (mut cs, mut ps) = (Vec::with_capacity(n), Vec::with_capacity(n));
        for s in self.take(2 * n).chunks_exact(2) { ps.push(s[0] as f32); cs.push(color(s[1])); }
        let pt = |x: f64, y: f64| Point::new(x as f32, y as f32);
        #[allow(deprecated)]
        let sh = if kind == 1 { Shader::linear_gradient((pt(at[0], at[1]), pt(at[2], at[3])), cs.as_slice(), ps.as_slice(), TileMode::Clamp, None, None) }
                 else { Shader::radial_gradient(pt(at[0], at[1]), at[2] as f32, cs.as_slice(), ps.as_slice(), TileMode::Clamp, None, None) };
        p.set_shader(sh);
        p
    }
    fn stroke(&mut self) -> Paint { let mut p = self.paint(); p.set_style(PaintStyle::Stroke); let w = self.f(); p.set_stroke_width(w); p }
}
fn play(c: &Canvas, s: &mut State, ops: &[f64]) -> usize {
    let mut r = Reader { o: ops, at: 0 };
    let base = c.save_count();
    let mut crisp = true;
    let mut modes = Vec::new();
    while r.at < ops.len() {
        let start = r.at;
        match r.n() as i32 {
            1 => { let mut p = r.paint(); p.set_anti_alias(!crisp); c.draw_rect(rect(r.take(4)), &p); }
            2 => { let p = r.paint(); let b = rect(r.take(4)); let q = r.f(); c.draw_round_rect(b, q, q, &p); }
            3 => { let p = r.stroke(); let o = r.take(4); c.draw_line((o[0] as f32, o[1] as f32), (o[2] as f32, o[3] as f32), &p); }
            4 => { let p = r.stroke(); c.draw_rect(rect(r.take(4)), &p); }
            5 => { let p = r.stroke(); let b = rect(r.take(4)); let q = r.f(); c.draw_round_rect(b, q, q, &p); }
            // a path: paint dx dy, the count of words, then 0 x y | 1 x y | 2 x1 y1 x2 y2 x y | 3
            6 => {
                let p = r.paint(); let (dx, dy) = (r.f(), r.f());
                let n = r.n() as usize; let end = r.at + n;
                let mut b = PathBuilder::new_with_fill_type(PathFillType::Winding);
                while r.at < end {
                    match r.n() as i32 {
                        0 => { b.move_to((r.f() + dx, r.f() + dy)); }
                        1 => { b.line_to((r.f() + dx, r.f() + dy)); }
                        2 => { b.cubic_to((r.f() + dx, r.f() + dy), (r.f() + dx, r.f() + dy), (r.f() + dx, r.f() + dy)); }
                        _ => { b.close(); }
                    }
                }
                c.draw_path(&b.detach(), &p);
            }
            // text: id, line (-1: all), x, y, colour. A line is placed by its baseline's left end, all by the top left.
            7 => {
                let o = r.take(5);
                let Some(sh) = s.paras.get_mut(&(o[0] as u32)) else { return start + 1 };
                let mut p = Paint::default(); p.set_anti_alias(true); p.set_color(color(o[4]));
                let Shaped { para, runs, baselines } = sh;
                let runs = runs.get_or_insert_with(|| blobs(para));
                for run in runs.iter() {
                    if o[1] < 0.0 { c.draw_text_blob(&run.blob, (o[2] as f32, o[3] as f32), &p); }
                    else if run.line == o[1] as usize { let (l, b) = baselines[run.line]; c.draw_text_blob(&run.blob, (o[2] as f32 - l, o[3] as f32 - b), &p); }
                }
            }
            // a shadow: colour dx dy blur spread, box, radius
            8 => {
                let o = r.take(10);
                let mut p = Paint::default(); p.set_anti_alias(true); p.set_color(color(o[0]));
                if o[3] > 0.0 { p.set_mask_filter(MaskFilter::blur(BlurStyle::Normal, o[3] as f32 / 2.0, None)); }
                let b = rect(&o[5..9]).with_offset((o[1] as f32, o[2] as f32)).with_outset((o[4] as f32, o[4] as f32));
                let q = if o[9] > 0.0 { (o[9] + o[4]).max(0.0) as f32 } else { 0.0 };
                c.draw_round_rect(b, q, q, &p);
            }
            9 => { let b = rect(r.take(4)); modes.push(crisp); c.save(); c.clip_rect(b, ClipOp::Intersect, false); }
            10 => { let (x, y) = (r.f(), r.f()); modes.push(crisp); c.save(); c.translate((x, y)); }
            11 => { let a = r.f(); let b = rect(r.take(4)); modes.push(crisp); c.save_layer_alpha_f(b, a); }
            12 => { c.restore(); crisp = modes.pop().unwrap_or(true); }
            // an image: id, where it goes, the part of it
            13 => {
                let o = r.take(9);
                let Some(im) = s.images.get(&(o[0] as u32)) else { return start + 1 };
                c.draw_image_rect_with_sampling_options(im, Some((&rect(&o[5..9]), SrcRectConstraint::Fast)), rect(&o[1..5]), SamplingOptions::from(skia_safe::FilterMode::Linear), &Paint::default());
            }
            // glass: box, radius, sigma, tint: what is under it, blurred, then the tint
            14 => {
                let b = rect(r.take(4)); let (q, sigma, tint) = (r.f(), r.f(), color(r.n()));
                c.save();
                c.clip_rrect(RRect::new_rect_xy(b, q, q), ClipOp::Intersect, true);
                let f = image_filters::blur((sigma, sigma), TileMode::Mirror, None, None).unwrap();
                c.save_layer(&SaveLayerRec::default().bounds(&b).backdrop(&f));
                c.draw_color(tint, None);
                c.restore();
                c.restore();
            }
            // the same glass, blurred at a quarter of the size: only where the frame is pixels in memory
            16 => {
                let b = rect(r.take(4)); let (q, sigma, tint) = (r.f(), r.f(), color(r.n()));
                let m = c.local_to_device_as_3x3();
                let d = m.map_rect(b).0.round();
                let k = m.scale_x() * sigma / 4.0;
                if let Some(pm) = c.peek_pixels().and_then(|p| p.extract_subset(d)) {
                    let small = quarter(&pm);
                    let mut p = Paint::default();
                    p.set_image_filter(image_filters::blur((k, k), TileMode::Mirror, None, None));
                    let mut s2 = surfaces::raster_n32_premul((small.width(), small.height())).unwrap();
                    s2.canvas().draw_image(&small, (0, 0), Some(&p));
                    let im = s2.image_snapshot();
                    c.save();
                    c.clip_rrect(RRect::new_rect_xy(b, q, q), ClipOp::Intersect, true);
                    c.draw_image_rect_with_sampling_options(&im, None, b, SamplingOptions::from(skia_safe::FilterMode::Linear), &Paint::default());
                    c.draw_color(tint, None);
                    c.restore();
                }
            }
            15 => crisp = r.n() == 0.0,
            _ => { c.restore_to_count(base); return start + 1 }
        }
    }
    c.restore_to_count(base);
    0
}
/// The glyphs of a paragraph, without its colour, so one shaping serves a label in every colour.
fn blobs(p: &mut Paragraph) -> Vec<Run> {
    let mut out = Vec::new();
    p.visit(|line, info| if let Some(i) = info {
        if i.count() > 0 {
            let mut b = TextBlobBuilder::new();
            let o = i.origin();
            let (gs, ps) = b.alloc_run_pos(i.font(), i.count(), None);
            gs.copy_from_slice(i.glyphs());
            for (to, from) in ps.iter_mut().zip(i.positions()) { *to = Point::new(from.x + o.x, from.y + o.y); }
            if let Some(blob) = b.make() { out.push(Run { line, blob }); }
        }
    });
    out
}

/// Pixels at a quarter of the size: halved twice, each time the mean of four.
fn quarter(pm: &skia_safe::Pixmap) -> Image {
    let (w, h) = (pm.width(), pm.height());
    let data = unsafe { Data::new_bytes(pm.bytes().unwrap()) };
    let mut im = images::raster_from_data(pm.info(), data, pm.row_bytes()).unwrap();
    for i in 1..=2 {
        let (hw, hh) = ((w >> i).max(1), (h >> i).max(1));
        let mut s = surfaces::raster_n32_premul((hw, hh)).unwrap();
        s.canvas().draw_image_rect_with_sampling_options(&im, None, Rect::from_iwh(hw, hh), SamplingOptions::from(skia_safe::FilterMode::Linear), &Paint::default());
        im = s.image_snapshot();
    }
    im
}
