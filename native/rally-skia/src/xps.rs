//! Pages as an XPS document (ECMA-388), which is what Windows prints: text in it is text, in the document's own fonts, and lines are lines.
//! Skia writes none in the libraries we build on, so the display list is read here and told as XML.
//!
//! A page's unit is a point, as a PDF's is, and XPS counts in 96ths of an inch, so a page is one canvas that is scaled. Each group of the
//! list is a Canvas; a line is the outline that it fills, since a pen says more than a Path's Stroke* can; glyphs are Glyphs, with the text
//! they stand for. What XPS has no words for (a blur, a filter, letters in colours) is drawn as a picture, at 300 dots to the inch, and so is a mask.
//!
//! A document is a ZIP file, whose parts are stored as they are: it is read once, by the print spooler.
use crate::{shapes::{self, Triangles}, frame::{self, color, dots, point, read_path, rect, dashed, size_of, On, Reader}, text::{Glyphs, Mark, Piece}, State};
use skia_safe::{path_utils, surfaces, Color, EncodedImageFormat, Image, Matrix, Paint, PaintCap, PaintStyle, Path, PathBuilder, PathFillType, PathVerb, Point, RRect, Rect, TextBlobBuilder, Typeface};
use std::{collections::{BTreeSet, HashMap}, fmt::Write};

/// A line of no width is as thin as a printer shows well.
const THINNEST: f32 = 0.25;

const REL: &str = "http://schemas.openxmlformats.org/package/2006/relationships";
const XPS: &str = "http://schemas.microsoft.com/xps/2005/06";

/// A document that is written a page at a time. What each call answers is the next part of its file, and is not kept here, so that a document
/// of many pictures takes no more memory than its largest page.
///
/// fonts: by typeface, the part that has it, and whether its licence is for printing and reading alone; None for one that cannot be put in
/// a document, whose letters are outlines there. images: by the id the program knows them by. cut: the text drawn last, by its id, since
/// a long one is often drawn a line at a time. listed: the pages so far, as the document names them.
#[derive(Default)]
pub struct Document { zip: Zip, fonts: HashMap<u32, Option<(String, bool)>>, images: HashMap<u32, String>, cut: (u32, Vec<Piece<Glyphs>>), made: usize, pages: usize, listed: String }

/// A page more. -> the next part of the file, or what is wrong with the page's list
pub fn page(s: &mut State, d: &mut Document, width: f64, height: f64, ops: &[f64]) -> Result<Vec<u8>, String> {
    d.pages += 1;
    let n = d.pages;
    let mut w = Writer { d, out: String::new(), used: BTreeSet::new(), shapes: 0, words: 0, page: Rect::from_wh(width as f32, height as f32) };
    let mut start = 0;
    w.list(s, &mut Reader { ops, at: 0 }, &Matrix::new_identity(), &mut start)?.ok_or_else(|| format!("page {n}'s list could not be read at word {start}"))?;
    let k = 96.0 / 72.0;
    let told = format!("<FixedPage xmlns=\"{XPS}\" Width=\"{}\" Height=\"{}\" xml:lang=\"und\"><Canvas RenderTransform=\"{},0,0,{},0,0\">{}</Canvas></FixedPage>",
                       num(width as f32 * k), num(height as f32 * k), num(k), num(k), w.out);
    let used = w.used;
    d.zip.add(&format!("Documents/1/Pages/{n}.fpage"), told.as_bytes());
    if !used.is_empty() {
        let rels: Vec<_> = used.iter().map(|(part, _)| (format!("{XPS}/required-resource"), part.as_str()))
            .chain(used.iter().filter(|(_, restricted)| *restricted).map(|(part, _)| (format!("{XPS}/restricted-font"), part.as_str()))).collect();
        d.zip.add(&format!("Documents/1/Pages/_rels/{n}.fpage.rels"), relationships(&rels).as_bytes());
    }
    let _ = write!(d.listed, "<PageContent Source=\"Pages/{n}.fpage\"/>");
    Ok(d.zip.taken())
}
/// -> the last part of the file
pub fn end(mut d: Document, title: &str) -> Vec<u8> {
    let listed = std::mem::take(&mut d.listed);
    d.zip.add("Documents/1/FixedDocument.fdoc", format!("<FixedDocument xmlns=\"{XPS}\">{listed}</FixedDocument>").as_bytes());
    d.zip.add("FixedDocumentSequence.fdseq", format!("<FixedDocumentSequence xmlns=\"{XPS}\"><DocumentReference Source=\"Documents/1/FixedDocument.fdoc\"/></FixedDocumentSequence>").as_bytes());
    d.zip.add("docProps/core.xml", format!("<cp:coreProperties xmlns:cp=\"http://schemas.openxmlformats.org/package/2006/metadata/core-properties\" xmlns:dc=\"http://purl.org/dc/elements/1.1/\"><dc:title>{}</dc:title></cp:coreProperties>", text(title)).as_bytes());
    d.zip.add("_rels/.rels", relationships(&[(format!("{XPS}/fixedrepresentation"), "/FixedDocumentSequence.fdseq"),
                                             ("http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties".into(), "/docProps/core.xml")]).as_bytes());
    let types = [("rels", "application/vnd.openxmlformats-package.relationships+xml"), ("fdseq", "application/vnd.ms-package.xps-fixeddocumentsequence+xml"),
                 ("fdoc", "application/vnd.ms-package.xps-fixeddocument+xml"), ("fpage", "application/vnd.ms-package.xps-fixedpage+xml"),
                 ("odttf", "application/vnd.ms-package.obfuscated-opentype"), ("png", "image/png"), ("xml", "application/vnd.openxmlformats-package.core-properties+xml")];
    let types: String = types.iter().map(|(e, t)| format!("<Default Extension=\"{e}\" ContentType=\"{t}\"/>")).collect();
    d.zip.add("[Content_Types].xml", format!("<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">{types}</Types>").as_bytes());
    d.zip.end()
}
fn relationships(all: &[(String, &str)]) -> String {
    let each: String = all.iter().enumerate().map(|(n, (kind, to))| format!("<Relationship Id=\"R{n}\" Type=\"{kind}\" Target=\"{to}\"/>")).collect();
    format!("<Relationships xmlns=\"{REL}\">{each}</Relationships>")
}

impl Document {
    fn picture(&mut self, im: &Image) -> Option<String> {
        let png = im.encode(None, EncodedImageFormat::PNG, None)?;
        self.made += 1;
        let part = format!("/Resources/{}.png", self.made);
        self.zip.add(&part[1..], png.as_bytes());
        Some(part)
    }
    fn font(&mut self, face: &Typeface) -> Option<(String, bool)> {
        if let Some(known) = self.fonts.get(&face.unique_id()) { return known.clone() }
        let made = embeddable(face).map(|(mut bytes, restricted)| {
            // The part's name is a number that the first 32 bytes are mixed with. A name made of the bytes is the same each time.
            let name = u128::from(crc32(&bytes)) << 96 | u128::from(self.fonts.len() as u32) << 64 | 0x4000_8000_0000_0000_0000 | bytes.len() as u128;
            let key = name.to_be_bytes();
            for (n, b) in bytes.iter_mut().take(32).enumerate() { *b ^= key[15 - n % 16] }
            let hex = format!("{name:032X}");
            let part = format!("/Resources/{}-{}-{}-{}-{}.odttf", &hex[..8], &hex[8..12], &hex[12..16], &hex[16..20], &hex[20..]);
            self.zip.add(&part[1..], &bytes);
            (part, restricted)
        });
        self.fonts.insert(face.unique_id(), made.clone());
        made
    }
}

// ---- a page --------------------------------------------------------------------------------------------------

/// used: the parts the page shows, and whether each is a font for printing and reading alone. shapes, words: how many of each are told so far. page: all of it
struct Writer<'a> { d: &'a mut Document, out: String, used: BTreeSet<(String, bool)>, shapes: usize, words: usize, page: Rect }
/// A group that is see-through as a whole: where it starts in the list and in what is told, its box, and the counts then. drawn: it can only be a picture
#[derive(Clone, Copy)]
struct Faint { drawn: bool, ops: usize, out: usize, b: Rect, shapes: usize, words: usize }
impl Writer<'_> {
    fn path(&mut self, path: &Path, fill: &Fill) {
        if path.is_empty() { return }
        self.shapes += 1;
        match fill {
            Fill::Ink(c) if c.a() == 0 => {}
            Fill::Ink(c) => { let _ = write!(self.out, "<Path Data=\"{}\" Fill=\"{}\"/>", data(path), ink(*c)); }
            Fill::Brush(xml) => { let _ = write!(self.out, "<Path Data=\"{}\"><Path.Fill>{xml}</Path.Fill></Path>", data(path)); }
        }
    }
    /// The outline of a stroke. at: how the page lies there, for how finely its curves are cut
    fn stroke(&mut self, path: &Path, p: &Paint, fill: &Fill, at: &Matrix) {
        let mut p = p.clone();
        p.set_style(PaintStyle::Stroke);
        if p.stroke_width() < THINNEST { p.set_stroke_width(THINNEST); }
        let mut b = PathBuilder::new();
        if path_utils::fill_path_with_paint(path, &p, &mut b, None, Matrix::scale((4.0 * size_of(at), 4.0 * size_of(at)))) { self.path(&b.detach(), fill) }
    }
    fn image_brush(&mut self, part: String, from: Rect, to: Rect) -> String {
        let four = |r: Rect| format!("{},{},{},{}", num(r.left), num(r.top), num(r.width()), num(r.height()));
        let told = format!("<ImageBrush ImageSource=\"{part}\" Viewbox=\"{}\" ViewboxUnits=\"Absolute\" Viewport=\"{}\" ViewportUnits=\"Absolute\" TileMode=\"None\"/>", four(from), four(to));
        self.used.insert((part, false));
        told
    }
    /// A picture's part of `from`, in its own pixels, over `to`
    fn image(&mut self, part: String, from: Rect, to: Rect) {
        let brush = self.image_brush(part, from, to);
        self.path(&Path::rect(to, None), &Fill::Brush(brush));
    }
    /// What `draw` draws in a box, as a picture
    fn drawn(&mut self, b: Rect, at: &Matrix, draw: impl FnOnce(&skia_safe::Canvas, f32) -> Result<(), String>) -> Result<(), String> {
        if b.is_empty() || !b.is_finite() { return Ok(()) }
        let k = dots(size_of(at), b);
        let (w, h) = (((b.width() * k).ceil() as i32).max(1), ((b.height() * k).ceil() as i32).max(1));
        let mut on = surfaces::raster_n32_premul((w, h)).ok_or("no memory for the picture")?;
        on.canvas().clear(Color::TRANSPARENT).translate((-b.left * k, -b.top * k));
        draw(on.canvas(), k)?;
        let part = self.d.picture(&on.image_snapshot()).ok_or("Skia could not write the picture")?;
        self.image(part, Rect::from_iwh(w, h), Rect::from_xywh(b.left, b.top, w as f32 / k, h as f32 / k));
        Ok(())
    }
    /// The words of a list, as a picture
    fn drawn_list(&mut self, s: &mut State, ops: &[f64], b: Rect, at: &Matrix) -> Result<(), String> {
        self.drawn(b, at, |c, k| match frame::paint(c, s, k as f64, ops, &[], On::Paper) { 0 => Ok(()), _ => Err("a page's list could not be read".into()) })
    }
    fn faint(&self, ops: usize, b: Rect) -> Faint { Faint { drawn: false, ops, out: self.out.len(), b, shapes: self.shapes, words: self.words } }
    /// Windows makes each thing in such a group see-through by itself, so that what is under another shows. So a group of several shapes is
    /// told again as one picture. One with words stays as it is, for its text to be found.
    fn shows_through(&self, g: &Faint) -> bool { g.drawn || self.words == g.words && self.shapes > g.shapes + 1 }
    fn open(&mut self, attributes: std::fmt::Arguments) { let _ = write!(self.out, "<Canvas {attributes}>"); }

    /// Ok(None) when the list cannot be read; `start` is then the operation that was wrong. at: how the page lies.
    fn list(&mut self, s: &mut State, r: &mut Reader, at: &Matrix, start: &mut usize) -> Result<Option<()>, String> {
        // what frame.rs reads with `?` it reads in a function of Option's
        macro_rules! told { ($e:expr) => { match $e { Some(v) => v, None => return Ok(None) } } }
        let mut open: Vec<(Matrix, Option<Faint>)> = Vec::new();
        let mut at = *at;
        while r.at < r.ops.len() {
            *start = r.at;
            let op = told!(r.n()) as i32;
            // XPS has no colours that go round a place
            if matches!(op, 1 | 2 | 4 | 5 | 6 | 18 | 22) && r.ops.get(r.at) == Some(&5.0) {
                let b = told!(filled(op, r));
                self.drawn_list(s, &r.ops[*start..r.at], b, &at)?;
                continue
            }
            match op {
                1 => { let (f, b) = (told!(fill(r, self.page, &at)), rect(told!(r.take(4)))); self.path(&Path::rect(b, None), &f); }
                2 => { let (f, b, q) = (told!(fill(r, self.page, &at)), rect(told!(r.take(4))), told!(r.f())); self.path(&rounded(b, q), &f); }
                op @ (3 | 21) => {
                    let (f, mut p) = (told!(fill(r, self.page, &at)), Paint::default());
                    p.set_style(PaintStyle::Stroke).set_stroke_width(told!(r.f()));
                    let o = told!(r.take(4));
                    let dashes = if op == 21 { told!(r.pen(&mut p)) } else { None };
                    let mut line = PathBuilder::new();
                    line.move_to(point(o[0], o[1])).line_to(point(o[2], o[3]));
                    let (line, p) = dashed(line.detach(), &p, dashes);
                    self.stroke(&line, &p, &f, &at);
                }
                op @ (4 | 5) => {
                    let (f, mut p) = (told!(fill(r, self.page, &at)), Paint::default());
                    p.set_stroke_width(told!(r.f()));
                    let b = rect(told!(r.take(4)));
                    let q = if op == 5 { told!(r.f()) } else { 0.0 };
                    self.stroke(&rounded(b, q), &p, &f, &at);
                }
                6 => { let f = told!(fill(r, self.page, &at)); let path = told!(read_path(r)); self.path(&path, &f); }
                op @ (18 | 22) => {
                    let (f, mut p) = (told!(fill(r, self.page, &at)), Paint::default());
                    p.set_style(PaintStyle::Stroke).set_stroke_width(told!(r.f()));
                    let dashes = if op == 22 { told!(r.pen(&mut p)) } else { None };
                    let (path, p) = dashed(told!(read_path(r)), &p, dashes);
                    self.stroke(&path, &p, &f, &at);
                }
                7 => self.text(s, told!(r.take(5)), &at)?,
                8 => {
                    let o = told!(r.take(10));
                    let b = rect(&o[5..9]).with_offset(point(o[1], o[2])).with_outset((o[4] as f32, o[4] as f32));
                    let far = 1.5 * o[3].max(0.0) as f32;
                    if far > 0.0 { self.drawn_list(s, &r.ops[*start..r.at], b.with_outset((far, far)), &at)? }
                    else { self.path(&rounded(b, if o[9] > 0.0 { (o[9] + o[4]) as f32 } else { 0.0 }), &Fill::Ink(color(o[0]))) }
                }
                9 => { let b = rect(told!(r.take(4))); open.push((at, None)); self.open(format_args!("Clip=\"{}\"", data(&Path::rect(b, None)))); }
                10 => { let o = told!(r.take(2)); open.push((at, None)); self.turned(&mut at, Matrix::translate(point(o[0], o[1]))); }
                11 => {
                    let a = told!(r.f());
                    let b = rect(told!(r.take(4)));
                    open.push((at, (a < 1.0).then(|| self.faint(*start, b))));
                    self.open(format_args!("Opacity=\"{}\" Clip=\"{}\"", num(a.clamp(0.0, 1.0)), data(&Path::rect(b, None))));
                }
                23 => {
                    let m = told!(frame::Mask::read(r));
                    open.push((at, Some(self.faint(*start, m.b))));
                    self.open(format_args!("Clip=\"{}\"", data(&Path::rect(m.b, None))));
                    if !m.b.is_empty() {
                        let k = dots(size_of(&at), m.b);
                        let im = m.picture(s, k).ok_or("a page's mask could not be drawn")?;
                        let part = self.d.picture(&im).ok_or("Skia could not write the picture")?;
                        let brush = self.image_brush(part, Rect::from_iwh(im.width(), im.height()), Rect::from_xywh(m.b.left, m.b.top, im.width() as f32 / k, im.height() as f32 / k));
                        let _ = write!(self.out, "<Canvas.OpacityMask>{brush}</Canvas.OpacityMask>");
                    }
                }
                12 => {
                    let (was, group) = told!(open.pop());
                    at = was;
                    self.out.push_str("</Canvas>");
                    if let Some(g) = group.filter(|g| self.shows_through(g)) { self.out.truncate(g.out); self.drawn_list(s, &r.ops[g.ops..r.at], g.b, &at)? }
                }
                13 => {
                    let o = told!(r.take(9));
                    let id = o[0] as u32;
                    let im = told!(s.images.get(&id));
                    let part = match self.d.images.get(&id) {
                        Some(part) => part.clone(),
                        None => { let part = self.d.picture(im).ok_or("Skia could not write the picture")?; self.d.images.insert(id, part.clone()); part }
                    };
                    self.image(part, rect(&o[5..9]), rect(&o[1..5]));
                }
                14 => { let o = told!(r.take(8)); self.path(&rounded(rect(o), o[4] as f32), &Fill::Ink(color(o[7]))); }      // its tint alone, as on a PDF
                15 => { told!(r.n()); }
                16 => { told!(r.take(4)); }
                17 => {
                    let o = told!(r.take(12));
                    let filters = { let n = told!(r.n()) as usize; told!(r.take(n.saturating_mul(2))) };
                    let content = { let n = told!(r.n()) as usize; told!(r.take(n)) };
                    let (b, t) = (rect(&o[2..6]), &o[6..12]);
                    let matrix = Matrix::new_all(t[0] as f32, t[2] as f32, t[4] as f32, t[1] as f32, t[3] as f32, t[5] as f32, 0.0, 0.0, 1.0);
                    let mut inner = at;
                    self.turned(&mut inner, matrix);
                    let group = self.faint(*start, b);
                    let faint_only = filters.chunks_exact(2).all(|f| f[0] == 4.0);
                    let a: f32 = if faint_only { filters.chunks_exact(2).map(|f| f[1].clamp(0.0, 1.0) as f32).product() } else { 1.0 };
                    if faint_only {
                        self.open(format_args!("Opacity=\"{}\" Clip=\"{}\"", num(a), data(&Path::rect(b, None))));
                        let mut read = Reader { ops: content, at: 0 };
                        told!(self.list(s, &mut read, &inner, &mut 0)?);
                        self.out.push_str("</Canvas>");
                    }
                    if !faint_only || a < 1.0 && self.shows_through(&group) {
                        self.out.truncate(group.out);
                        // the same without its matrix, which the canvas has
                        let blurred: f32 = filters.chunks_exact(2).filter(|f| f[0] == 1.0).map(|f| 3.0 * f[1].max(0.0) as f32).sum();
                        let mut ops = r.ops[*start..r.at].to_vec();
                        ops[7..13].copy_from_slice(&[1.0, 0.0, 0.0, 1.0, 0.0, 0.0]);
                        self.drawn_list(s, &ops, b.with_outset((blurred, blurred)), &inner)?;
                    }
                    self.out.push_str("</Canvas>");
                }
                19 => { let path = told!(read_path(r)); open.push((at, None)); self.open(format_args!("Clip=\"{}\"", data(&path))); }
                20 => {
                    let o = told!(r.take(5));
                    let mut m = Matrix::translate(point(o[0], o[1]));
                    m.pre_rotate(o[2] as f32, None).pre_scale((o[3] as f32, o[4] as f32), None).pre_translate(point(-o[0], -o[1]));
                    open.push((at, None));
                    self.turned(&mut at, m);
                }
                op @ (27 | 28) => {
                    let b = if op == 28 { told!(Triangles::read(r)).b } else {
                        let o = told!(r.take(3));
                        let n = told!(r.n()) as usize;
                        let at: Vec<Point> = told!(r.take(n.saturating_mul(2))).chunks_exact(2).map(|p| point(p[0], p[1])).collect();
                        let half = o[1].max(0.0) as f32 / 2.0;
                        shapes::around(&at).with_outset((half, half))
                    };
                    self.drawn_list(s, &r.ops[*start..r.at], b, &at)?
                }
                // no matrix of XPS does this, so it is told as if nothing were changed, and then drawn as a picture
                29 => {
                    let o = told!(r.take(12));
                    let to: Vec<Point> = o[4..].chunks_exact(2).map(|p| point(p[0], p[1])).collect();
                    open.push((at, Some(Faint { drawn: true, ..self.faint(*start, shapes::around(&to)) })));
                    self.open(format_args!("Clip=\"{}\"", data(&Path::rect(rect(o), None))));
                }
                // nor has it blend modes: the group covers what is under it
                30 => { let b = rect(&told!(r.take(5))[1..]); open.push((at, None)); self.open(format_args!("Clip=\"{}\"", data(&Path::rect(b, None)))); }
                _ => return Ok(None),
            }
        }
        *start = r.at;
        Ok(open.is_empty().then_some(()))
    }
    fn turned(&mut self, at: &mut Matrix, by: Matrix) {
        self.open(format_args!("RenderTransform=\"{}\"", six(&by)));
        at.pre_concat(&by);
    }

    /// Operation 7
    fn text(&mut self, s: &mut State, o: &[f64], at: &Matrix) -> Result<(), String> {
        let t = s.texts.get_mut(&(o[0] as u32)).ok_or("a page draws a text that is gone")?;
        let only = if o[1] < 0.0 { None } else { Some(o[1] as usize) };
        let (x, y) = match only { None => (o[2], o[3]), Some(l) => { let (left, base) = t.origin(l).ok_or("a page draws a line that its text has not")?; (o[2] - left, o[3] - base) } };
        let by = point(x, y);
        let id = o[0] as u32;
        let pieces = if self.d.cut.0 == id { std::mem::take(&mut self.d.cut.1) } else { t.glyph_pieces(&s.fonts)? };
        for piece in pieces.iter().filter(|p| only.is_none_or(|l| p.line == l)) {
            let c = piece.ink.map(Color::new).unwrap_or(color(o[4]));
            match &piece.mark {
                Mark::Glyphs(g) => self.glyphs(g, by, c, at)?,
                Mark::Bar(b) => self.path(&Path::rect(b.with_offset(by), None), &Fill::Ink(c)),
                Mark::Wave(path, thick) => {
                    let mut p = Paint::default();
                    p.set_stroke_width(*thick).set_stroke_cap(PaintCap::Butt);
                    self.stroke(&path.with_offset(by), &p, &Fill::Ink(c), at);
                }
            }
        }
        self.d.cut = (id, pieces);
        Ok(())
    }
    fn glyphs(&mut self, g: &Glyphs, by: Point, c: Color, at: &Matrix) -> Result<(), String> {
        self.words += 1;
        let face = g.font.typeface();
        // letters in colours: a font has them in one of these tables
        if [b"COLR", b"CBDT", b"sbix", b"SVG "].iter().any(|t| face.get_table_size(u32::from_be_bytes(**t)).is_some_and(|n| n > 0)) { return self.coloured(g, by, c, at) }
        if c.a() == 0 { return Ok(()) }
        match if g.font.scale_x() == 1.0 { self.d.font(&face) } else { None } {
            Some((part, restricted)) => {
                let (origin, rtl, indices, said) = told(g);
                let simulated = match (g.font.is_embolden() || face.is_synthetic_bold(), g.font.skew_x() != 0.0 || face.is_synthetic_oblique()) {
                    (false, false) => "", (true, false) => " StyleSimulations=\"BoldSimulation\"", (false, true) => " StyleSimulations=\"ItalicSimulation\"", _ => " StyleSimulations=\"BoldItalicSimulation\"" };
                let said = if said.is_empty() { String::new() } else { format!(" UnicodeString=\"{}{}\"", if said.starts_with('{') { "{}" } else { "" }, text(&said)) };
                let _ = write!(self.out, "<Glyphs Fill=\"{}\" FontUri=\"{part}\" FontRenderingEmSize=\"{}\" OriginX=\"{}\" OriginY=\"{}\"{simulated}{}{said} Indices=\"{indices}\"/>",
                               ink(c), num(g.font.size()), num(origin.x + by.x), num(origin.y + by.y), if rtl { " BidiLevel=\"1\"" } else { "" });
                self.used.insert((part, restricted));
            }
            None => {
                let mut b = PathBuilder::new_with_fill_type(PathFillType::Winding);
                for (id, p) in g.ids.iter().zip(&g.places) { if let Some(path) = g.font.get_path(*id) { b.add_path(&path.with_offset(*p + by), None); } }
                self.path(&b.detach(), &Fill::Ink(c));
            }
        }
        Ok(())
    }
    /// Letters in colours, as a picture
    fn coloured(&mut self, g: &Glyphs, by: Point, c: Color, at: &Matrix) -> Result<(), String> {
        let mut b = TextBlobBuilder::new();
        let (ids, places) = b.alloc_run_pos(&g.font, g.ids.len(), None);
        ids.copy_from_slice(&g.ids);
        places.copy_from_slice(&g.places);
        let Some(blob) = b.make() else { return Ok(()) };
        let mut p = Paint::default();
        p.set_anti_alias(true).set_color(c);
        self.drawn(blob.bounds().with_offset(by), at, |canvas, k| { canvas.scale((k, k)); canvas.draw_text_blob(&blob, by, &p); Ok(()) })
    }
}

// ---- text ------------------------------------------------------------------------------------------------------

/// What Glyphs says of a run: where it starts, whether it goes right to left, its Indices, and the text. Each glyph's index comes with how
/// far the pen goes after it and how far from the pen it is drawn, in hundredths of the font's size. A run that goes right to left is told
/// from its right end, in the order its text is read: the pen goes left, and a glyph is drawn to the left of it, its own width away.
fn told(g: &Glyphs) -> (Point, bool, String, String) {
    let n = g.ids.len();
    let rtl = g.starts.windows(2).any(|w| w[1] < w[0]);
    let order: Vec<usize> = if rtl { (0..n).rev().collect() } else { (0..n).collect() };
    let mut widths = vec![0.0; n];
    g.font.get_widths(&g.ids, &mut widths);
    let hundredths = |v: f32| num(100.0 * v / g.font.size());
    let mut starts = g.starts.clone();
    starts.sort_unstable();
    starts.dedup();
    let origin = order.first().map_or(Point::default(), |first| Point::new(g.places[*first].x + if rtl { widths[*first] } else { 0.0 }, g.places[*first].y));
    let (mut pen, mut indices, mut said, mut ended) = (origin.x, String::new(), String::new(), 0);
    for (i, k) in order.iter().enumerate() {
        if i > 0 { indices.push(';') }
        let at = g.starts[*k];
        // a cluster is told with its first glyph: how many UTF-16 units of the text it stands for, and how many glyphs it has
        if i == 0 || g.starts[order[i - 1]] != at {
            let end = starts.get(starts.partition_point(|s| *s <= at)).copied().unwrap_or(g.text.len());
            let mut part = g.text.get(at..end).unwrap_or("");
            let glyphs = order[i..].iter().take_while(|k| g.starts[**k] == at).count();
            // The space or the line break that a line ends in has no glyph and counts to the last letter. A space gets one here, or readers
            // take it for a part of the letter.
            if i + glyphs == n {
                let letters = part.trim_end_matches(is_break);
                if !letters.is_empty() { (part, ended) = (letters, part[letters.len()..].chars().filter(|c| *c == ' ').count()) }
            }
            let units: usize = part.chars().map(char::len_utf16).sum();
            if (units, glyphs) != (1, 1) { let _ = write!(indices, "({units}:{glyphs})"); }
            said.push_str(part);
        }
        let p = g.places[*k];
        let (advance, off) = if rtl { (widths[*k], pen - widths[*k] - p.x) }
                             else { (order.get(i + 1).map_or(widths[*k], |next| g.places[*next].x - pen).max(0.0), p.x - pen) };
        pen += if rtl { -advance } else { advance };
        let _ = write!(indices, "{},{}", g.ids[*k], hundredths(advance));
        let up = origin.y - p.y;
        if off.abs() > 1e-3 || up.abs() > 1e-3 { let _ = write!(indices, ",{},{}", hundredths(off), hundredths(up)); }
    }
    let space = g.font.unichar_to_glyph(' ' as i32);
    for _ in 0..if space != 0 { ended } else { 0 } { let _ = write!(indices, ";{space}"); said.push(' '); }
    (origin, rtl, indices, said)
}
fn is_break(c: char) -> bool { matches!(c, ' ' | '\n' | '\r' | '\u{B}' | '\u{C}' | '\u{85}' | '\u{2028}' | '\u{2029}') }

/// A font's file for a document, and whether its maker lets it be used there for printing and reading alone. None when they do not let it be put
/// in one, or when the file does not say how the font looks: one of a font that varies is at a place of its own on its axes.
fn embeddable(face: &Typeface) -> Option<(Vec<u8>, bool)> {
    if let (Some(at), Some(axes)) = (face.variation_design_position(), face.variation_design_parameters()) {
        if axes.iter().any(|a| at.iter().any(|c| c.axis == a.tag && (c.value - a.def).abs() > 1e-3)) { return None }
    }
    let uses = face.copy_table_data(u32::from_be_bytes(*b"OS/2")).and_then(|t| t.as_bytes().get(8..10).map(|b| u16::from_be_bytes([b[0], b[1]]))).unwrap_or(0);
    // 2: none, unless a freer one is said too; 0x200: only its bitmaps
    if uses & 0x20E == 2 || uses & 0x200 != 0 { return None }
    let (bytes, index) = face.to_font_bytes()?;
    let own = match bytes.get(..4)? { b"ttcf" => one_of(&bytes, index as usize)?, b"OTTO" | b"true" | [0, 1, 0, 0] => bytes, _ => return None };
    Some((own, uses & 0xE == 4))
}
/// One font of a collection as a file of its own: its tables, one after another.
fn one_of(all: &[u8], index: usize) -> Option<Vec<u8>> {
    let u32_at = |at: usize| all.get(at..at + 4).map(|b| u32::from_be_bytes([b[0], b[1], b[2], b[3]]) as usize);
    let head = u32_at(12 + 4 * index)?;
    let count = all.get(head + 4..head + 6).map(|b| u16::from_be_bytes([b[0], b[1]]) as usize)?;
    let mut out = all.get(head..head + 12 + 16 * count)?.to_vec();
    for n in 0..count {
        let entry = 12 + 16 * n;
        let (from, size) = (u32_at(head + entry + 8)?, u32_at(head + entry + 12)?);
        let to = out.len() as u32;
        out[entry + 8..entry + 12].copy_from_slice(&to.to_be_bytes());
        out.extend_from_slice(all.get(from..from.checked_add(size)?)?);
        out.resize(out.len().next_multiple_of(4), 0);
    }
    Some(out)
}

// ---- how things are said ---------------------------------------------------------------------------------------

/// The box that a filled or stroked operation draws in; r is past its number, and then past it
fn filled(op: i32, r: &mut Reader) -> Option<Rect> {
    r.pass_paint()?;
    let mut p = Paint::default();
    p.set_stroke_width(if matches!(op, 1 | 2 | 6) { 0.0 } else { r.f()? });
    if op == 22 { r.pen(&mut p)?; }
    let b = if op < 6 { rect(r.take(4)?) } else { *read_path(r)?.bounds() };
    if matches!(op, 2 | 5) { r.n()?; }
    let far = if matches!(op, 1 | 2 | 6) { 0.0 } else { frame::stroke_reach(&p) };
    Some(b.with_outset((far, far)))
}

enum Fill { Ink(Color), Brush(String) }
/// page: all of it; at_page: how the page lies there
fn fill(r: &mut Reader, page: Rect, at_page: &Matrix) -> Option<Fill> {
    let kind = r.n()? as i32;
    let at = match kind { 0 => return Some(Fill::Ink(color(r.n()?))), 1 => r.take(4)?, 2 => r.take(3)?, 3 => r.take(5)?, 4 => r.take(8)?, _ => return None };
    let n = r.n()? as usize;
    let mut stops: Vec<(f32, Color)> = r.take(n.checked_mul(2)?)?.chunks_exact(2).map(|s| (s[0] as f32, color(s[1]))).collect();
    let last = stops.last()?.1;
    let nowhere = match kind { 1 | 3 => at[..2] == at[2..4], 2 => at[2] <= 0.0, _ => at[2] <= 0.0 || at[3] <= 0.0 };
    if stops.len() < 2 || nowhere { return Some(Fill::Ink(last)) }
    // Readers of XPS do not agree on rings whose focus is not their middle, so these are told one by one, as in a PDF
    let (mut at, mut spread) = (at.to_vec(), at.last().filter(|_| kind > 2).map_or(0, |v| *v as i32));
    if kind == 4 && spread > 0 {
        let mut m = *at_page;
        m.pre_translate(point(at[0], at[1])).pre_rotate(at[4] as f32, None).pre_scale((at[2] as f32, at[3] as f32), None);
        if let Some(back) = m.invert() {
            let focus = point(at[5], at[6]);
            let rings = frame::rings_over(focus, page, &back);
            let (ps, cs): (Vec<f32>, Vec<Color>) = stops.iter().copied().unzip();
            let (ps, cs) = frame::ringed(&ps, &cs, rings as usize, spread == 2);
            stops = ps.into_iter().zip(cs).collect();
            // the last ring: its middle is (1 - k) times the focus, which is then at the same place in it as in the first
            let k = rings as f64;
            let middle = Matrix::rotate_deg(at[4] as f32).map_point(point(at[5] * (1.0 - k) * at[2], at[6] * (1.0 - k) * at[3]));
            at = vec![at[0] + middle.x as f64, at[1] + middle.y as f64, at[2] * k, at[3] * k, at[4], at[5], at[6], 0.0];
            spread = 0;
        }
    }
    let told: String = stops.iter().map(|(p, c)| format!("<GradientStop Color=\"{}\" Offset=\"{}\"/>", ink(*c), num(*p))).collect();
    let two = |x: f64, y: f64| format!("{},{}", num(x as f32), num(y as f32));
    let spread = match spread { 0 => "", 1 => " SpreadMethod=\"Repeat\"", 2 => " SpreadMethod=\"Reflect\"", _ => return None };
    let round = |rx: f64, ry: f64, from: String| format!("Center=\"{}\" GradientOrigin=\"{from}\" RadiusX=\"{}\" RadiusY=\"{}\"", two(at[0], at[1]), num(rx as f32), num(ry as f32));
    let (name, place) = match kind {
        1 | 3 => ("LinearGradientBrush", format!("StartPoint=\"{}\" EndPoint=\"{}\"", two(at[0], at[1]), two(at[2], at[3]))),
        2 => ("RadialGradientBrush", round(at[2], at[2], two(at[0], at[1]))),
        _ => {
            let place = round(at[2], at[3], two(at[0] + at[5] * at[2], at[1] + at[6] * at[3]));
            let turn = Matrix::rotate_deg_pivot(at[4] as f32, point(at[0], at[1]));
            ("RadialGradientBrush", if at[4] == 0.0 { place } else { format!("{place} Transform=\"{}\"", six(&turn)) })
        }
    };
    Some(Fill::Brush(format!("<{name} MappingMode=\"Absolute\"{spread} {place}><{name}.GradientStops>{told}</{name}.GradientStops></{name}>")))
}
/// A matrix, as XPS has one
fn six(m: &Matrix) -> String { [m.scale_x(), m.skew_y(), m.skew_x(), m.scale_y(), m.translate_x(), m.translate_y()].map(num).join(",") }
fn rounded(b: Rect, q: f32) -> Path { if q > 0.0 { Path::rrect(RRect::new_rect_xy(b, q, q), None) } else { Path::rect(b, None) } }
fn ink(c: Color) -> String { format!("#{:02X}{:02X}{:02X}{:02X}", c.a(), c.r(), c.g(), c.b()) }
/// A number with no more figures than it needs, and never an exponent.
fn num(v: f32) -> String {
    if !v.is_finite() { return "0".into() }
    let s = format!("{v:.4}");
    let s = s.trim_end_matches('0').trim_end_matches('.');
    if s == "-0" { "0".into() } else { s.into() }
}
/// Text in an attribute. What XML has no way to write becomes a space.
fn text(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    for c in s.chars() {
        match c {
            '&' => out.push_str("&amp;"), '<' => out.push_str("&lt;"), '>' => out.push_str("&gt;"), '"' => out.push_str("&quot;"),
            '\0'..='\u{1F}' | '\u{FFFE}' | '\u{FFFF}' => out.push(' '),
            c => out.push(c),
        }
    }
    out
}
fn data(path: &Path) -> String {
    let mut out = String::from(if matches!(path.fill_type(), PathFillType::EvenOdd | PathFillType::InverseEvenOdd) { "F0" } else { "F1" });
    let mut say = |verb: char, ps: &[Point]| {
        out.push(verb);
        for (n, p) in ps.iter().enumerate() { let _ = write!(out, "{}{},{}", if n > 0 { " " } else { "" }, num(p.x), num(p.y)); }
    };
    for step in path.iter() {
        let ps = step.points();
        match step.verb() {
            PathVerb::Move => say('M', &ps[..1]),
            PathVerb::Line => say('L', &ps[1..2]),
            PathVerb::Quad => say('Q', &ps[1..3]),
            PathVerb::Cubic => say('C', &ps[1..4]),
            PathVerb::Conic => {
                let mut quads = [Point::default(); 9];
                let n = Path::convert_conic_to_quads(ps[0], ps[1], ps[2], step.conic_weight(), &mut quads, 2).unwrap_or(0);
                for q in quads[1..1 + 2 * n].chunks_exact(2) { say('Q', q) }
            }
            PathVerb::Close => say('Z', &[]),
        }
    }
    out
}

// ---- the file --------------------------------------------------------------------------------------------------

/// A ZIP file of parts that are stored as they are. out: what is not taken yet; gone: how many bytes were
#[derive(Default)]
struct Zip { out: Vec<u8>, gone: usize, listed: Vec<u8>, count: u16 }
impl Zip {
    fn add(&mut self, name: &str, bytes: &[u8]) {
        let at = (self.gone + self.out.len()) as u32;
        // what both of a part's headers say: the version it takes, no flags, stored, 1 January 1980, its sum and sizes, and its name's length
        let mut said = Vec::new();
        for v in [20u16, 0, 0, 0, 0x21] { said.extend(v.to_le_bytes()) }
        for v in [crc32(bytes), bytes.len() as u32, bytes.len() as u32] { said.extend(v.to_le_bytes()) }
        said.extend((name.len() as u16).to_le_bytes());
        said.extend([0, 0]);
        self.out.extend(b"PK\x03\x04"); self.out.extend(&said); self.out.extend(name.as_bytes()); self.out.extend(bytes);
        self.listed.extend(b"PK\x01\x02\x14\x00"); self.listed.extend(&said); self.listed.extend([0; 10]); self.listed.extend(at.to_le_bytes()); self.listed.extend(name.as_bytes());
        self.count += 1;
    }
    fn taken(&mut self) -> Vec<u8> { self.gone += self.out.len(); std::mem::take(&mut self.out) }
    fn end(mut self) -> Vec<u8> {
        let at = (self.gone + self.out.len()) as u32;
        self.out.extend(&self.listed);
        self.out.extend(b"PK\x05\x06\x00\x00\x00\x00");
        for v in [self.count, self.count] { self.out.extend(v.to_le_bytes()) }
        for v in [self.listed.len() as u32, at] { self.out.extend(v.to_le_bytes()) }
        self.out.extend([0, 0]);
        self.out
    }
}
fn crc32(bytes: &[u8]) -> u32 {
    const TABLE: [u32; 256] = {
        let mut t = [0u32; 256];
        let mut n = 0;
        while n < 256 {
            let (mut c, mut k) = (n as u32, 0);
            while k < 8 { c = if c & 1 != 0 { 0xEDB8_8320 ^ (c >> 1) } else { c >> 1 }; k += 1 }
            t[n] = c;
            n += 1;
        }
        t
    };
    !bytes.iter().fold(!0u32, |c, b| TABLE[((c ^ *b as u32) & 0xFF) as usize] ^ (c >> 8))
}
