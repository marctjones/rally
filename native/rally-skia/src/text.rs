//! Shaped paragraphs. Shaping knows no colour for text that is all of one: what draws it says, so one shaping serves a
//! label in every colour. A run with a colour of its own keeps it.
//!
//! A run is RUN words: bytes of text, size, weight, bytes of its families (which follow one another in a string of their
//! own: names with commas between them, the one to prefer first, then, when it asks for OpenType features, a NUL and those, as
//! tnum=1,liga=0), flags (1 underlined, 2 slanted, 4 struck through, 8 a box, 16 the underline is a wave), colour (0xAARRGGBB, or
//! -1: the drawing's), for a box its width, ascent and descent, then how far above the line's baseline the run stands, or below it when
//! under 0, and the colour of its underline, -1 for the run's own. A box is room for something else; its text is one U+FFFC.
//!
//! Lines are told as: how many, whether the paragraph is right to left, then for each from and to (characters, as Racket
//! counts them), x, top, width, height, baseline. Clusters as 6 words each, in the order they are drawn: line, from, to,
//! x, width, whether it is right to left.
//!
//! Justified text is laid out as any other, and then the spaces of each line that wraps are made wider (Shaped::justify), so it
//! wraps where the same text does at its start. Skia can justify too, but it leaves out the spaces a line starts with, takes a
//! tab for a space, and tells only some of its callers where the letters went.
use skia_safe::{font_style, textlayout::*, Data, Font, FontMgr, FontStyle, Path, PathBuilder, Point, Rect, TextBlob, TextBlobBuilder};
use skia_safe::shaper::{run_handler::{Buffer, RunInfo}, Feature, RunHandler, Shaper};
use crate::stops::{Row, Stop, Stops};
use std::{cell::RefCell, collections::HashMap, ops::Range, panic, rc::Rc};

pub const RUN: usize = 11;
/// Fonts for characters that ask for their colour form.
const EMOJI: [&str; 3] = ["Apple Color Emoji", "Segoe UI Emoji", "Noto Color Emoji"];
/// Fonts that have signs in the text's own colour, for characters that are text unless they ask for their colour form: macOS's, Windows' and Linux's.
/// They come after the text's own fonts and before the system's search, which on macOS and Linux finds the emoji font first.
const SIGNS: [&str; 10] = ["Arial Unicode MS", "Menlo", "Apple Symbols", "Zapf Dingbats", "Segoe UI Symbol",
    "DejaVu Sans", "Noto Sans Symbols2", "Noto Sans Symbols 2", "Noto Sans Symbols", "FreeSerif"];
/// The characters beyond ASCII with Emoji=Yes and Emoji_Presentation=No (Unicode 15.0, emoji-data.txt; UTS #51), as ranges with both ends.
const TEXT_SIGNS: &[(u32, u32)] = &[
    (0xA9, 0xA9), (0xAE, 0xAE), (0x203C, 0x203C), (0x2049, 0x2049), (0x2122, 0x2122), (0x2139, 0x2139), (0x2194, 0x2199), (0x21A9, 0x21AA),
    (0x2328, 0x2328), (0x23CF, 0x23CF), (0x23ED, 0x23EF), (0x23F1, 0x23F2), (0x23F8, 0x23FA), (0x24C2, 0x24C2), (0x25AA, 0x25AB), (0x25B6, 0x25B6),
    (0x25C0, 0x25C0), (0x25FB, 0x25FC), (0x2600, 0x2604), (0x260E, 0x260E), (0x2611, 0x2611), (0x2618, 0x2618), (0x261D, 0x261D), (0x2620, 0x2620),
    (0x2622, 0x2623), (0x2626, 0x2626), (0x262A, 0x262A), (0x262E, 0x262F), (0x2638, 0x263A), (0x2640, 0x2640), (0x2642, 0x2642), (0x265F, 0x2660),
    (0x2663, 0x2663), (0x2665, 0x2666), (0x2668, 0x2668), (0x267B, 0x267B), (0x267E, 0x267E), (0x2692, 0x2692), (0x2694, 0x2697), (0x2699, 0x2699),
    (0x269B, 0x269C), (0x26A0, 0x26A0), (0x26A7, 0x26A7), (0x26B0, 0x26B1), (0x26C8, 0x26C8), (0x26CF, 0x26CF), (0x26D1, 0x26D1), (0x26D3, 0x26D3),
    (0x26E9, 0x26E9), (0x26F0, 0x26F1), (0x26F4, 0x26F4), (0x26F7, 0x26F9), (0x2702, 0x2702), (0x2708, 0x2709), (0x270C, 0x270D), (0x270F, 0x270F),
    (0x2712, 0x2712), (0x2714, 0x2714), (0x2716, 0x2716), (0x271D, 0x271D), (0x2721, 0x2721), (0x2733, 0x2734), (0x2744, 0x2744), (0x2747, 0x2747),
    (0x2763, 0x2764), (0x27A1, 0x27A1), (0x2934, 0x2935), (0x2B05, 0x2B07), (0x3030, 0x3030), (0x303D, 0x303D), (0x3297, 0x3297), (0x3299, 0x3299),
    (0x1F170, 0x1F171), (0x1F17E, 0x1F17F), (0x1F202, 0x1F202), (0x1F237, 0x1F237), (0x1F321, 0x1F321), (0x1F324, 0x1F32C), (0x1F336, 0x1F336),
    (0x1F37D, 0x1F37D), (0x1F396, 0x1F397), (0x1F399, 0x1F39B), (0x1F39E, 0x1F39F), (0x1F3CB, 0x1F3CE), (0x1F3D4, 0x1F3DF), (0x1F3F3, 0x1F3F3),
    (0x1F3F5, 0x1F3F5), (0x1F3F7, 0x1F3F7), (0x1F43F, 0x1F43F), (0x1F441, 0x1F441), (0x1F4FD, 0x1F4FD), (0x1F549, 0x1F54A), (0x1F56F, 0x1F570),
    (0x1F573, 0x1F579), (0x1F587, 0x1F587), (0x1F58A, 0x1F58D), (0x1F590, 0x1F590), (0x1F5A5, 0x1F5A5), (0x1F5A8, 0x1F5A8), (0x1F5B1, 0x1F5B2),
    (0x1F5BC, 0x1F5BC), (0x1F5C2, 0x1F5C4), (0x1F5D1, 0x1F5D3), (0x1F5DC, 0x1F5DE), (0x1F5E1, 0x1F5E1), (0x1F5E3, 0x1F5E3), (0x1F5E8, 0x1F5E8),
    (0x1F5EF, 0x1F5EF), (0x1F5F3, 0x1F5F3), (0x1F5FA, 0x1F5FA), (0x1F6CB, 0x1F6CB), (0x1F6CD, 0x1F6CF), (0x1F6E0, 0x1F6E5), (0x1F6E9, 0x1F6E9),
    (0x1F6F0, 0x1F6F0), (0x1F6F3, 0x1F6F3),
];

/// system: the manager of the fonts that are installed, made once, since that takes most of the time that registering a font does.
/// looks: what short labels are shaped with (Look), by family and features, size, weight and flags; None for a look that takes a paragraph.
pub struct Fonts { all: FontCollection, own: TypefaceFontProvider, system: FontMgr, shaper: Option<Shaper>, looks: RefCell<HashMap<LookKey, Option<Rc<Look>>>> }
type LookKey = (String, u64, u64, u64);
/// The one font that a look has every printable ASCII character in, with its features, how high a line of it is, where its baseline is told
/// to be, and where its glyphs are drawn, which is not always the same.
struct Look { font: Font, features: Vec<Feature>, height: f64, baseline: f64, drawn: f32 }
/// So many looks are kept: a size that is animated makes a new one each frame.
const MOST_LOOKS: usize = 256;
impl Fonts {
    pub fn new() -> Fonts {
        let mut all = FontCollection::new();
        let system = FontMgr::new();
        all.set_default_font_manager(system.clone(), None);
        let own = TypefaceFontProvider::new();
        all.set_asset_font_manager(Some(own.clone().into()));
        Fonts { all, own, system, shaper: skia_safe::shapers::hb::shape_dont_wrap_or_reorder(None), looks: RefCell::default() }
    }
    pub fn names(&self) -> Vec<String> {
        let mut all: Vec<String> = self.system.family_names().chain(self.own.family_names()).collect();
        all.sort_unstable();
        all.dedup();
        all
    }
    pub fn add(&mut self, bytes: &[u8], family: &str) -> Result<(), String> {
        let face = self.system.new_from_data(Data::new_copy(bytes), None).ok_or("not a font Skia reads")?;
        self.own.register_typeface(face, Some(family));
        self.all.clear_caches();
        self.looks.borrow_mut().clear();
        Ok(())
    }
}

impl Fonts {
    /// What a run's labels are shaped with, asked of a paragraph that holds every printable ASCII character.
    fn look(&self, run: &[f64], families: &str) -> Option<Rc<Look>> {
        let key = (families.to_string(), run[1].to_bits(), run[2].to_bits(), run[4].to_bits());
        if let Some(look) = self.looks.borrow().get(&key) { return look.clone() }
        let look = self.find_look(run, families).map(Rc::new);
        let mut looks = self.looks.borrow_mut();
        if looks.len() >= MOST_LOOKS { looks.clear() }
        looks.insert(key, look.clone());
        look
    }
    fn find_look(&self, run: &[f64], families: &str) -> Option<Look> {
        let all: String = (b'!'..=b'~').map(char::from).collect();
        let mut run = run.to_vec();
        run[0] = all.len() as f64;
        let mut sample = Shaped::long(self, all.as_bytes(), &run, families.as_bytes(), -1.0, 0.0, 0, false).ok()?;
        let [Piece { mark: Mark::Glyphs(glyphs), .. }] = &sample.glyph_pieces(self).ok()?[..] else { return None };
        if glyphs.ids.contains(&0) || glyphs.font.unichar_to_glyph(' ' as i32) == 0 { return None }
        let features = families.split_once('\0').map_or("", |f| f.1).split(',').filter_map(|f| f.rsplit_once('='))
            .map(|(tag, value)| { let t: [u8; 4] = tag.as_bytes().try_into().ok()?; Some(Feature { tag: u32::from_be_bytes(t), value: value.parse().unwrap_or(0), start: 0, end: usize::MAX }) })
            .collect::<Option<Vec<_>>>()?;
        let line = sample.lines.first()?;
        Some(Look { font: glyphs.font.clone(), features, height: line.height, baseline: line.baseline, drawn: glyphs.places.first()?.y })
    }
}

/// shift: how far to the right of x Skia puts what the line holds (Part::unshift).
struct Line { from: usize, to: usize, x: f64, top: f64, width: f64, height: f64, baseline: f64, spaces: Vec<Space>, shift: f64, hyphen: Option<Hyphen> }
/// The hyphen drawn where a line ends at a soft one (U+00AD): the byte of that, and the glyph. It stands for the character, whose own
/// glyph has no width and is left out.
#[derive(Clone, Copy)]
struct Hyphen { at: usize, glyph: u16, width: f64 }
impl Line { fn leaves_out(&self, at: usize, glyph: u16) -> bool { self.hyphen.is_some_and(|h| h.at == at && h.glyph != glyph) } }
/// White space a line ends in, which Skia neither draws nor counts in the line's width: the byte it is at, and its place.
struct Space { at: usize, x: f64, width: f64 }
/// A tab: the byte it is at, how wide a space is in its font, and how much wider than that it is.
struct Tab { at: usize, space: f64, wider: f64 }
/// Something the caret passes: its line, the byte it starts at, x, width, and whether it is right to left.
type Cluster = (usize, usize, f64, f64, bool);
struct Style { bytes: Range<usize>, flags: u32, ink: Option<u32>, raised: f32, under: Option<u32> }
pub enum Mark<G> { Glyphs(G), Bar(Rect), Wave(Path, f32) }
/// Something to draw, of one line, where it is in the paragraph, in a colour of its own or in the drawing's. G: what its glyphs are, a blob
/// for a canvas, or the glyphs themselves (Glyphs) for what is written without one. at: the byte of the text that it starts at.
pub struct Piece<G = TextBlob> { pub line: usize, pub at: usize, pub ink: Option<u32>, pub mark: Mark<G> }
/// Glyphs of one font and one colour, in the order they are drawn: each with its place in the paragraph and the byte of `text` that its
/// cluster starts at. text: what they stand for.
pub struct Glyphs { pub font: Font, pub ids: Vec<u16>, pub places: Vec<Point>, pub starts: Vec<usize>, pub text: String }
impl Glyphs {
    /// They carry the text they stand for: a PDF is searched by it, and a joined Arabic letter's glyph alone does not say its letter.
    fn blob(self) -> Option<TextBlob> {
        let mut b = TextBlobBuilder::new();
        let (ids, places, text, starts) = b.alloc_run_text_pos(&self.font, self.ids.len(), self.text.len(), None);
        text.copy_from_slice(self.text.as_bytes());
        ids.copy_from_slice(&self.ids);
        places.copy_from_slice(&self.places);
        for (to, s) in starts.iter_mut().zip(&self.starts) { *to = *s as u32 }
        b.make()
    }
}
/// Skia knows no indent. A paragraph with one is laid out as two where it wraps: its first line at one width, and the text after
/// that line at another. This is a paragraph of Skia's and what it stands for: the bytes of the text it starts at and that count
/// in it, the first of its lines, and where it is.
struct Part { para: Paragraph, from: usize, to: usize, line: usize, lines: usize, x: f64, y: f64 }
pub struct Shaped { parts: Vec<Part>, text: String, styles: Vec<Style>, boxes: Vec<usize>, rtl: bool, lines: Vec<Line>, pieces: Option<Vec<Piece>>, justified: Option<Justified>, asked: Option<Asked>, stops: Option<Stops> }
/// What a paragraph was made from, for laying it out again. Skia's takes many times the room of the glyphs drawn from it (8 KB for a label), and a caller
/// that sees only an id cannot know that. So the parts go as soon as the pieces are cut, and come back while clusters are read.
struct Asked { runs: Vec<f64>, families: String, width: f64, indent: f64, direction: i32 }
/// What the lines of justified text hold, and for a line and the byte a cluster starts at how far it was moved and how much it was widened.
struct Justified { clusters: Vec<Cluster>, moves: HashMap<(usize, usize), (f64, f64)> }

/// Takes the glyphs of a text that is one run, as Skia's shaper tells them.
#[derive(Default)]
struct Label { ids: Vec<u16>, places: Vec<Point>, starts: Vec<u32>, runs: usize, width: f32 }
impl RunHandler for Label {
    fn begin_line(&mut self) {}
    fn run_info(&mut self, _: &RunInfo) {}
    fn commit_run_info(&mut self) {}
    fn run_buffer(&mut self, i: &RunInfo) -> Buffer<'_> {
        let n = i.glyph_count;
        (self.ids, self.places, self.starts) = (vec![0; n], vec![Point::default(); n], vec![0; n]);
        self.runs += 1;
        self.width += i.advance.x;
        let mut to = Buffer::new(&mut self.ids, &mut self.places, None);
        to.clusters = Some(&mut self.starts);
        to
    }
    fn commit_run_buffer(&mut self, _: &RunInfo) {}
    fn commit_line(&mut self) {}
}

impl Shaped {
    /// A label, or any other text (long). A paragraph finds out about directions, places to break and fonts, which takes three times as
    /// long as the shaping: one line of plain ASCII in a font that has all of it needs none of that, and the same shaper gives the same glyphs.
    pub fn new(fonts: &Fonts, bytes: &[u8], runs: &[f64], families: &[u8], width: f64, indent: f64, direction: i32, justify: bool) -> Result<Shaped, String> {
        match Shaped::label(fonts, bytes, runs, families, width, indent, direction) {
            Some(label) => Ok(label),
            None => Shaped::long(fonts, bytes, runs, families, width, indent, direction, justify),
        }
    }
    /// The glyphs of a text that is a label, with what it is shaped with. -> None for a text that takes a paragraph
    fn label_glyphs<'a>(fonts: &Fonts, bytes: &'a [u8], runs: &[f64], families: &'a [u8], width: f64, indent: f64, direction: i32) -> Option<(Label, Rc<Look>, &'a str, &'a str)> {
        let simple = runs.len() == RUN && runs[0] as usize == bytes.len() && (runs[4] as u32) & !2 == 0 && runs[9] == 0.0
            && width < 0.0 && indent == 0.0 && direction != 1
            && bytes.last().is_some_and(|b| *b != b' ') && bytes.len() <= MOST_GLYPHS / 2 && bytes.iter().all(|b| (b' '..=b'~').contains(b));
        if !simple { return None }
        let (text, families) = (std::str::from_utf8(bytes).ok()?, std::str::from_utf8(families).ok()?);
        let look = fonts.look(runs, families)?;
        let n = text.len();
        let mut label = Label::default();
        fonts.shaper.as_ref()?.shape_with_iterators_and_features(
            text, &mut Shaper::new_trivial_font_run_iterator(&look.font, n), &mut skia_safe::shapers::primitive::trivial_bidi_run_iterator(0, n),
            &mut Shaper::new_hb_icu_script_run_iterator(text), &mut Shaper::new_trivial_language_run_iterator("en", n), &look.features, f32::INFINITY, &mut label);
        if label.runs != 1 { return None }
        Some((label, look, text, families))
    }
    /// The clusters of a label, as a paragraph of the same text has them: asked of the shaper again, which costs a third of laying
    /// the paragraph out. -> None for a text that is no label
    fn label_clusters(&self, fonts: &Fonts) -> Option<Vec<(usize, Stop)>> {
        let a = self.asked.as_ref().filter(|_| self.parts.is_empty() && self.justified.is_none())?;
        let (label, ..) = Shaped::label_glyphs(fonts, self.text.as_bytes(), &a.runs, a.families.as_bytes(), a.width, a.indent, a.direction)?;
        let end = self.lines.first()?.to;
        let mut all: Vec<Stop> = Vec::with_capacity(label.ids.len());
        for g in 0..label.ids.len() {
            let pen = label.places[g].x;
            let next = label.places.get(g + 1).map_or(label.width, |p| p.x);
            let (from, w) = (label.starts[g] as usize, (next - pen) as f64);
            match all.last_mut() {
                Some(c) if c.from == from => c.w += w,      // a letter and its mark
                _ => all.push(Stop { from, to: end, x: pen as f64, w, rtl: false }),
            }
        }
        let mut starts: Vec<usize> = all.iter().map(|c| c.from).collect();
        starts.sort_unstable();
        for c in &mut all { c.to = starts.get(starts.partition_point(|s| *s <= c.from)).copied().unwrap_or(usize::MAX).min(end).max(c.from) }
        let place = |c: &Stop| (c.x * 64.0).round() as i64;
        all.sort_by(|a, b| place(a).cmp(&place(b)).then(a.from.cmp(&b.from)));
        Some(all.into_iter().map(|c| (0, c)).collect())
    }
    /// -> None for a text that takes a paragraph
    fn label(fonts: &Fonts, bytes: &[u8], runs: &[f64], families: &[u8], width: f64, indent: f64, direction: i32) -> Option<Shaped> {
        let (mut label, look, text, families) = Shaped::label_glyphs(fonts, bytes, runs, families, width, indent, direction)?;
        let n = text.len();
        let ink = (runs[5] >= 0.0).then_some(runs[5] as u32);
        for p in &mut label.places { p.y += look.drawn }
        let glyphs = Glyphs { font: look.font.clone(), ids: label.ids, places: label.places, starts: label.starts.iter().map(|s| *s as usize).collect(), text: text.to_string() };
        let line = Line { from: 0, to: n, x: 0.0, top: 0.0, width: label.width as f64, height: look.height, baseline: look.baseline, spaces: Vec::new(), shift: 0.0, hyphen: None };
        Some(Shaped {
            parts: Vec::new(), text: text.to_string(), styles: vec![Style { bytes: 0..n, flags: runs[4] as u32, ink, raised: 0.0, under: None }], boxes: Vec::new(), rtl: false, lines: vec![line],
            pieces: Some(glyphs.blob().map(|b| Piece { line: 0, at: 0, ink, mark: Mark::Glyphs(b) }).into_iter().collect()), justified: None,
            asked: Some(Asked { runs: runs.to_vec(), families: families.to_string(), width, indent, direction }), stops: None,
        })
    }
    fn long(fonts: &Fonts, bytes: &[u8], runs: &[f64], families: &[u8], width: f64, indent: f64, direction: i32, justify: bool) -> Result<Shaped, String> {
        let text = std::str::from_utf8(bytes).map_err(|e| e.to_string())?.to_string();
        let families = std::str::from_utf8(families).map_err(|e| e.to_string())?;
        // the direction of the first letter that has one, as Pango finds it
        let rtl = match direction { 0 => false, 1 => true, _ => unicode_bidi::get_base_direction(text.as_str()) == unicode_bidi::Direction::Rtl };
        let mut ps = ParagraphStyle::new();
        ps.set_apply_rounding_hack(false);     // or a line is as wide as whole units
        // with no width there is no right edge to set right-to-left text against
        if width < 0.0 { ps.set_text_align(TextAlign::Left); }
        ps.set_replace_tab_characters(true);     // to spaces, once lines may break at them: a font's own tab has any width, or none
        ps.set_letter_spacing_by_css_spec(true);     // or a tab beside Arabic text cannot be made wider
        ps.set_render_soft_hyphens(true);     // a word divided at one (U+00AD) shows it
        ps.set_text_direction(if rtl { TextDirection::RTL } else { TextDirection::LTR });
        if let Some(r) = runs.first_chunk::<RUN>() {     // the height of a paragraph with no text
            ps.set_text_style(&style(r, families.get(..r[3] as usize).ok_or("a family's name runs past the end")?, Form::Any));
        }
        let (mut at, mut fam) = (0usize, 0usize);
        let (mut styles, mut boxes, mut told) = (Vec::new(), Vec::new(), Vec::new());
        for r in runs.chunks_exact(RUN) {
            let part = text.get(at..at.saturating_add(r[0] as usize)).ok_or("a run ends past the text, or inside a character")?;
            let family = families.get(fam..fam.saturating_add(r[3] as usize)).ok_or("a family's name runs past the end")?;
            let flags = r[4] as u32;
            if flags & 8 != 0 {
                if part != "\u{FFFC}" { return Err("a box's text is one U+FFFC".into()) }
                boxes.push(at);
            }
            told.push((r, family));
            styles.push(Style { bytes: at..at + part.len(), flags, ink: (r[5] >= 0.0).then_some(r[5] as u32), raised: r[9] as f32, under: (r[10] >= 0.0).then_some(r[10] as u32) });
            at += part.len();
            fam += family.len();
        }
        if at != text.len() { return Err("text with no run".into()) }
        // the text from a byte on, laid out in a width, or in none below 0; tabs: the byte of each tab, and what it is wider than
        // a space by, which Skia is told as the space between letters
        let lay = |from: usize, width: f64, tabs: &[Tab]| {
            let mut b = ParagraphBuilder::new(&ps, fonts.all.clone());
            for ((r, family), Style { bytes, flags, .. }) in told.iter().zip(&styles).filter(|(_, s)| s.bytes.end > from) {
                if flags & 8 != 0 {
                    b.push_style(&style(r, family, Form::Any));
                    b.add_placeholder(&PlaceholderStyle::new(r[6] as f32, (r[7] + r[8]) as f32, PlaceholderAlignment::Baseline, TextBaseline::Alphabetic, r[7] as f32));
                    b.pop();
                } else {
                    let mut at = bytes.start.max(from);
                    for part in text[at..bytes.end].split_inclusive('\t') {
                        let letters = part.trim_end_matches('\t');
                        for (piece, form) in by_form(letters) { b.push_style(&style(r, family, form)); b.add_text(piece); b.pop(); }
                        at += part.len();
                        if letters.len() < part.len() {
                            let wider = tabs.binary_search_by_key(&(at - 1), |t| t.at).map_or(0.0, |t| tabs[t].wider);
                            b.push_style(style(r, family, Form::Any).set_letter_spacing(wider as f32));
                            b.add_text("\t");
                            b.pop();
                        }
                    }
                }
            }
            let mut para = b.build();
            para.layout(if width < 0.0 { f32::INFINITY } else { width as f32 });
            para
        };
        // an indent moves left-to-right lines; right-to-left ones it makes end sooner, at their right edge
        let (units, bytes_of) = (Units::new(&text), Bytes::new(&text));
        let (first, others) = (indent.max(0.0), (-indent).max(0.0));
        let within = |by: f64| if width < 0.0 { width } else { (width - by).max(0.0) };
        let shift = |by: f64| if rtl { 0.0 } else { by };
        let place = |tabs: &[Tab]| {
            let mut parts = vec![Part { para: lay(0, within(first), tabs), from: 0, to: text.len(), line: 0, lines: usize::MAX, x: shift(first), y: 0.0 }];
            let mut lines: Vec<Line> = Vec::new();
            add_lines(&mut lines, &mut parts[0], 0, &units, &text, &bytes_of, &styles, rtl, within(first));
            if indent != 0.0 && lines.len() > 1 {
                let (next, y) = (lines[1].from, lines[1].top);
                let from = bytes_of.of_char(next);
                lines.truncate(1);
                (parts[0].to, parts[0].lines) = (from, 1);
                parts.push(Part { para: lay(from, within(others), tabs), from, to: text.len(), line: 1, lines: usize::MAX, x: shift(others), y });
                add_lines(&mut lines, &mut parts[1], units.of_char(next), &units, &text, &bytes_of, &styles, rtl, within(others));
            }
            if text.contains('\t') { for part in &mut parts { part.unshift(&mut lines, rtl) } }
            (parts, lines)
        };
        let mut tabs: Vec<Tab> = text.match_indices('\t').map(|(at, _)| Tab { at, space: 0.0, wider: 0.0 }).collect();
        let (mut parts, mut lines) = place(&tabs);
        if !tabs.is_empty() {
            for t in &mut tabs {
                let part = parts.iter().rfind(|p| p.from <= t.at).unwrap_or(&parts[0]);
                t.space = part.para.get_glyph_cluster_at(t.at - part.from).map_or(0.0, |c| c.bounds.width() as f64);
            }
            // A tab's width is from where it starts on its line to the next stop, and where the line ends follows from that. Each
            // time round at least one more line is as it will stay.
            for _ in 0..text.len() + 2 {
                if !stop_tabs(&mut tabs, &clusters(&mut parts, &lines, &text, &boxes, rtl)) { break }
                (parts, lines) = place(&tabs);
            }
        }
        // Skia tells no line of a paragraph with no text. It has one, the line of a space with no width: the paragraph's own
        // baseline is a fraction off that of a line with text. That line is laid out from the left: one set against a right edge
        // that is nowhere is no line.
        if text.is_empty() {
            ps.set_text_align(TextAlign::Left);
            let mut b = ParagraphBuilder::new(&ps, fonts.all.clone());
            b.add_text(" ");
            let mut space = b.build();
            space.layout(f32::INFINITY);
            lines = space.get_line_metrics().iter().map(|l| Line { from: 0, to: 0, x: parts[0].x + if rtl { within(first).max(0.0) } else { 0.0 }, top: 0.0, width: 0.0, height: l.height, baseline: l.baseline, spaces: Vec::new(), shift: 0.0, hyphen: None }).collect();
        }
        let mut shaped = Shaped { parts, text, styles, boxes, rtl, lines, pieces: None, justified: None,
                                  asked: Some(Asked { runs: runs.to_vec(), families: families.to_string(), width, indent, direction }), stops: None };
        if justify && width >= 0.0 && shaped.lines.len() > 1 { shaped.justify(|line| within(if line == 0 { first } else { others })) }
        Ok(shaped)
    }

    /// Has each line that wraps, so neither the last nor one that a line break ends, fill its width (full, by line): what is free is shared among the spaces between its words, and
    /// the places after a Chinese or Japanese character, which has no spaces round it. The spaces it starts with stay as they are, and so does all
    /// up to its last tab, or that would be at no stop. A line with no such place stays at its start.
    fn justify(&mut self, full: impl Fn(usize) -> f64) {
        let mut all = clusters(&mut self.parts, &self.lines, &self.text, &self.boxes, self.rtl);
        let mut moves = HashMap::new();
        let last = self.lines.len() - 1;
        let breaks = |c: char| matches!(c, '\n' | '\r' | '\u{85}' | '\u{2028}' | '\u{2029}');
        let broken: Vec<usize> = self.text.chars().enumerate().filter(|c| breaks(c.1)).map(|c| c.0).collect();
        for held in all.chunk_by_mut(|a, b| a.0 == b.0) {
            let n = held[0].0;
            if n == last { break }
            if broken.iter().any(|at| self.lines[n].from <= *at && *at < self.lines[n + 1].from) { continue }
            let (l, char_of) = (&mut self.lines[n], |c: &Cluster| self.text[c.1..].chars().next().unwrap_or(' '));
            let ended: f64 = l.spaces.iter().map(|s| s.width).sum();
            let free = full(n) - (l.width - ended);
            let ends = |c: &Cluster| l.spaces.iter().any(|s| s.at == c.1);
            // where the text starts whose spaces count
            let start = held.iter().filter(|c| char_of(c) == '\t').map(|c| c.1 + 1).max().unwrap_or(0);
            let start = held.iter().filter(|c| c.1 >= start && !is_space(char_of(c)) && !ends(c)).map(|c| c.1).min().unwrap_or(usize::MAX);
            let words: Vec<usize> = (0..held.len()).filter(|i| !ends(&held[*i])).collect();
            let gaps: Vec<usize> = words.windows(2).filter(|w| {
                let (c, next) = (&held[w[0]], &held[w[1]]);
                c.1 >= start && next.1 >= start && (is_space(char_of(c)) || is_ideograph(char_of(c)) && !is_space(char_of(next)))
            }).map(|w| w[0]).collect();
            if free <= 0.0 || gaps.is_empty() { continue }
            let share = free / gaps.len() as f64;
            // right-to-left text stands at the right, and goes from there to the left edge
            let mut by = if self.rtl { -free } else { 0.0 };
            for i in words {
                let wider = if gaps.binary_search(&i).is_ok() { share } else { 0.0 };
                moves.insert((n, held[i].1), (by, wider));
                held[i].2 += by;
                held[i].3 += wider;
                by += wider;
            }
            // the spaces it ends in have no room left
            if self.rtl { l.x += ended - free }
            l.width = full(n);
            let edge = if self.rtl { l.x } else { l.x + l.width };
            for s in &mut l.spaces { (s.x, s.width) = (edge, 0.0) }
            for c in held.iter_mut().filter(|c| l.spaces.iter().any(|s| s.at == c.1)) { (c.2, c.3) = (edge, 0.0) }
        }
        self.justified = Some(Justified { clusters: all, moves });
    }

    /// Lines that do not fit in `out` are left out. -> the words all of them take
    pub fn tell_lines(&self, out: &mut [f64]) -> usize {
        let words = [self.lines.len() as f64, self.rtl as u8 as f64].into_iter()
            .chain(self.lines.iter().flat_map(|l| [l.from as f64, l.to as f64, l.x, l.top, l.width, l.height, l.baseline]));
        for (to, w) in out.iter_mut().zip(words) { *to = w }
        2 + 7 * self.lines.len()
    }
    /// Where a line's text starts: its left end and its baseline.
    pub fn origin(&self, line: usize) -> Option<(f64, f64)> { self.lines.get(line).map(|l| (l.x, l.baseline)) }

    /// Skia's paragraphs again, if they were let go of.
    fn lay_again(&mut self, fonts: &Fonts) -> Result<(), String> {
        if let (true, Some(a)) = (self.parts.is_empty(), &self.asked) {
            self.parts = Shaped::long(fonts, self.text.as_bytes(), &a.runs, a.families.as_bytes(), a.width, a.indent, a.direction, false)?.parts;
        }
        Ok(())
    }
    /// Lets go of Skia's paragraphs once nothing but clusters needs them.
    fn let_go(&mut self) { if self.pieces.is_some() && self.asked.is_some() { self.parts = Vec::new() } }
    /// Before a font is added: the same text might be laid out in other fonts then, so this keeps the paragraphs it has now.
    pub fn keep(&mut self, fonts: &Fonts) -> Result<(), String> {
        self.lay_again(fonts)?;
        self.asked = None;
        Ok(())
    }
    #[cfg(test)]
    pub fn holds_paragraph(&self) -> bool { !self.parts.is_empty() }

    pub fn tell_clusters(&mut self, fonts: &Fonts, out: &mut [f64]) -> Result<usize, String> {
        if self.justified.is_none() { self.lay_again(fonts)? }     // it keeps its clusters
        let words = self.read_clusters(out);
        self.let_go();
        Ok(words)
    }
    fn read_clusters(&mut self, out: &mut [f64]) -> usize {
        let all = self.clusters_by_character();
        for ((line, c), to) in all.iter().zip(out.chunks_exact_mut(6)) {
            to.copy_from_slice(&[*line as f64, c.from as f64, c.to as f64, c.x, c.w, c.rtl as u8 as f64]);
        }
        6 * all.len()
    }
    /// The clusters with the characters they start and end at, each with its line, in the order they are drawn.
    fn clusters_by_character(&mut self) -> Vec<(usize, Stop)> {
        let read;
        let all = match &self.justified {
            Some(j) => &j.clusters,
            None => { read = clusters(&mut self.parts, &self.lines, &self.text, &self.boxes, self.rtl); &read }
        };
        let mut starts: Vec<usize> = all.iter().map(|c| c.1).collect();
        starts.sort_unstable();
        // The character that each byte is of or in, so that a place takes one step to look up and not a count from the text's start.
        let chars: Option<Vec<u32>> = (!self.text.is_ascii()).then(|| {
            let mut n = 0;
            let mut at: Vec<u32> = self.text.bytes().map(|b| { if b & 0xC0 != 0x80 { n += 1 } n - 1 }).collect();
            at.push(n);
            at
        });
        let char_at = |byte: usize| chars.as_ref().map_or(byte, |at| at[byte] as usize);
        all.iter().map(|c| {
            let from = char_at(c.1);
            let next = starts.partition_point(|s| *s <= c.1);
            let to = starts.get(next).map(|b| char_at(*b)).unwrap_or(usize::MAX).min(self.lines[c.0].to).max(from);
            (c.0, Stop { from, to, x: c.2, w: c.3, rtl: c.4 })
        }).collect()
    }
    /// Where a caret can stand (stops.rs), worked out when it is first asked for and kept. -> them, and how many were made now
    pub fn stops(&mut self, fonts: &Fonts) -> Result<(&Stops, usize), String> {
        let mut made = 0;
        if self.stops.is_none() {
            let all = match self.label_clusters(fonts) {
                Some(all) => all,
                None => {
                    if self.justified.is_none() { self.lay_again(fonts)? }     // it keeps its clusters
                    let all = self.clusters_by_character();
                    self.let_go();
                    all
                }
            };
            let rows = self.lines.iter().map(|l| Row::new(l.from, l.to, l.x, l.top, l.height.max(0.0))).collect();
            // a width below 0 is none, as the caller of rs_clusters reads it
            let stops = Stops::new(&self.text, self.rtl, rows, all.into_iter().map(|(line, c)| (line, Stop { w: c.w.max(0.0), ..c })))?;
            made = stops.count();
            self.stops = Some(stops);
        }
        Ok((self.stops.as_ref().ok_or("no stops")?, made))
    }
    /// Lets go of the stops, which are made again when asked for.
    pub fn forget_stops(&mut self) { self.stops = None }

    /// What draws the paragraph, made when it is first drawn: text that is only measured does not pay for it.
    pub fn pieces(&mut self) -> &[Piece] {
        if self.pieces.is_none() {
            self.pieces = Some(cut(&mut self.parts, &self.lines, &self.text, &self.styles, self.justified.as_ref(), Glyphs::blob));
            self.let_go();
        }
        self.pieces.as_deref().unwrap_or(&[])
    }
    /// The pieces, if they have been cut
    pub fn cut_pieces(&self) -> &[Piece] { self.pieces.as_deref().unwrap_or(&[]) }
    /// The same with the glyphs themselves, which is much more to keep, so they are cut each time.
    pub fn glyph_pieces(&mut self, fonts: &Fonts) -> Result<Vec<Piece<Glyphs>>, String> {
        self.lay_again(fonts)?;
        let pieces = cut(&mut self.parts, &self.lines, &self.text, &self.styles, self.justified.as_ref(), Some);
        self.let_go();
        Ok(pieces)
    }
}
/// Skia counts a run's glyphs in 15 bits here, and one with more has a count that means nothing.
const MOST_GLYPHS: usize = 32_767;
/// f for each run a visitor of Skia's is told of. Skia calls it from C++, which a panic must not go through: it goes on when Skia is done.
fn walk<I>(visit: impl FnOnce(&mut dyn FnMut(I)), mut f: impl FnMut(I)) {
    let mut fault = None;
    visit(&mut |i| if fault.is_none() { fault = panic::catch_unwind(panic::AssertUnwindSafe(|| f(i))).err() });
    if let Some(p) = fault { panic::resume_unwind(p) }
}
impl Part {
    /// The runs of glyphs of the lines that count, each with its line in the whole paragraph.
    fn visit(&mut self, mut f: impl FnMut(usize, &paragraph::VisitorInfo)) {
        let (first, lines) = (self.line, self.lines);
        walk(|each| self.para.visit(|line, info| each((line, info))),
             |(line, info): (usize, Option<&paragraph::VisitorInfo>)| if let Some(i) = info { if line < lines && i.count() <= MOST_GLYPHS { f(first + line, i) } });
    }
    /// The same runs with what more Skia says of them, and boxes too.
    fn visit_more(&mut self, mut f: impl FnMut(usize, &paragraph::ExtendedVisitorInfo)) {
        let (first, lines) = (self.line, self.lines);
        walk(|each| self.para.extended_visit(|line, info| each((line, info))),
             |(line, info): (usize, Option<&paragraph::ExtendedVisitorInfo>)| if let Some(i) = info { if line < lines && i.count() <= MOST_GLYPHS { f(first + line, i) } });
    }
    /// Skia moves a line right by half of what its first letter is spaced by, though it puts all of the space after the letter. A
    /// tab is a letter with space here, so a line that starts with one would start inside the tab. This finds how far each is moved.
    fn unshift(&mut self, lines: &mut [Line], rtl: bool) {
        let dx = self.x;
        let mut left = vec![f64::INFINITY; lines.len()];
        self.visit_more(|line, i| if let Some(p) = i.positions().first() { left[line] = left[line].min(dx + (i.origin().x + p.x) as f64) });
        for (l, left) in lines.iter_mut().zip(left).filter(|(_, left)| left.is_finite()) {
            let spaces: f64 = if rtl { l.spaces.iter().map(|s| s.width).sum() } else { 0.0 };
            l.shift = left - l.x - spaces;
        }
    }
    /// The hyphens Skia adds, by line. One comes as a run of its own that says it is the soft hyphen's, at the end of the line: the last run
    /// that says so, or in a right-to-left paragraph the first.
    fn hyphens(&mut self, text: &str, rtl: bool) -> Vec<Option<Hyphen>> {
        let (from, first) = (self.from, self.line);
        let mut runs: Vec<Vec<Hyphen>> = vec![Vec::new(); self.para.line_number()];
        self.visit(|line, i| for (g, b) in i.glyphs().iter().zip(i.utf8_starts()) {
            let at = from + *b as usize;
            if text[at..].starts_with('\u{AD}') { runs[line - first].push(Hyphen { at, glyph: *g, width: (i.advance_x() - i.origin().x) as f64 }) }
        });
        runs.iter().map(|told| {
            let h = *if rtl { told.first() } else { told.last() }?;
            (told.iter().filter(|o| o.at == h.at).count() > 1).then_some(h)
        }).collect()
    }
    /// Where the pen is at each glyph, from its run's origin, in the order of visit: line, glyph, x. What visit tells is where
    /// the glyph is drawn, and a mark is drawn away from the pen, over a letter.
    fn pens(&mut self) -> Vec<(usize, u16, f32)> {
        let mut out = Vec::new();
        self.visit_more(|line, i| out.extend(i.glyphs().iter().zip(i.positions()).map(|(g, p)| (line, *g, p.x))));
        out
    }
}
/// A space between words, one that a line does not wrap at too.
fn is_space(c: char) -> bool { matches!(c, ' ' | '\u{A0}' | '\u{3000}') }
/// Chinese and Japanese characters and their punctuation. Korean puts spaces between words.
fn is_ideograph(c: char) -> bool { matches!(c, '\u{2E80}'..='\u{9FFF}' | '\u{F900}'..='\u{FAFF}' | '\u{FF00}'..='\u{FF60}' | '\u{20000}'..='\u{3FFFF}') }
/// What a paragraph's lines hold, each line's from left to right.
fn clusters(parts: &mut [Part], lines: &[Line], text: &str, boxes: &[usize], right_to_left: bool) -> Vec<Cluster> {
    let level = if right_to_left { unicode_bidi::Level::rtl() } else { unicode_bidi::Level::ltr() };
    let bidi = unicode_bidi::BidiInfo::new(text, Some(level));
    let rtl = |byte: usize| if text.as_bytes()[byte] == b'\t' { right_to_left } else { bidi.levels[byte].is_rtl() };
    // glyphs, boxes, and the spaces lines end in
    let mut all: Vec<Cluster> = Vec::new();
    for part in parts {
        let (from, dx, dy) = (part.from, part.x, part.y);
        let pens = part.pens();
        let mut told = 0;
        part.visit(|line, i| {
            let (gs, starts, x) = (i.glyphs(), i.utf8_starts(), i.origin().x);
            // the same glyphs come in the same order there, but for the boxes, which have none here
            told += pens[told..].windows(gs.len().max(1)).position(|w| w.iter().zip(gs).all(|(p, g)| p.0 == line && p.1 == *g)).unwrap_or(0);
            let ps = pens.get(told..told + gs.len()).unwrap_or(&[]);
            told += ps.len();
            let pen = |g: usize| ps.get(g).map_or_else(|| i.positions()[g].x, |p| p.2);     // where it is drawn, for want of better
            // positions are from the run's origin, and its advance is where it ends in the paragraph
            for g in 0..gs.len() {
                if lines[line].leaves_out(from + starts[g] as usize, gs[g]) { continue }
                let next = if g + 1 < gs.len() { pen(g + 1) } else { i.advance_x() - x };
                let (byte, left, w) = (from + starts[g] as usize, dx - lines[line].shift + (x + pen(g)) as f64, (next - pen(g)) as f64);
                match all.last_mut() {
                    Some(c) if c.0 == line && c.1 == byte => c.3 += w,      // a letter and its mark
                    _ => all.push((line, byte, left, w, rtl(byte))),
                }
            }
        });
        for (b, at) in part.para.get_rects_for_placeholders().iter().zip(boxes.iter().filter(|at| **at >= from)) {
            if *at >= part.to { break }
            let line = lines.iter().rposition(|l| l.top <= dy + b.rect.center_y() as f64).unwrap_or(0);
            all.push((line, *at, dx - lines[line].shift + b.rect.left as f64, b.rect.width() as f64, rtl(*at)));
        }
    }
    // they go the paragraph's way, as tabs do, whatever is before them (rule L1 of Unicode's bidirectional algorithm)
    for (n, l) in lines.iter().enumerate() { all.extend(l.spaces.iter().map(|s| (n, s.at, s.x, s.width, right_to_left))) }
    // A space that a full line ends in has no width, so it is where the last letter ends: at one place, what goes right to left
    // comes last to first. Places are compared in 64ths of a unit, for the two are not worked out alike.
    let place = |c: &Cluster| (c.2 * 64.0).round() as i64;
    all.sort_by(|a, b| {
        a.0.cmp(&b.0).then(place(a).cmp(&place(b))).then(b.4.cmp(&a.4)).then(if a.4 { b.1.cmp(&a.1) } else { a.1.cmp(&b.1) })
    });
    all
}
/// Gives each tab the width that takes it to the next stop of its line. The stops are eight spaces apart, as Pango has them,
/// from where the line's text starts, on the side its paragraph starts. -> whether any width changed
fn stop_tabs(tabs: &mut [Tab], clusters: &[Cluster]) -> bool {
    let apart = 8.0 * tabs[0].space;
    if apart <= 0.0 { return false }
    let mut read: Vec<(usize, usize, f64)> = clusters.iter().map(|c| (c.0, c.1, c.3)).collect();
    read.sort_by_key(|c| (c.0, c.1));
    let (mut line, mut pen, mut changed) = (0, 0.0, false);
    for (l, at, width) in read {
        if l != line { (line, pen) = (l, 0.0) }
        pen = match tabs.binary_search_by_key(&at, |t| t.at) {
            Err(_) => pen + width,
            Ok(t) => {
                let stop = apart * (((pen + 0.5) / apart).floor() + 1.0);     // not one a hair away
                let wider = stop - pen - tabs[t].space;
                changed |= (wider - tabs[t].wider).abs() > 0.01;
                tabs[t].wider = wider;
                stop
            }
        }
    }
    changed
}
/// Puts a part's lines after those there are. start: the UTF-16 unit it starts at; width: what it was laid out in, or below 0.
///
/// Skia leaves the white space a line ends in out of the line. The caret goes through it, so it has its width here, as far as
/// there is room, and is part of the line's; but for the last of it where the line wraps, which has none.
///
/// A line can end in thousands of spaces, and a text have thousands of lines, so neither a character's byte nor a space's width is sought from the text's
/// start each time: `bytes` has the first, and of equal spaces side by side in one run Skia is asked for one.
fn add_lines(lines: &mut Vec<Line>, part: &mut Part, start: usize, units: &Units, text: &str, bytes: &Bytes, styles: &[Style], rtl: bool, width: f64) {
    let mut top = part.y;
    let mut hyphens = if width < 0.0 || !text[part.from..].contains('\u{AD}') { Vec::new() } else { part.hyphens(text, rtl) };
    let metrics = part.para.get_line_metrics();
    for (n, l) in metrics.iter().enumerate() {
        let (from, to, inked) = (units.chars(start + l.start_index), units.chars(start + l.end_index), units.chars(start + l.end_excluding_whitespaces));
        let mut spaces: Vec<Space> = Vec::new();
        let mut taken = 0.0;
        if inked.max(from) < to {
            let (mut at, end) = (bytes.of_char(inked.max(from)), bytes.of_char(to));
            let run_of = |at: usize| styles.partition_point(|s| s.bytes.end <= at);
            let mut same: Option<(usize, f64)> = None;     // where the run of the last space ends, and how wide that was
            let room = if width < 0.0 { f64::INFINITY } else { (width - l.width).max(0.0) };
            while at < end {
                if let Some((_, full)) = same.filter(|s| at < s.0 && text.as_bytes()[at] == b' ' && at + 1 < end) {
                    let w = full.min(room - taken);
                    spaces.push(Space { at, x: taken, width: w });
                    (taken, at) = (taken + w, at + 1);
                    continue;
                }
                let cluster = part.para.get_glyph_cluster_at(at - part.from);
                let next = cluster.as_ref().map_or(0, |c| part.from + c.text_range.end).max(at + 1).min(end);
                let next = (next..end).find(|b| text.is_char_boundary(*b)).unwrap_or(end);
                let full = cluster.map_or(0.0, |c| c.bounds.width() as f64);
                let w = if next == end && n + 1 < metrics.len() { 0.0 } else { full.min(room - taken) };
                same = (&text[at..next] == " ").then(|| (styles.get(run_of(at)).map_or(end, |s| s.bytes.end), full));
                spaces.push(Space { at, x: taken, width: w });
                taken += w;
                at = next;
            }
        }
        // in right-to-left text they are at the line's left; a line of no width starts at 0, and its letters move to make room
        let before = if rtl { taken } else { 0.0 };
        let hyphen = hyphens.get_mut(n).and_then(Option::take);     // which Skia leaves out of the line's width
        // Skia tells the left end with what Part::unshift takes off, for a line that starts with a tab, so it is worked out here
        let x = part.x + if width < 0.0 || !rtl { 0.0 } else { (width - l.width - hyphen.map_or(0.0, |h| h.width)).max(0.0) - before };
        if width < 0.0 { part.x += before }
        for s in &mut spaces { s.x = if rtl { x + taken - s.x - s.width } else { x + l.width + s.x } }
        lines.push(Line { from, to, x, top, width: l.width + taken + hyphen.map_or(0.0, |h| h.width), height: l.height, baseline: part.y + l.baseline, spaces, shift: 0.0, hyphen });
        top += l.height;
    }
}

/// The glyphs of a paragraph, cut where the colour or the lines through and under them change. make: what a piece holds of them.
fn cut<G>(parts: &mut [Part], lines: &[Line], text: &str, styles: &[Style], justified: Option<&Justified>, make: impl Fn(Glyphs) -> Option<G>) -> Vec<Piece<G>> {
    let mut out = Vec::new();
    let mut ends: Vec<usize> = Vec::new();     // where clusters start, and so where the ones before them end
    // the lines under the text beside raised and lowered runs, which go on under those
    let moved_runs = styles.iter().any(|s| s.raised != 0.0 && s.flags & 1 != 0);
    let mut level: HashMap<usize, Under> = HashMap::new();
    for part in &mut *parts {
        let (from, dy) = (part.from, part.y as f32);
        part.visit(|line, i| {
            let starts = &i.utf8_starts()[..i.count()];
            ends.extend(starts.iter().map(|b| from + *b as usize));
            if !moved_runs { return }
            let Some(first) = starts.first().map(|b| from + *b as usize) else { return };
            if styles.get(styles.partition_point(|s| s.bytes.end <= first)).is_some_and(|s| s.raised == 0.0) { level.entry(line).or_insert(Under::of(i.font(), i.origin().y + dy)); }
        });
    }
    ends.push(text.len());
    ends.sort_unstable();
    for part in parts {
        let (start, dx, dy) = (part.from, part.x, part.y);
        part.visit(|line, i| {
            let at = Point::new((dx - lines[line].shift) as f32, dy as f32);
            let (o, ps, gs) = (i.origin() + at, i.positions(), i.glyphs());
            let starts: Vec<usize> = i.utf8_starts()[..i.count()].iter().map(|b| start + *b as usize).collect();
            // how far justifying moved a glyph, and how much wider what it stands for became
            let moved = |g: usize| justified.and_then(|j| j.moves.get(&(line, starts[g]))).map_or((0.0, 0.0), |m| (m.0 as f32, m.1 as f32));
            let of = |g: usize| styles.partition_point(|s| s.bytes.end <= starts[g]).min(styles.len() - 1);
            let mut from = 0;
            while from < i.count() {
                let style = of(from);
                let to = (from..i.count()).find(|g| of(*g) != style).unwrap_or(i.count());
                let Style { flags, ink, raised, under, .. } = styles[style];
                let kept: Vec<usize> = (from..to).filter(|g| !lines[line].leaves_out(starts[*g], gs[*g])).collect();
                let first = kept.iter().map(|g| starts[*g]).min().unwrap_or(0);
                let last = kept.iter().map(|g| starts[*g]).max().unwrap_or(0);
                let end = ends.get(ends.partition_point(|e| *e <= last)).copied().unwrap_or(text.len());
                let glyphs = Glyphs {
                    font: i.font().clone(), ids: kept.iter().map(|g| gs[*g]).collect(), text: text[first..end].to_string(), starts: kept.iter().map(|g| starts[*g] - first).collect(),
                    places: kept.iter().map(|&g| Point::new(ps[g].x + o.x + moved(g).0, ps[g].y + o.y)).collect(),
                };
                if let Some(glyphs) = (!kept.is_empty()).then(|| make(glyphs)).flatten() { out.push(Piece { line, at: first, ink, mark: Mark::Glyphs(glyphs) }) }
                if flags & 5 != 0 {
                    let (by, wider) = moved(to - 1);
                    let (left, right) = (o.x + ps[from].x + moved(from).0, by + wider + if to < i.count() { o.x + ps[to].x } else { at.x + i.advance_x() });
                    let (_, m) = i.font().metrics();
                    let size = i.font().size();
                    let bar = |middle: f32, thick: f32| Mark::Bar(Rect::new(left, middle - thick / 2.0, right, middle + thick / 2.0));
                    let own = Under::of(i.font(), o.y);
                    if flags & 1 != 0 {
                        // one that is lowered further than an index is has its own
                        let u = if raised != 0.0 && -raised < 0.3 * size { level.get(&line).copied().unwrap_or(own) } else { own };
                        let mark = if flags & 16 != 0 { wave(left, right, &u) } else { bar(u.middle, u.thick) };
                        out.push(Piece { line, at: first, ink: under.or(ink), mark });
                    }
                    if flags & 4 != 0 { out.push(Piece { line, at: first, ink, mark: bar(o.y + m.strikeout_position().filter(|p| *p < 0.0).unwrap_or(-size * 0.3), own.thick) }) }
                }
                from = to;
            }
        });
    }
    out
}

/// Where the line under text of a font goes, whose baseline is at y: its middle, how thick it is, and the font's size.
#[derive(Clone, Copy)]
struct Under { middle: f32, thick: f32, size: f32 }
impl Under {
    fn of(font: &skia_safe::Font, y: f32) -> Under {
        let (size, (_, m)) = (font.size(), font.metrics());
        Under { middle: y + m.underline_position().filter(|p| *p > 0.0).unwrap_or(size / 9.0),
                thick: m.underline_thickness().filter(|t| *t > 0.0).unwrap_or(size / 14.0), size }
    }
}
/// A wave under text from left to right. Its crests are at the same places in all of a paragraph, so that the waves of runs side by side
/// are one.
fn wave<G>(left: f32, right: f32, &Under { middle, thick, size }: &Under) -> Mark<G> {
    let (long, high) = (size * 0.3, size * 0.05);
    let step = long / 8.0;
    let at = |x: f32| Point::new(x, middle + high * (x / long * std::f32::consts::TAU).sin());
    let mut b = PathBuilder::new();
    b.move_to(at(left));
    let mut n = (left / step).floor() + 1.0;
    while step > 0.0 && n * step < right { b.line_to(at(n * step)); n += 1.0 }
    b.line_to(at(right));
    Mark::Wave(b.detach(), thick)
}

fn style(r: &[f64], family: &str, form: Form) -> TextStyle {
    let mut s = TextStyle::new();
    let (names, features) = family.split_once('\0').unwrap_or((family, ""));
    let names: Vec<&str> = EMOJI.into_iter().filter(|_| form == Form::Colour).chain(names.split(',')).chain(SIGNS.into_iter().filter(|_| form == Form::Text)).collect();
    s.set_font_families(&names);
    for (tag, value) in features.split(',').filter_map(|f| f.rsplit_once('=')) { s.add_font_feature(tag, value.parse().unwrap_or(0)); }
    s.set_font_size(r[1] as f32);
    s.set_baseline_shift(-r[9] as f32);
    let slant = if r[4] as u32 & 2 != 0 { font_style::Slant::Italic } else { font_style::Slant::Upright };
    s.set_font_style(FontStyle::new(font_style::Weight::from(r[2] as i32), font_style::Width::NORMAL, slant));
    s
}

/// How a character that has both is to look: as the fonts have it, in colours, or as text, in the text's own colour.
#[derive(Clone, Copy, PartialEq, Debug)]
enum Form { Any, Colour, Text }
fn is_text_sign(c: char) -> bool {
    let c = c as u32;
    c >= TEXT_SIGNS[0].0 && TEXT_SIGNS.binary_search_by(|(from, to)| if *to < c { std::cmp::Ordering::Less } else if *from > c { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal }).is_ok()
}
/// The text in pieces, each with the form it is to have. A character followed by U+FE0F is in colours, with what
/// joins on to it; the search for a font that has the character does not see that, and may find a black one. One followed by U+FE0E is
/// text, and so is one of TEXT_SIGNS that nothing joins on to.
fn by_form(text: &str) -> Vec<(&str, Form)> {
    if !text.chars().any(|c| matches!(c, '\u{FE0E}' | '\u{FE0F}') || is_text_sign(c)) { return vec![(text, Form::Any)] }
    let joins = |c: char| matches!(c, '\u{FE0E}' | '\u{FE0F}' | '\u{20E3}' | '\u{200D}' | '\u{1F3FB}'..='\u{1F3FF}' | '\u{E0020}'..='\u{E007F}');
    let mut out: Vec<(&str, Form)> = Vec::new();
    let (mut plain, mut start, mut before, mut form) = (0, 0, None, Form::Any);
    let mut close = |start: usize, end: usize, form: Form, plain: &mut usize| if form != Form::Any {
        if start > *plain { out.push((&text[*plain..start], Form::Any)) }
        out.push((&text[start..end], form));
        *plain = end;
    };
    for (i, c) in text.char_indices() {
        if !(joins(c) || before == Some('\u{200D}')) {
            close(start, i, form, &mut plain);
            (start, form) = (i, if is_text_sign(c) { Form::Text } else { Form::Any });
        } else if i > start {
            form = match c { '\u{FE0F}' => Form::Colour, _ if form == Form::Colour => form, '\u{FE0E}' => Form::Text, _ => Form::Any };
        }
        before = Some(c);
    }
    close(start, text.len(), form, &mut plain);
    if plain < text.len() { out.push((&text[plain..], Form::Any)) }
    out
}

/// Skia's paragraphs count UTF-16 units; Racket counts characters.
struct Units(Option<Vec<usize>>);
impl Units {
    fn new(text: &str) -> Units {
        if text.chars().all(|c| (c as u32) < 0x10000) { return Units(None) }
        let mut at = 0;
        Units(Some(text.chars().map(|c| { let a = at; at += c.len_utf16(); a }).chain([usize::MAX]).collect()))
    }
    fn of_char(&self, at: usize) -> usize { match &self.0 { None => at, Some(v) => v[at] } }
    fn chars(&self, unit: usize) -> usize { match &self.0 { None => unit, Some(v) => v.partition_point(|u| *u < unit).min(v.len() - 1) } }
}
/// The byte that each character starts at; past the last, the text's end.
struct Bytes { at: Option<Vec<usize>>, end: usize }
impl Bytes {
    fn new(text: &str) -> Bytes { Bytes { at: (!text.is_ascii()).then(|| text.char_indices().map(|c| c.0).collect()), end: text.len() } }
    fn of_char(&self, n: usize) -> usize { self.at.as_ref().map_or(n, |at| at.get(n).copied().unwrap_or(self.end)).min(self.end) }
}
