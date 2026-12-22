//! Shaped paragraphs. Shaping knows no colour for text that is all of one: what draws it says, so one shaping serves a
//! label in every colour. A run with a colour of its own keeps it.
//!
//! A run is RUN words: bytes of text, size, weight, bytes of its families (which follow one another in a string of their
//! own: names with commas between them, the one to prefer first, then, when it asks for OpenType features, a NUL and those, as
//! tnum=1,liga=0), flags (1 underlined, 2 slanted, 4 struck through, 8 a box), colour (0xAARRGGBB, or -1: the drawing's),
//! and for a box its width, ascent and descent. A box is room for something else; its text is one U+FFFC.
//!
//! Lines are told as: how many, whether the paragraph is right to left, then for each from and to (characters, as Racket
//! counts them), x, top, width, height, baseline. Clusters as 6 words each, in the order they are drawn: line, from, to,
//! x, width, whether it is right to left.
use skia_safe::{font_style, textlayout::*, Data, FontMgr, FontStyle, Point, Rect, TextBlob, TextBlobBuilder};
use std::ops::Range;

pub const RUN: usize = 9;
/// Fonts for characters that ask for their colour form.
const EMOJI: [&str; 3] = ["Apple Color Emoji", "Segoe UI Emoji", "Noto Color Emoji"];

pub struct Fonts { all: FontCollection, own: TypefaceFontProvider }
impl Fonts {
    pub fn new() -> Fonts {
        let mut all = FontCollection::new();
        all.set_default_font_manager(FontMgr::new(), None);
        let own = TypefaceFontProvider::new();
        all.set_asset_font_manager(Some(own.clone().into()));
        Fonts { all, own }
    }
    pub fn names(&self) -> Vec<String> {
        let mut all: Vec<String> = FontMgr::new().family_names().chain(self.own.family_names()).collect();
        all.sort_unstable();
        all.dedup();
        all
    }
    pub fn add(&mut self, bytes: &[u8], family: &str) -> Result<(), String> {
        let face = FontMgr::new().new_from_data(Data::new_copy(bytes), None).ok_or("not a font Skia reads")?;
        self.own.register_typeface(face, Some(family));
        self.all.clear_caches();
        Ok(())
    }
}

struct Line { from: usize, to: usize, x: f64, top: f64, width: f64, height: f64, baseline: f64 }
struct Style { bytes: Range<usize>, flags: u32, ink: Option<u32> }
pub enum Mark { Glyphs(TextBlob), Bar(Rect) }
/// Something to draw, of one line, where it is in the paragraph, in a colour of its own or in the drawing's.
pub struct Piece { pub line: usize, pub ink: Option<u32>, pub mark: Mark }
pub struct Shaped { para: Paragraph, text: String, styles: Vec<Style>, boxes: Vec<usize>, rtl: bool, lines: Vec<Line>, pieces: Option<Vec<Piece>> }

impl Shaped {
    pub fn new(fonts: &Fonts, bytes: &[u8], runs: &[f64], families: &[u8], width: f64, direction: i32) -> Result<Shaped, String> {
        let text = std::str::from_utf8(bytes).map_err(|e| e.to_string())?.to_string();
        let families = std::str::from_utf8(families).map_err(|e| e.to_string())?;
        // the direction of the first letter that has one, as Pango finds it
        let rtl = match direction { 0 => false, 1 => true, _ => unicode_bidi::get_base_direction(text.as_str()) == unicode_bidi::Direction::Rtl };
        let mut ps = ParagraphStyle::new();
        ps.set_apply_rounding_hack(false);     // or a line is as wide as whole units
        // with no width there is no right edge to set right-to-left text against
        if width < 0.0 { ps.set_text_align(TextAlign::Left); }
        ps.set_text_direction(if rtl { TextDirection::RTL } else { TextDirection::LTR });
        if let Some(r) = runs.first_chunk::<RUN>() {     // the height of a paragraph with no text
            ps.set_text_style(&style(r, families.get(..r[3] as usize).ok_or("a family's name runs past the end")?, false));
        }
        let mut b = ParagraphBuilder::new(&ps, fonts.all.clone());
        let (mut at, mut fam) = (0usize, 0usize);
        let (mut styles, mut boxes) = (Vec::new(), Vec::new());
        for r in runs.chunks_exact(RUN) {
            let part = text.get(at..at.saturating_add(r[0] as usize)).ok_or("a run ends past the text, or inside a character")?;
            let family = families.get(fam..fam.saturating_add(r[3] as usize)).ok_or("a family's name runs past the end")?;
            let flags = r[4] as u32;
            if flags & 8 != 0 {
                if part != "\u{FFFC}" { return Err("a box's text is one U+FFFC".into()) }
                b.push_style(&style(r, family, false));
                b.add_placeholder(&PlaceholderStyle::new(r[6] as f32, (r[7] + r[8]) as f32, PlaceholderAlignment::Baseline, TextBaseline::Alphabetic, r[7] as f32));
                boxes.push(at);
                b.pop();
            } else {
                for (piece, emoji) in by_emoji(part) { b.push_style(&style(r, family, emoji)); b.add_text(piece); b.pop(); }
            }
            styles.push(Style { bytes: at..at + part.len(), flags, ink: (r[5] >= 0.0).then_some(r[5] as u32) });
            at += part.len();
            fam += family.len();
        }
        if at != text.len() { return Err("text with no run".into()) }
        let mut para = b.build();
        para.layout(if width < 0.0 { f32::INFINITY } else { width as f32 });
        let units = Units::new(&text);
        let mut top = 0.0;
        let mut lines: Vec<Line> = para.get_line_metrics().iter().map(|l| {
            let line = Line { from: units.chars(l.start_index), to: units.chars(l.end_index), x: if width < 0.0 { 0.0 } else { l.left }, top, width: l.width, height: l.height, baseline: l.baseline };
            top += l.height;
            line
        }).collect();
        // Skia tells no line of a paragraph with no text. It has one, the line of a space with no width: the paragraph's own
        // baseline is a fraction off that of a line with text.
        if text.is_empty() {
            let mut b = ParagraphBuilder::new(&ps, fonts.all.clone());
            b.add_text(" ");
            let mut space = b.build();
            space.layout(f32::INFINITY);
            lines = space.get_line_metrics().iter().map(|l| Line { from: 0, to: 0, x: 0.0, top: 0.0, width: 0.0, height: l.height, baseline: l.baseline }).collect();
        }
        Ok(Shaped { para, text, styles, boxes, rtl, lines, pieces: None })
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

    pub fn tell_clusters(&mut self, out: &mut [f64]) -> usize {
        // glyphs, and boxes: line, byte, x, width
        let mut all: Vec<(usize, usize, f64, f64)> = Vec::new();
        self.para.visit(|line, info| if let Some(i) = info {
            // positions are from the run's origin, and its advance is where it ends in the paragraph
            let (ps, starts, x) = (i.positions(), i.utf8_starts(), i.origin().x);
            for g in 0..i.count() {
                let next = if g + 1 < i.count() { ps[g + 1].x } else { i.advance_x() - x };
                let (byte, left, w) = (starts[g] as usize, (x + ps[g].x) as f64, (next - ps[g].x) as f64);
                match all.last_mut() {
                    Some(c) if c.0 == line && c.1 == byte => c.3 += w,      // a letter and its mark
                    _ => all.push((line, byte, left, w)),
                }
            }
        });
        for (b, at) in self.para.get_rects_for_placeholders().iter().zip(&self.boxes) {
            let line = self.lines.iter().rposition(|l| l.top <= b.rect.center_y() as f64).unwrap_or(0);
            all.push((line, *at, b.rect.left as f64, b.rect.width() as f64));
        }
        all.sort_by(|a, b| a.0.cmp(&b.0).then(a.2.total_cmp(&b.2)));
        let level = if self.rtl { unicode_bidi::Level::rtl() } else { unicode_bidi::Level::ltr() };
        let bidi = unicode_bidi::BidiInfo::new(&self.text, Some(level));
        let mut starts: Vec<usize> = all.iter().map(|c| c.1).collect();
        starts.sort_unstable();
        let char_at = |byte: usize| self.text[..byte].chars().count();
        let ascii = self.text.is_ascii();
        for (c, to) in all.iter().zip(out.chunks_exact_mut(6)) {
            let from = if ascii { c.1 } else { char_at(c.1) };
            let next = starts.partition_point(|s| *s <= c.1);
            let end = starts.get(next).map(|b| if ascii { *b } else { char_at(*b) }).unwrap_or(usize::MAX).min(self.lines[c.0].to).max(from);
            let rtl = bidi.levels.get(c.1).is_some_and(|l| l.is_rtl());
            to.copy_from_slice(&[c.0 as f64, from as f64, end as f64, c.2, c.3, rtl as u8 as f64]);
        }
        6 * all.len()
    }

    /// What draws the paragraph, made when it is first drawn: text that is only measured does not pay for it.
    pub fn pieces(&mut self) -> &[Piece] {
        let Shaped { para, text, styles, pieces, .. } = self;
        pieces.get_or_insert_with(|| cut(para, text, styles))
    }
}

/// The glyphs of a paragraph, cut where the colour or the lines through and under them change. They carry
/// the text they stand for: a PDF is searched by it, and a joined Arabic letter's glyph alone does not say its letter.
fn cut(para: &mut Paragraph, text: &str, styles: &[Style]) -> Vec<Piece> {
    let mut out = Vec::new();
    let mut ends: Vec<usize> = Vec::new();     // where clusters start, and so where the ones before them end
    para.visit(|_, info| if let Some(i) = info { ends.extend(i.utf8_starts()[..i.count()].iter().map(|b| *b as usize)) });
    ends.push(text.len());
    ends.sort_unstable();
    para.visit(|line, info| if let Some(i) = info {
        let (o, ps, gs, starts) = (i.origin(), i.positions(), i.glyphs(), i.utf8_starts());
        let of = |g: usize| styles.partition_point(|s| s.bytes.end <= starts[g] as usize).min(styles.len() - 1);
        let mut from = 0;
        while from < i.count() {
            let style = of(from);
            let to = (from..i.count()).find(|g| of(*g) != style).unwrap_or(i.count());
            let Style { flags, ink, .. } = styles[style];
            let mut b = TextBlobBuilder::new();
            let first = starts[from..to].iter().min().map_or(0, |b| *b as usize);
            let last = starts[from..to].iter().max().map_or(0, |b| *b as usize);
            let end = ends.get(ends.partition_point(|e| *e <= last)).copied().unwrap_or(text.len());
            let (g2, p2, t2, c2) = b.alloc_run_text_pos(i.font(), to - from, end - first, None);
            t2.copy_from_slice(&text.as_bytes()[first..end]);
            for (to, s) in c2.iter_mut().zip(&starts[from..to]) { *to = s - first as u32 }
            g2.copy_from_slice(&gs[from..to]);
            for (to, p) in p2.iter_mut().zip(&ps[from..to]) { *to = Point::new(p.x + o.x, p.y + o.y) }
            if let Some(blob) = b.make() { out.push(Piece { line, ink, mark: Mark::Glyphs(blob) }) }
            if flags & 5 != 0 {
                let (left, right) = (o.x + ps[from].x, if to < i.count() { o.x + ps[to].x } else { i.advance_x() });
                let (_, m) = i.font().metrics();
                let size = i.font().size();
                let mut bar = |middle: f32, thick: f32| out.push(Piece { line, ink, mark: Mark::Bar(Rect::new(left, o.y + middle - thick / 2.0, right, o.y + middle + thick / 2.0)) });
                let thick = m.underline_thickness().filter(|t| *t > 0.0).unwrap_or(size / 14.0);
                if flags & 1 != 0 { bar(m.underline_position().filter(|p| *p > 0.0).unwrap_or(size / 9.0), thick) }
                if flags & 4 != 0 { bar(m.strikeout_position().filter(|p| *p < 0.0).unwrap_or(-size * 0.3), thick) }
            }
            from = to;
        }
    });
    out
}

fn style(r: &[f64], family: &str, emoji: bool) -> TextStyle {
    let mut s = TextStyle::new();
    let (names, features) = family.split_once('\0').unwrap_or((family, ""));
    let names: Vec<&str> = EMOJI.into_iter().filter(|_| emoji).chain(names.split(',')).collect();
    s.set_font_families(&names);
    for (tag, value) in features.split(',').filter_map(|f| f.rsplit_once('=')) { s.add_font_feature(tag, value.parse().unwrap_or(0)); }
    s.set_font_size(r[1] as f32);
    let slant = if r[4] as u32 & 2 != 0 { font_style::Slant::Italic } else { font_style::Slant::Upright };
    s.set_font_style(FontStyle::new(font_style::Weight::from(r[2] as i32), font_style::Width::NORMAL, slant));
    s
}

/// The text in pieces, each with whether it asks for its colour form. A character followed by U+FE0F does, with what
/// joins on to it; the search for a font that has the character does not see that, and may find a black one.
fn by_emoji(text: &str) -> Vec<(&str, bool)> {
    if !text.contains('\u{FE0F}') { return vec![(text, false)] }
    let joins = |c: char| matches!(c, '\u{FE0F}' | '\u{20E3}' | '\u{200D}' | '\u{1F3FB}'..='\u{1F3FF}' | '\u{E0020}'..='\u{E007F}');
    let mut out: Vec<(&str, bool)> = Vec::new();
    let (mut plain, mut start, mut before, mut colour) = (0, 0, None, false);
    let mut close = |start: usize, end: usize, colour: bool, plain: &mut usize| if colour {
        if start > *plain { out.push((&text[*plain..start], false)) }
        out.push((&text[start..end], true));
        *plain = end;
    };
    for (i, c) in text.char_indices() {
        if !(joins(c) || before == Some('\u{200D}')) { close(start, i, colour, &mut plain); start = i; colour = false; }
        colour |= c == '\u{FE0F}' && i > start;
        before = Some(c);
    }
    close(start, text.len(), colour, &mut plain);
    if plain < text.len() { out.push((&text[plain..], false)) }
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
    fn chars(&self, unit: usize) -> usize { match &self.0 { None => unit, Some(v) => v.partition_point(|u| *u < unit).min(v.len() - 1) } }
}
