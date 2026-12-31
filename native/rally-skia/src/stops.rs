//! Where a caret can stand in a shaped paragraph, and the four questions asked about that: where the caret for a position is,
//! which position is at a point, which rectangles a range covers, and where the caret is one step to the left or right.
//!
//! A shaper's clusters follow the font: a ligature (ffi) is one cluster of three characters, and an accent the font has no joined
//! glyph for is a cluster of its own. The caret follows the reader, so a ligature is shared out among its characters and an
//! accent joins its letter. That is worked out once for a paragraph, when the first question is asked, and kept with it (Stops).
//! Each rule here was found the hard way; the comments say which case it is for.
//!
//! Positions are characters in the paragraph's text, in the order it is read and stored in. Where a left-to-right and a
//! right-to-left run meet, and where a line wraps, one position has two places. Its affinity says which: `after` is beside the
//! character after the position, before (not `after`) beside the one before it.
use crate::breaks;
use std::cmp::Ordering;

/// One character as the reader sees it (a grapheme cluster): the positions it starts and ends at, x from the paragraph's left
/// edge, its width, and whether it reads from the right.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Stop { pub from: usize, pub to: usize, pub x: f64, pub w: f64, pub rtl: bool }
/// A line: the positions it holds, where its text starts, its top and height, and its stops in the order they are drawn, from
/// the left. in_order: whether that is the text's order too.
pub struct Row { pub from: usize, pub to: usize, pub x: f64, pub top: f64, pub height: f64, stops: Vec<Stop>, in_order: bool }
/// starts: the positions a character as the reader sees it starts at, and the text's length; None when every position is one.
pub struct Stops { rows: Vec<Row>, starts: Option<Vec<usize>>, len: usize, rtl: bool }

/// Is a drawn to the left of b? A stop of no width, such as the space a wrapped line ends in, starts where the next one does and
/// is left of it; two of them are in their direction's order.
fn drawn_order(a: &Stop, b: &Stop) -> Ordering {
    let before = |a: &Stop, b: &Stop| {
        let (empty_a, empty_b) = (a.w == 0.0, b.w == 0.0);
        if a.x != b.x { a.x < b.x } else if empty_a != empty_b { empty_a } else if a.rtl { a.from > b.from } else { a.from < b.from }
    };
    if before(a, b) { Ordering::Less } else if before(b, a) { Ordering::Greater } else { Ordering::Equal }
}

impl Stops {
    /// text: the paragraph's. rtl: whether it reads from the right. rows: its lines, with no stops yet. clusters: what the shaper
    /// drew, as (line, stop), each line's in the order they are drawn.
    pub fn new(text: &str, rtl: bool, mut rows: Vec<Row>, clusters: impl Iterator<Item = (usize, Stop)>) -> Result<Stops, String> {
        let chars: Vec<char> = text.chars().collect();
        let starts = if chars.iter().all(|c| *c < '\u{300}' && *c != '\r') { None } else { Some(breaks::graphemes(text)?.into_iter().map(|s| s as usize).collect()) };
        let mut stops = Stops { rows: Vec::new(), starts, len: chars.len(), rtl };
        let mut held: Vec<Vec<Stop>> = rows.iter().map(|_| Vec::new()).collect();
        for (line, c) in clusters { held.get_mut(line).ok_or("a cluster of no line")?.push(c) }
        for (row, raw) in rows.iter_mut().zip(held) {
            row.stops = stops.by_grapheme(&chars, row.to, raw);
            row.in_order = row.stops.windows(2).all(|w| w[0].to <= w[1].from);
        }
        stops.rows = rows;
        Ok(stops)
    }
    /// How many stops there are, for what keeps count of them.
    pub fn count(&self) -> usize { self.rows.iter().map(|r| r.stops.len()).sum() }
    /// The stops, as (line, stop), each line's from the left.
    pub fn all(&self) -> impl Iterator<Item = (usize, &Stop)> { self.rows.iter().enumerate().flat_map(|(i, r)| r.stops.iter().map(move |s| (i, s))) }

    /// The start of the character as the reader sees it that holds p.
    fn floor(&self, p: usize) -> usize { self.starts.as_ref().map_or(p.min(self.len), |s| s[s.partition_point(|at| *at <= p).saturating_sub(1)]) }
    /// The start of the next one after p, or the text's end.
    fn next(&self, p: usize) -> usize { self.starts.as_ref().map_or(p + 1, |s| s.get(s.partition_point(|at| *at <= p)).copied().unwrap_or(self.len)).min(self.len) }

    /// A line's clusters as stops. end: where the line ends.
    fn by_grapheme(&self, chars: &[char], end: usize, mut raw: Vec<Stop>) -> Vec<Stop> {
        raw.sort_by_key(|c| c.from);
        // Some fonts draw a joined pair (Arabic lam and alef) as one glyph and give the second letter a cluster of no width. The
        // two are one cluster then, shared out as a ligature is, or two caret stops would be in one place.
        let mut joined: Vec<Stop> = Vec::with_capacity(raw.len());
        for c in raw {
            match joined.last_mut() {
                Some(b) if c.w == 0.0 && c.rtl == b.rtl && chars.get(c.from).is_some_and(|ch| ch.is_alphabetic()) => b.to = c.to,
                _ => joined.push(c),
            }
        }
        // no character below U+0300 joins the one before it, but for a line feed, which a paragraph has none of
        let apart = |p: usize| p == chars.len() || chars[p] < '\u{300}';
        let mut out: Vec<Stop> = Vec::with_capacity(joined.len());
        for c in joined {
            if c.to == c.from + 1 && apart(c.from) && apart(c.to) { out.push(c); continue }
            // the characters that start in it
            let mut starts = Vec::new();
            let mut p = { let f = self.floor(c.from); if f < c.from { self.next(c.from) } else { f } };
            while p < c.to { starts.push(p); let n = self.next(p); if n <= p { break } p = n }
            let k = starts.len();
            if k > 0 {
                // shared out among them
                let share = c.w / k as f64;
                for (i, p) in starts.into_iter().enumerate() {
                    let nth = if c.rtl { k - 1 - i } else { i };
                    out.push(Stop { from: p, to: end.min(self.next(p)), x: if nth == 0 { c.x } else { c.x + share * nth as f64 }, w: share, rtl: c.rtl });
                }
            } else if let Some(before) = out.last_mut() {
                // none starts in it: it joins the last one. A joiner before a tab takes the paragraph's direction, so it may be
                // drawn far from its letter, with other text between them; the letter keeps its own place then.
                let (left, right) = (c.x.min(before.x), (c.x + c.w).max(before.x + before.w));
                if right - left <= c.w + before.w + 0.01 { (before.x, before.w) = (left, right - left) }
            } else {
                out.push(Stop { to: c.to.max(end.min(self.next(c.from))), ..c });
            }
        }
        out.sort_by(drawn_order);
        out
    }

    /// The line a position is on.
    fn line_of(&self, pos: usize, after: bool) -> usize {
        self.rows.iter().enumerate().rposition(|(i, r)| if after { r.from <= pos } else { i == 0 || r.from < pos }).unwrap_or(0)
    }
    /// Where the caret stands for a position, and its line: not inside a character, but for one that a line starts or ends in (a
    /// line may wrap between a space and an accent), which that line's edge is a place in.
    fn stop_at(&self, pos: usize, after: bool) -> (usize, usize) {
        let i = self.line_of(pos, after);
        let r = &self.rows[i];
        (if pos == r.from || pos == r.to { pos } else { r.from.max(self.floor(pos)) }, i)
    }
    /// The place of a position on a line: how many stops are drawn to its left; and the stop it was found by.
    fn place_on<'a>(&self, row: &'a Row, pos: usize, after: bool) -> (usize, Option<&'a Stop>) {
        let at_start = || row.stops.iter().position(|c| c.from == pos).map(|i| (if row.stops[i].rtl { i + 1 } else { i }, Some(&row.stops[i])));
        let at_end = || row.stops.iter().position(|c| c.to == pos).map(|i| (if row.stops[i].rtl { i } else { i + 1 }, Some(&row.stops[i])));
        (if after { at_start().or_else(at_end) } else { at_end().or_else(at_start) }).unwrap_or((0, None))
    }
    fn place_x(row: &Row, place: usize) -> f64 {
        match (row.stops.get(place), row.stops.last()) {
            (Some(c), _) => c.x,
            (None, Some(c)) => c.x + c.w,
            (None, None) => row.x,
        }
    }
    /// The position at one side of a stop, held to that stop, and whether its affinity is `after`.
    fn side_of(c: &Stop, left: bool) -> (usize, bool) { if c.rtl == left { (c.to, false) } else { (c.from, true) } }

    /// The caret for a position: x, top, height, the line, and whether the character it stands by reads from the right.
    pub fn caret(&self, pos: usize, after: bool) -> (f64, f64, f64, usize, bool) {
        let (p, i) = self.stop_at(pos.min(self.len), after);
        let row = &self.rows[i];
        let (place, by) = self.place_on(row, p, after);
        (Stops::place_x(row, place), row.top, row.height, i, by.map_or(self.rtl, |c| c.rtl))
    }
    /// The position nearest a point, and whether its affinity is `after`.
    pub fn hit(&self, x: f64, y: f64) -> (usize, bool) {
        let Some(last) = self.rows.last() else { return (0, true) };
        let row = self.rows.iter().find(|r| y < r.top + r.height).unwrap_or(last);
        let (cs, n) = (&row.stops, row.stops.len());
        if n == 0 { return (row.from, true) }
        let i = cs.iter().position(|c| x < c.x + c.w).unwrap_or(n - 1);
        let c = &cs[i];
        let left = x < c.x + c.w / 2.0;
        // Letters of two runs may overlap by a little, with a joiner of no width in between. A caret's place that is nearer than
        // the letter's own side is the one meant then (rally #662); in all other lines there is none
        let away = |place: usize| (x - Stops::place_x(row, place)).abs();
        let own = if left { i } else { i + 1 };
        let nearer = (0..n).fold(own, |best, place| if away(place) < away(best) - 0.01 { place } else { best });
        if nearer == own { Stops::side_of(c, left) } else { Stops::side_of(&cs[nearer], true) }
    }
    /// The rectangles a range covers, as x, top, width, height: line by line, each line's from the left, those that touch joined.
    pub fn range_rects(&self, from: usize, to: usize) -> Vec<[f64; 4]> {
        let (from, to) = (from.min(to), from.max(to));
        let mut out: Vec<[f64; 4]> = Vec::new();
        for row in &self.rows {
            // In a line whose stops are in the text's order the first one is found by halving: a row with many styles asks once for each.
            let first = if row.in_order { row.stops.partition_point(|c| c.to <= from) } else { 0 };
            let begun = out.len();
            for c in &row.stops[first..] {
                if row.in_order && c.from >= to { break }
                if !(c.from < to && c.to > from) { continue }
                let (a, b) = (c.x, c.x + c.w);
                match out[begun..].last_mut() {
                    Some(r) if a - (r[0] + r[2]) <= 0.01 => r[2] = b - r[0],
                    _ => out.push([a, row.top, b - a, row.height]),
                }
            }
        }
        out
    }
    /// The caret one step over the character drawn beside it, to the right or the left; the nth such step for n above 1. The
    /// caret then belongs to the character it stepped over, so the next step goes on the same way even where two directions meet.
    /// Past the end of a wrapped line it goes on at the next line in reading order. The steps are counted by what is drawn, not
    /// from place to place, so they end: two drawn places may be one position. -> None when there are fewer than n steps that way
    pub fn step(&self, pos: usize, after: bool, right: bool, n: usize) -> Option<(usize, bool)> {
        self.walk(pos, after, right, n)
    }
    /// Where a caret that cannot step stays: at the place it stands at for its position.
    pub fn stay(&self, pos: usize, after: bool) -> (usize, bool) { (self.stop_at(pos.min(self.len), after).0, after) }
    fn walk(&self, pos: usize, after: bool, right: bool, n: usize) -> Option<(usize, bool)> {
        let (p, mut i) = self.stop_at(pos.min(self.len), after);
        let forward = right != self.rtl;     // lines go on downward
        let first_place = |row: &Row| if right { 0 } else { row.stops.len() };
        // Going on at the end of a wrapped line, the caret is drawn at the start of the next one, the same position. Only when
        // that is the next line's edge: a line that starts with a run of the other direction starts inside itself.
        let place_of = |c: &Stop| {
            let (q, side) = Stops::side_of(c, !right);
            let next = if !side && forward { self.rows.iter().skip(1).find(|o| o.from == q) } else { None };
            (q, side || next.is_some_and(|o| self.place_on(o, q, true).0 == first_place(o)))
        };
        let mut place = self.place_on(&self.rows[i], p, after).0;
        let mut left = n.max(1);
        loop {
            let row = &self.rows[i];
            if let Some(c) = (if right { Some(place) } else { place.checked_sub(1) }).and_then(|k| row.stops.get(k).map(|c| (k, c))) {
                left -= 1;
                if left == 0 { return Some(place_of(c.1)) }
                place = if right { c.0 + 1 } else { c.0 };
            } else {
                i = if forward { i + 1 } else { i.checked_sub(1)? };
                place = first_place(self.rows.get(i)?);
            }
        }
    }
}
impl Row {
    pub fn new(from: usize, to: usize, x: f64, top: f64, height: f64) -> Row { Row { from, to, x, top, height, stops: Vec::new(), in_order: true } }
}
