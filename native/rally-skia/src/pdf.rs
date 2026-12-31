//! A PDF written a page at a time: what Skia has written is taken after each page, and a page's pictures are let go of with it.
//!
//! What a document is made with comes as one string (`Told`): records that end in the byte 30, of fields that end in the byte 31. The first record
//! is about the document: title, author, subject, language, and when it was made and changed, each empty or the numbers year month day hour minute
//! second, and the minutes that the clock is ahead of UTC. A record for each item of its structure follows, in the order they are read: how many
//! items it is in, the type that PDF has for it ("H1", "P", "TD" ...), what stands for it where it is not text, how many columns and rows it
//! goes over, "Column" or "Row" for a head of one, and "Empty" for a cell in which nothing is drawn. Its number, which a page's list names (frame.rs, 24), is its place: 1 for the first.
use crate::{frame, State};
use skia_safe::{pdf::{self, StructureElementNode as Node}, Document};
use std::{cell::RefCell, ffi::CString, io, mem, rc::Rc, sync::LazyLock};

/// Where Skia writes, and what is there since it was last taken.
#[derive(Clone, Default)]
struct Out(Rc<RefCell<Vec<u8>>>);
impl io::Write for Out {
    fn write(&mut self, b: &[u8]) -> io::Result<usize> { self.0.borrow_mut().extend_from_slice(b); Ok(b.len()) }
    fn flush(&mut self) -> io::Result<()> { Ok(()) }
}
impl Out { fn take(&self) -> Vec<u8> { mem::take(&mut self.0.borrow_mut()) } }

/// document: None only while a page is on it. It writes to `writer`, which is freed after it.
pub struct Pdf { document: Option<Document<'static>>, writer: *mut Out, out: Out }
impl Pdf {
    pub fn new(told: &str) -> Result<Pdf, String> {
        let (about, structure) = read(told).ok_or("what a PDF is made with could not be read")?;
        let out = Out::default();
        let writer = Box::into_raw(Box::new(out.clone()));
        // Skia wants the structure before the first page
        let outline = if structure.is_some() { pdf::Outline::StructureElementHeaders } else { pdf::Outline::None };
        let meta = pdf::Metadata { producer: "Rally".into(), structure_element_tree_root: structure, outline, ..about };
        // the title and the rest of it are copied, and the document is dropped before the writer is
        let document = pdf::new_document(unsafe { &mut *writer }, Some(unsafe { &*(&meta as *const pdf::Metadata) }));
        Ok(Pdf { document: Some(document), writer, out })
    }
    /// A page of a size in points. -> the bytes that come next in the file. One whose list cannot be read is in the document all the same
    pub fn page(&mut self, s: &mut State, width: f64, height: f64, ops: &[f64]) -> Result<Vec<u8>, String> {
        let mut page = self.document.take().ok_or("the document was given up")?.begin_page((width as f32, height as f32), None);
        let bad = frame::paint(page.canvas(), s, 1.0, ops, &[], frame::On::Paper);
        self.document = Some(page.end_page());
        if bad > 0 { return Err(format!("the page's list could not be read at word {}", bad - 1)) }
        Ok(self.out.take())
    }
    /// -> the file's last bytes
    pub fn end(mut self) -> Vec<u8> {
        if let Some(d) = self.document.take() { d.close() }
        self.out.take()
    }
}
impl Drop for Pdf {
    fn drop(&mut self) {
        self.document = None;
        drop(unsafe { Box::from_raw(self.writer) });
    }
}

fn read(told: &str) -> Option<(pdf::Metadata<'static>, Option<Node<'static>>)> {
    let mut records = told.split_terminator('\x1e').map(|r| r.split_terminator('\x1f').collect::<Vec<_>>());
    let about = records.next()?;
    let [title, author, subject, lang, made, changed] = about[..] else { return None };
    let about = pdf::Metadata { title: title.into(), author: author.into(), subject: subject.into(), lang: lang.into(), creation: date(made)?, modified: date(changed)?, ..Default::default() };
    // the items that the next one may be in, the document first
    let mut open = vec![Node::new("Document")];
    let mut count = 0;
    for r in records {
        let [depth, kind, alt, columns, rows, scope, empty] = r[..] else { return None };
        let depth = depth.parse::<usize>().ok()?;
        if depth >= open.len() { return None }
        close(&mut open, depth + 1);
        let mut n = Node::new(kind);
        count += 1;
        n.set_node_id(count);
        if !alt.is_empty() { n.set_alt(alt); }
        for (name, v) in [(&NAMES.columns, columns), (&NAMES.rows, rows)] {
            let v = v.parse::<i32>().ok()?;
            if v > 1 { n.attributes_mut().append_int(&NAMES.table, name, v); }
        }
        if let Some(s) = match scope { "Column" => Some(&NAMES.column), "Row" => Some(&NAMES.row), _ => None } { n.attributes_mut().append_name(&NAMES.table, &NAMES.scope, s); }
        // PDF/UA wants a note to have an identifier, and Skia writes one for what an attribute names: here one of Rally's own, which readers pass over
        if kind == "Note" { n.attributes_mut().append_node_id_array(&NAMES.own, &NAMES.note, &[count]); }
        // Skia leaves out what has nothing drawn in it, unless an attribute names it: a row without its empty cells would not fit its columns
        if !empty.is_empty() { if let Some(row) = open.last_mut() { row.attributes_mut().append_node_id_array(&NAMES.own, &NAMES.empty, &[count]); } }
        open.push(n);
    }
    close(&mut open, 1);
    Some((about, open.pop().filter(|_| count > 0)))
}
/// Puts the last ones into those they are in, until n are left.
fn close(open: &mut Vec<Node<'static>>, n: usize) {
    while open.len() > n {
        if let (Some(done), Some(over)) = (open.pop(), open.last_mut()) { over.append_child(done); }
    }
}
/// Some(None): none was told
fn date(told: &str) -> Option<Option<pdf::DateTime>> {
    if told.is_empty() { return Some(None) }
    let n: Vec<i32> = told.split(' ').map(|w| w.parse().ok()).collect::<Option<_>>()?;
    let [year, month, day, hour, minute, second, zone] = n[..] else { return None };
    Some(Some(pdf::DateTime { time_zone_minutes: zone as i16, year: year as u16, month: month as u8, day_of_week: 0, day: day as u8, hour: hour as u8, minute: minute as u8, second: second as u8 }))
}
/// The names of a table's attributes. Skia keeps pointers to them.
struct Names { table: CString, columns: CString, rows: CString, scope: CString, column: CString, row: CString, own: CString, note: CString, empty: CString }
static NAMES: LazyLock<Names> = LazyLock::new(|| {
    let own = |s: &str| CString::new(s).unwrap_or_default();
    Names { table: own("Table"), columns: own("ColSpan"), rows: own("RowSpan"), scope: own("Scope"), column: own("Column"), row: own("Row"), own: own("Rally"), note: own("Note"), empty: own("Empty") }
});
