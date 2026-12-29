//! A PDF written a page at a time: what Skia has written is taken after each page, and a page's pictures are let go of with it.
use crate::{frame, State};
use skia_safe::{pdf, Document};
use std::{cell::RefCell, io, mem, rc::Rc};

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
    pub fn new(title: String) -> Pdf {
        let out = Out::default();
        let writer = Box::into_raw(Box::new(out.clone()));
        let meta = pdf::Metadata { title, producer: "Rally".into(), ..Default::default() };
        // the title and the rest of it are copied, and the document is dropped before the writer is
        let document = pdf::new_document(unsafe { &mut *writer }, Some(unsafe { &*(&meta as *const pdf::Metadata) }));
        Pdf { document: Some(document), writer, out }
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
