//! Skia behind a small C interface, for Rally's renderer. The README beside this says what each function takes.
//! State is per thread: a thread's shaped text and pictures are its own. Nothing here unwinds into its caller: a panic
//! becomes the function's "could not" answer, and rs_error says why.
use skia_safe::{images, surfaces, AlphaType, ColorType, Data, Image, ImageInfo};
use std::{cell::RefCell, collections::HashMap, ffi::c_int, panic, slice};

mod frame;
#[cfg(target_os = "macos")]
mod gpu;
#[cfg(test)]
mod tests;
mod text;

struct State { fonts: text::Fonts, texts: HashMap<u32, text::Shaped>, images: HashMap<u32, Image>, next: u32, error: String, pdf: Vec<u8> }
impl State {
    fn new() -> State { State { fonts: text::Fonts::new(), texts: HashMap::new(), images: HashMap::new(), next: 1, error: String::new(), pdf: Vec::new() } }
    fn id(&mut self) -> u32 { let i = self.next; self.next += 1; i }
}
thread_local! { static STATE: RefCell<State> = RefCell::new(State::new()); }

/// Runs f on the thread's state. What it says is wrong, and a panic, are kept for rs_error, and `bad` is the answer.
fn with<R>(bad: R, f: impl FnOnce(&mut State) -> Result<R, String>) -> R {
    let r = panic::catch_unwind(panic::AssertUnwindSafe(|| STATE.with(|s| f(&mut s.borrow_mut()))));
    let error = match r {
        Ok(Ok(v)) => return v,
        Ok(Err(e)) => e,
        Err(p) => p.downcast_ref::<String>().cloned().or_else(|| p.downcast_ref::<&str>().map(|s| s.to_string())).unwrap_or_default(),
    };
    STATE.with(|s| s.borrow_mut().error = error);
    bad
}
/// n values at p; none when n is 0, whatever p is.
unsafe fn many<'a, T>(p: *const T, n: usize) -> &'a [T] { if n == 0 || p.is_null() { &[] } else { slice::from_raw_parts(p, n) } }

/// Why the last call that could not do its work could not: the bytes are kept until the next such call. -> their count
#[no_mangle]
pub unsafe extern "C" fn rs_error(out: *mut *const u8) -> usize { STATE.with(|s| { let s = s.borrow(); *out = s.error.as_ptr(); s.error.len() }) }

/// A font file's bytes, known from now on by the family name. -> 1 when it could be read
#[no_mangle]
pub unsafe extern "C" fn rs_font(bytes: *const u8, len: usize, family: *const u8, family_len: usize) -> c_int {
    let (bytes, family) = (many(bytes, len), many(family, family_len));
    with(0, |s| s.fonts.add(bytes, &String::from_utf8_lossy(family)).map(|_| 1))
}
/// Shapes a paragraph (text.rs says what the words are). -> its id, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_shape(bytes: *const u8, len: usize, runs: *const f64, nruns: usize, families: *const u8, families_len: usize,
                                  width: f64, direction: c_int, out: *mut f64, room: usize) -> u32 {
    let (bytes, runs, families) = (many(bytes, len), many(runs, nruns.saturating_mul(text::RUN)), many(families, families_len));
    let out = slice::from_raw_parts_mut(out, room);
    with(0, |s| {
        let t = text::Shaped::new(&s.fonts, bytes, runs, families, width, direction)?;
        t.tell_lines(out);
        let id = s.id();
        s.texts.insert(id, t);
        Ok(id)
    })
}
/// The lines of a shaped paragraph again, for one with more than there was room for. -> the words that takes
#[no_mangle]
pub unsafe extern "C" fn rs_lines(id: u32, out: *mut f64, room: usize) -> usize {
    let out = slice::from_raw_parts_mut(out, room);
    with(0, |s| Ok(s.texts.get(&id).ok_or("no such text")?.tell_lines(out)))
}
/// The glyph clusters of a shaped paragraph. -> the words that takes, more than `room` when they did not fit
#[no_mangle]
pub unsafe extern "C" fn rs_clusters(id: u32, out: *mut f64, room: usize) -> usize {
    let out = slice::from_raw_parts_mut(out, room);
    with(0, |s| Ok(s.texts.get_mut(&id).ok_or("no such text")?.tell_clusters(out)))
}
/// Lets go of a shaped paragraph or a picture. An id that is not one is passed over.
#[no_mangle]
pub extern "C" fn rs_forget(id: u32) { with((), |s| { s.texts.remove(&id); s.images.remove(&id); Ok(()) }) }

/// Pixels (premultiplied BGRA), copied, as a picture to draw. -> its id, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_image(px: *const u8, w: c_int, h: c_int, stride: usize) -> u32 {
    with(0, |s| {
        if w <= 0 || h <= 0 || stride < 4 * w as usize { return Err(format!("a picture of {w} x {h} with rows of {stride} bytes")) }
        let data = Data::new_copy(many(px, stride * h as usize));
        let im = images::raster_from_data(&info(w, h), data, stride).ok_or("Skia took no such picture")?;
        let id = s.id();
        s.images.insert(id, im);
        Ok(id)
    })
}
fn info(w: c_int, h: c_int) -> ImageInfo { ImageInfo::new((w, h), ColorType::BGRA8888, AlphaType::Premul, None) }

/// Lays a display list (frame.rs) on w x h pixels, `scale` of them to a unit. rects: the damage, 4 words each, in units;
/// none for all. -> 0, or 1 more than the word the list could not be read at. What came before it has been drawn.
#[no_mangle]
pub unsafe extern "C" fn rs_paint(px: *mut u8, w: c_int, h: c_int, stride: usize, scale: f64, ops: *const f64, len: usize, rects: *const f64, nrects: usize) -> usize {
    let (ops, rects) = (many(ops, len), many(rects, nrects.saturating_mul(4)));
    with(1, |s| {
        if px.is_null() || w <= 0 || h <= 0 || stride < 4 * w as usize { return Err(format!("a frame of {w} x {h} with rows of {stride} bytes")) }
        let mut surface = surfaces::wrap_pixels(&info(w, h), slice::from_raw_parts_mut(px, stride * h as usize), stride, None).ok_or("Skia took no such frame")?;
        Ok(frame::paint(surface.canvas(), s, scale, ops, rects, frame::On::Pixels))
    })
}
/// A PDF. pages: for each, 3 words: width, height, and how many words of ops are its display list. title: may be empty.
/// The bytes are kept until the next PDF. -> their count, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_pdf(pages: *const f64, npages: usize, ops: *const f64, len: usize, title: *const u8, title_len: usize, out: *mut *const u8) -> usize {
    let (pages, ops) = (many(pages, npages.saturating_mul(3)), many(ops, len));
    let title = String::from_utf8_lossy(many(title, title_len)).into_owned();
    with(0, |s| {
        let mut bytes = Vec::new();
        let meta = skia_safe::pdf::Metadata { title, producer: "Rally".into(), ..Default::default() };
        let mut doc = skia_safe::pdf::new_document(&mut bytes, Some(&meta));
        let mut at = 0usize;
        for p in pages.chunks_exact(3) {
            let list = ops.get(at..at.saturating_add(p[2] as usize)).ok_or("a page's list runs past the end")?;
            let mut page = doc.begin_page((p[0] as f32, p[1] as f32), None);
            let bad = frame::paint(page.canvas(), s, 1.0, list, &[], frame::On::Paper);
            doc = page.end_page();
            if bad > 0 { return Err(format!("a page's list could not be read at word {}", at + bad - 1)) }
            at += list.len();
        }
        doc.close();
        s.pdf = bytes;
        *out = s.pdf.as_ptr();
        Ok(s.pdf.len())
    })
}
