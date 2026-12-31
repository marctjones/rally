//! Skia behind a small C interface, for Rally's renderer. The README beside this says what each function takes.
//! Any thread may call: shaped text, pictures and fonts are shared, and one lock lets one call at them at a time. Nothing here
//! unwinds into its caller: a panic becomes the function's "could not" answer, and rs_error says why.
use skia_safe::{graphics, images, surfaces, AlphaType, Codec, Color, ColorSpace, ColorType, Data, EncodedImageFormat, EncodedOrigin, Image, ImageInfo};
use std::{cell::RefCell, collections::HashMap, ffi::c_int, panic, slice, sync::{LazyLock, Mutex, PoisonError}};

#[cfg(any(target_os = "linux", windows))]
mod card;
mod frame;
#[cfg(target_os = "macos")]
mod gpu;
mod pdf;
mod shapes;
#[cfg(test)]
mod tests;
mod text;
mod xps;

struct State { fonts: text::Fonts, texts: HashMap<u32, text::Shaped>, images: HashMap<u32, Image>, layers: HashMap<u32, frame::Layer>, documents: HashMap<u32, xps::Document>, pdfs: HashMap<u32, pdf::Pdf>, next: u32 }
/// How many bytes of drawn letters Skia keeps. Its own limit is 2 MB: a window of Chinese text at two pixels to a unit takes more, and was drawn
/// letter by letter again every few frames, for 40 to 50 ms (rally #760).
const LETTERS: usize = 32 << 20;
impl State {
    fn new() -> State { graphics::set_font_cache_limit(LETTERS); State { fonts: text::Fonts::new(), texts: HashMap::new(), images: HashMap::new(), layers: HashMap::new(), documents: HashMap::new(), pdfs: HashMap::new(), next: 1 } }
    fn id(&mut self) -> u32 { let i = self.next; self.next += 1; i }
}
/// Skia's objects may go from thread to thread as long as one at a time uses them, which the lock sees to.
struct Shared(State);
unsafe impl Send for Shared {}
static STATE: LazyLock<Mutex<Shared>> = LazyLock::new(|| Mutex::new(Shared(State::new())));
thread_local! {
    static ERROR: RefCell<String> = const { RefCell::new(String::new()) };
    static KEPT: RefCell<Vec<u8>> = const { RefCell::new(Vec::new()) };
}
/// Keeps bytes for the caller to copy, until this thread's next answer of this kind. -> their count
unsafe fn keep(bytes: Vec<u8>, out: *mut *const u8) -> usize { KEPT.with(|k| { *k.borrow_mut() = bytes; let k = k.borrow(); *out = k.as_ptr(); k.len() }) }

/// Runs f on the state. What it says is wrong, and a panic, are kept for rs_error, and `bad` is the answer.
fn with<R>(bad: R, f: impl FnOnce(&mut State) -> Result<R, String>) -> R {
    let r = panic::catch_unwind(panic::AssertUnwindSafe(|| f(&mut STATE.lock().unwrap_or_else(PoisonError::into_inner).0)));
    let error = match r {
        Ok(Ok(v)) => return v,
        Ok(Err(e)) => e,
        Err(p) => p.downcast_ref::<String>().cloned().or_else(|| p.downcast_ref::<&str>().map(|s| s.to_string())).unwrap_or_default(),
    };
    ERROR.set(error);
    bad
}
/// n values at p; none when n is 0, whatever p is.
unsafe fn many<'a, T>(p: *const T, n: usize) -> &'a [T] { if n == 0 || p.is_null() { &[] } else { slice::from_raw_parts(p, n) } }
unsafe fn many_mut<'a, T>(p: *mut T, n: usize) -> &'a mut [T] { if n == 0 || p.is_null() { &mut [] } else { slice::from_raw_parts_mut(p, n) } }

/// The number of this interface. It goes up when a function here takes or answers something else, so that a caller made for
/// another one can tell.
#[no_mangle]
pub extern "C" fn rs_interface() -> c_int { 10 }
/// Why this thread's last call that could not do its work could not: the bytes are kept until the next such call. -> their count
#[no_mangle]
pub unsafe extern "C" fn rs_error(out: *mut *const u8) -> usize { ERROR.with(|e| { let e = e.borrow(); *out = e.as_ptr(); e.len() }) }

/// A font file's bytes, known from now on by the family name. -> 1 when it could be read
#[no_mangle]
pub unsafe extern "C" fn rs_font(bytes: *const u8, len: usize, family: *const u8, family_len: usize) -> c_int {
    let (bytes, family) = (many(bytes, len), many(family, family_len));
    with(0, |s| {
        for t in s.texts.values_mut() { t.keep(&s.fonts)? }
        s.fonts.add(bytes, &String::from_utf8_lossy(family)).map(|_| 1)
    })
}
/// The families text can be drawn in, a line each. The bytes are kept as rs_pdf_page's are. -> their count
#[no_mangle]
pub unsafe extern "C" fn rs_families(out: *mut *const u8) -> usize { with(0, |s| Ok(keep(s.fonts.names().join("\n").into_bytes(), out))) }
/// Shapes a paragraph (text.rs says what the words are), wrapped at a width, or not with one below 0. indent: how far its first
/// line is set in, or, below 0, its other lines. justify: 1 to widen the spaces of the lines that wrap, so that they fill the width.
/// -> its id, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_shape(bytes: *const u8, len: usize, runs: *const f64, nruns: usize, families: *const u8, families_len: usize,
                                  width: f64, indent: f64, direction: c_int, justify: c_int, out: *mut f64, room: usize) -> u32 {
    let (bytes, runs, families) = (many(bytes, len), many(runs, nruns.saturating_mul(text::RUN)), many(families, families_len));
    let out = many_mut(out, room);
    with(0, |s| {
        let t = text::Shaped::new(&s.fonts, bytes, runs, families, width, indent, direction, justify != 0)?;
        t.tell_lines(out);
        let id = s.id();
        s.texts.insert(id, t);
        Ok(id)
    })
}
/// The lines of a shaped paragraph again, for one with more than there was room for. -> the words that takes
#[no_mangle]
pub unsafe extern "C" fn rs_lines(id: u32, out: *mut f64, room: usize) -> usize {
    let out = many_mut(out, room);
    with(0, |s| Ok(s.texts.get(&id).ok_or("no such text")?.tell_lines(out)))
}
/// The glyph clusters of a shaped paragraph. -> the words that takes, more than `room` when they did not fit
#[no_mangle]
pub unsafe extern "C" fn rs_clusters(id: u32, out: *mut f64, room: usize) -> usize {
    let out = many_mut(out, room);
    with(0, |s| s.texts.get_mut(&id).ok_or("no such text")?.tell_clusters(&s.fonts, out))
}
/// Lets go of a shaped paragraph or a picture. An id that is not one is passed over.
#[no_mangle]
pub extern "C" fn rs_forget(id: u32) { with((), |s| { s.texts.remove(&id); s.images.remove(&id); s.layers.remove(&id); Ok(()) }) }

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
/// A picture in a file's bytes. most: how many pixels it may have, looked at before there is room made for any. size: gets its
/// width and height; out: its pixels, premultiplied BGRA in sRGB, 4 bytes for each and none between rows, kept as rs_pdf_page's are.
/// -> the count of those bytes, or 0. Then size is that of a picture with more pixels than `most`, or 0 and 0 for one that cannot be read
#[no_mangle]
pub unsafe extern "C" fn rs_decode(bytes: *const u8, len: usize, most: u64, size: *mut c_int, out: *mut *const u8) -> usize {
    let (bytes, size) = (many(bytes, len), slice::from_raw_parts_mut(size, 2));
    size.fill(0);
    with(0, |_| {
        let im = Image::from_encoded(Data::new_copy(bytes)).ok_or("not a picture Skia reads")?;
        let (w, h) = (im.width(), im.height());     // from the file's header: Skia reads the pixels when they are asked for
        if w as u64 * h as u64 > most {
            size.copy_from_slice(&[w, h]);
            return Err(format!("a picture of {w} x {h} has more than {most} pixels"))
        }
        let row = 4 * w as usize;
        let mut px = Vec::new();
        px.try_reserve_exact(row * h as usize).map_err(|_| "no memory for the picture")?;
        px.resize(row * h as usize, 0u8);
        // the colours that a file's profile means, as sRGB has them; one without a profile is taken for sRGB, and stays as it is
        if !im.read_pixels(&info(w, h).with_color_space(ColorSpace::new_srgb()), &mut px, row, (0, 0), skia_safe::image::CachingHint::Disallow) { return Err("the picture is damaged".into()) }
        size.copy_from_slice(&[w, h]);
        Ok(keep(px, out))
    })
}

/// What two paths have together: how 0 all that is in either, 1 what is in both, 2 what is in the first alone. The words of each are a path's steps
/// (frame.rs, operation 6). out: gets the steps, as bytes of f64 words kept as rs_pdf_page's are. -> the count of the bytes, or the largest value
/// when it could not be worked out
#[no_mangle]
pub unsafe extern "C" fn rs_path_join(a: *const f64, na: usize, b: *const f64, nb: usize, how: c_int, out: *mut *const u8) -> usize {
    let (a, b) = (many(a, na), many(b, nb));
    with(usize::MAX, |_| Ok(keep(shapes::joined(a, b, how)?.iter().flat_map(|w| w.to_ne_bytes()).collect(), out)))
}
/// Whether x y is inside a path, by its own rule -> 1 or 0
#[no_mangle]
pub unsafe extern "C" fn rs_path_contains(a: *const f64, na: usize, x: f64, y: f64) -> c_int {
    let a = many(a, na);
    with(0, |_| Ok(frame::read_steps(a, 0.0, 0.0).ok_or("no path")?.contains(frame::point(x, y)) as c_int))
}
/// How long a path is. out: gets 4 words: the place `far` along it, or its end, and which way it goes there; all 0 when it has no length
#[no_mangle]
pub unsafe extern "C" fn rs_path_along(a: *const f64, na: usize, far: f64, out: *mut f64) -> f64 {
    let (a, out) = (many(a, na), many_mut(out, 4));
    out.fill(0.0);
    with(-1.0, |_| { let (long, at) = shapes::along(a, far)?; out.copy_from_slice(&at); Ok(long) })
}

/// An id for a picture that rs_paint and rs_gpu_paint keep from one frame to the next (operation 17), until rs_forget. -> 0 when it cannot
#[no_mangle]
pub extern "C" fn rs_layer() -> u32 { with(0, |s| Ok(s.id())) }
/// A photo in a JPEG file's bytes, for pages alone: its size in pixels is that of the picture that rs_decode gives. A PDF is given these very
/// bytes, unless the file says that it is turned or has colours that are not sRGB's: then the photo as it should look, as a JPEG again. -> its
/// id, which stands for a picture's, or 0 when it is no such file
#[no_mangle]
pub unsafe extern "C" fn rs_photo(bytes: *const u8, len: usize) -> u32 {
    with(0, |s| {
        let data = Data::new_copy(many(bytes, len));
        let codec = Codec::from_data(data.clone()).ok_or("not a picture Skia reads")?;
        if codec.encoded_format() != EncodedImageFormat::JPEG { return Err("not a JPEG".into()) }
        let plain = codec.origin() == EncodedOrigin::TopLeft && codec.info().color_space().is_none_or(|c| c.is_srgb());
        let mut im = Image::from_encoded(data).ok_or("not a picture Skia reads")?;
        if !plain {
            let (w, h) = (im.width(), im.height());
            let mut upright = surfaces::raster(&ImageInfo::new((w, h), ColorType::BGRA8888, AlphaType::Premul, ColorSpace::new_srgb()), None, None).ok_or("no memory for the photo")?;
            upright.canvas().draw_image(&im, (0, 0), None);
            let file = upright.image_snapshot().encode(None, EncodedImageFormat::JPEG, 95).ok_or("Skia could not write the photo")?;
            im = Image::from_encoded(file).ok_or("Skia could not read the photo again")?;
        }
        let id = s.id();
        s.images.insert(id, im);
        Ok(id)
    })
}
/// Pixels as rs_image takes them, as the bytes of a PNG file, or with jpeg 1 of a JPEG one, on white where they let the ground
/// through. The bytes are kept as rs_pdf_page's are. -> their count, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_encode(px: *const u8, w: c_int, h: c_int, stride: usize, jpeg: c_int, out: *mut *const u8) -> usize {
    with(0, |_| {
        if w <= 0 || h <= 0 || stride < 4 * w as usize { return Err(format!("a picture of {w} x {h} with rows of {stride} bytes")) }
        let mut im = images::raster_from_data(&info(w, h), Data::new_copy(many(px, stride * h as usize)), stride).ok_or("Skia took no such picture")?;
        if jpeg != 0 {
            let mut ground = surfaces::raster_n32_premul((w, h)).ok_or("no memory for the picture")?;
            ground.canvas().clear(Color::WHITE).draw_image(&im, (0, 0), None);
            im = ground.image_snapshot();
        }
        let format = if jpeg != 0 { EncodedImageFormat::JPEG } else { EncodedImageFormat::PNG };
        let file = im.encode(None, format, 90).ok_or("Skia could not write the picture")?;
        Ok(keep(file.as_bytes().to_vec(), out))
    })
}
fn info(w: c_int, h: c_int) -> ImageInfo { ImageInfo::new((w, h), ColorType::BGRA8888, AlphaType::Premul, None) }

/// Lays a display list (frame.rs) on w x h pixels, `scale` of them to a unit. A list that is to change a part of them only says so
/// itself, with a clip (operation 9). -> 0, or 1 more than the word the list could not be read at. What came before it has been drawn.
/// # Safety
/// px has stride x h bytes that nothing else reads or writes until this returns, and ops has len words.
#[no_mangle]
pub unsafe extern "C" fn rs_paint(px: *mut u8, w: c_int, h: c_int, stride: usize, scale: f64, ops: *const f64, len: usize) -> usize {
    let ops = many(ops, len);
    with(1, |s| {
        if px.is_null() || w <= 0 || h <= 0 || stride < 4 * w as usize { return Err(format!("a frame of {w} x {h} with rows of {stride} bytes")) }
        let frame = frame::Frame { px, wide: w, high: h, stride };
        frame::paint_pixels(frame, s, scale, ops, frame::bands).ok_or("Skia took no such frame".into())
    })
}
/// A PDF, written a page at a time. told: its title, structure and so on, as pdf.rs says. -> its id, which rs_pdf_end ends, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_pdf(told: *const u8, told_len: usize) -> u32 {
    let told = String::from_utf8_lossy(many(told, told_len));
    with(0, |s| { let made = pdf::Pdf::new(&told)?; let id = s.id(); s.pdfs.insert(id, made); Ok(id) })
}
/// A page of it, of a size in points. out: gets the bytes that come next in its file, kept until this thread's next bytes of a document,
/// a picture or a list of families; n: their count, which may be 0. -> 1, or 0 when the page could not be written
#[no_mangle]
pub unsafe extern "C" fn rs_pdf_page(id: u32, width: f64, height: f64, ops: *const f64, len: usize, out: *mut *const u8, n: *mut usize) -> c_int {
    let ops = many(ops, len);
    with(0, |s| {
        let mut d = s.pdfs.remove(&id).ok_or("no such document")?;
        let next = d.page(s, width, height, ops);
        s.pdfs.insert(id, d);
        *n = keep(next?, out);
        Ok(1)
    })
}
/// Its end, also of one that is given up. -> the count of the file's last bytes, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_pdf_end(id: u32, out: *mut *const u8) -> usize { with(0, |s| { let d = s.pdfs.remove(&id).ok_or("no such document")?; Ok(keep(d.end(), out)) }) }
/// An XPS document, which is what Windows prints, written a page at a time (xps.rs). -> its id, which rs_xps_end ends
#[no_mangle]
pub extern "C" fn rs_xps() -> u32 { with(0, |s| { let id = s.id(); s.documents.insert(id, xps::Document::default()); Ok(id) }) }
/// A page of it, of a size in points. -> the count of the bytes that come next in its file, which are kept as rs_pdf_page's are, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_xps_page(id: u32, width: f64, height: f64, ops: *const f64, len: usize, out: *mut *const u8) -> usize {
    let ops = many(ops, len);
    with(0, |s| {
        let mut d = s.documents.remove(&id).ok_or("no such document")?;
        let next = xps::page(s, &mut d, width, height, ops);
        s.documents.insert(id, d);
        Ok(keep(next?, out))
    })
}
/// Its end, also of one that is given up. title: may be empty. -> the count of the file's last bytes, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_xps_end(id: u32, title: *const u8, title_len: usize, out: *mut *const u8) -> usize {
    let title = String::from_utf8_lossy(many(title, title_len));
    with(0, |s| { let d = s.documents.remove(&id).ok_or("no such document")?; Ok(keep(xps::end(d, &title), out)) })
}
