//! Drawing on the graphics card with OpenGL, for a host that shows textures: GTK's. The host makes the OpenGL context, for nobody else to
//! use, and has it current whenever it calls a function here. Every function says when it cannot, and the host then draws on the
//! processor with rs_paint, which needs nothing from here: shaped text and pictures serve both.
//!
//! A frame is a texture that stays, drawn on by damage. What the host shows of it is a copy, since a texture that GTK has may not change:
//! each frame has a few, and one that GTK has let go of is brought up to date by what changed since it was last shown.
use crate::{frame, info, many, with};
use skia_safe::{surface::BackendHandleAccess, gpu::{self, gl, DirectContext}, AlphaType, BlendMode, ColorType, IRect, ImageInfo, Paint, Rect, Surface};
use std::{cell::RefCell, collections::HashMap, ffi::{c_char, c_int, c_uint, c_void, CStr}, slice, sync::atomic::{AtomicBool, Ordering::SeqCst}, sync::Arc};

type Load = unsafe extern "C" fn(*const c_char) -> *const c_void;
type Sync = *mut c_void;
/// The few functions of OpenGL that Skia has none for
struct Gl {
    text: unsafe extern "C" fn(c_uint) -> *const c_char,
    fence: unsafe extern "C" fn(c_uint, c_uint) -> Sync,
    delete: unsafe extern "C" fn(Sync),
    flush: unsafe extern "C" fn(),
}
const RENDERER: c_uint = 0x1F01;
const COMMANDS_COMPLETE: c_uint = 0x9117;
impl Gl {
    unsafe fn new(load: Load) -> Option<Gl> {
        unsafe fn find<T>(load: Load, name: &CStr) -> Option<T> {
            let f = load(name.as_ptr());
            if f.is_null() { None } else { Some(std::mem::transmute_copy(&f)) }
        }
        Some(Gl { text: find(load, c"glGetString")?, fence: find(load, c"glFenceSync")?, delete: find(load, c"glDeleteSync")?, flush: find(load, c"glFlush")? })
    }
}

/// A copy of a frame that the host shows. stale: what of the frame has changed since. held: whether the host still has it, which tells
/// so from wherever it lets go. fence: passed once the copy is made
struct Copy { surface: Surface, texture: c_uint, stale: Vec<IRect>, held: Arc<AtomicBool>, fence: Sync }
struct Frame { surface: Surface, copies: Vec<Copy> }
/// going: copies of frames that are gone, which the host still has
struct Card { ctx: DirectContext, gl: Gl, frames: HashMap<u32, Frame>, going: Vec<Copy>, next: u32 }
thread_local! { static CARD: RefCell<Option<Card>> = const { RefCell::new(None) }; }

impl Card {
    fn surface(&mut self, w: c_int, h: c_int) -> Option<Surface> {
        // OpenGL's own order of colours, which every driver can draw on
        let kind = ImageInfo::new((w, h), ColorType::RGBA8888, AlphaType::Premul, None);
        gpu::surfaces::render_target(&mut self.ctx, gpu::Budgeted::No, &kind, None, gpu::SurfaceOrigin::TopLeft, None, false, false)
    }
    fn let_go(&mut self, c: Copy) { if !c.fence.is_null() { unsafe { (self.gl.delete)(c.fence) } } }
    fn sweep(&mut self) {
        for c in std::mem::take(&mut self.going) { if c.held.load(SeqCst) { self.going.push(c) } else { self.let_go(c) } }
    }
}
/// What f does with the card. It is let go of when it turns out to be lost.
fn on_card<R>(f: impl FnOnce(&mut Card) -> Result<R, String>) -> Result<R, String> {
    CARD.with(|c| {
        let mut c = c.borrow_mut();
        let card = c.as_mut().ok_or("the graphics card is not open on this thread")?;
        card.sweep();
        let r = f(card);
        if card.ctx.abandoned() || card.ctx.oomed() { *c = None; return Err("the graphics card was lost, or has no memory left".into()) }
        r
    })
}
fn software(renderer: &str) -> bool {
    let r = renderer.to_lowercase();
    ["llvmpipe", "softpipe", "swrast", "swiftshader", "software"].iter().any(|n| r.contains(n))
}

/// Gets this thread ready to draw in the OpenGL context that is current. load: gives an OpenGL function by its name. any: 1 to take a
/// driver that draws on the processor too, which is slower than rs_paint and serves for tests. -> 1, or 0 when it cannot be used
#[no_mangle]
pub unsafe extern "C" fn rs_card_open(load: Load, any: c_int) -> c_int {
    with(0, |_| {
        let gl = Gl::new(load).ok_or("this OpenGL is older than 3.2")?;
        let name = (gl.text)(RENDERER);
        if name.is_null() { return Err("no OpenGL context is current".into()) }
        let name = CStr::from_ptr(name).to_string_lossy();
        if any == 0 && software(&name) { return Err(format!("OpenGL has no graphics card here: {name}")) }
        let interface = gl::Interface::new_load_with_cstr(|n| load(n.as_ptr())).ok_or("Skia cannot use this OpenGL")?;
        let ctx = gpu::direct_contexts::make_gl(interface, None).ok_or_else(|| format!("Skia cannot draw with {name}"))?;
        CARD.set(Some(Card { ctx, gl, frames: HashMap::new(), going: Vec::new(), next: 1 }));
        Ok(1)
    })
}
/// A frame of w x h pixels, which hold anything. -> its number, or 0
#[no_mangle]
pub extern "C" fn rs_card_frame(w: c_int, h: c_int) -> u32 {
    with(0, |_| on_card(|card| {
        if w <= 0 || h <= 0 || w.max(h) > card.ctx.max_render_target_size() { return Err(format!("the graphics card has no frame of {w} x {h}")) }
        let surface = card.surface(w, h).ok_or("the graphics card gave no memory for a frame")?;
        let id = card.next;
        card.next += 1;
        card.frames.insert(id, Frame { surface, copies: Vec::new() });
        Ok(id)
    }))
}
/// As rs_paint, on a frame. -> as rs_paint, or the largest value when the card cannot draw: then it has to be opened again
#[no_mangle]
pub unsafe extern "C" fn rs_card_paint(id: u32, scale: f64, ops: *const f64, len: usize) -> usize {
    let ops = many(ops, len);
    with(usize::MAX, |s| on_card(|card| {
        let surface = &mut card.frames.get_mut(&id).ok_or("no such frame")?.surface;
        let bad = frame::paint(surface.canvas(), s, scale, ops, &[], frame::On::Gpu);
        card.ctx.flush_and_submit().map_err(|_| "the graphics card did not take the frame")?;
        Ok(bad)
    }))
}
/// Copies a frame's pixels to memory: premultiplied BGRA, rows of stride bytes. -> 1, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_card_read(id: u32, px: *mut u8, stride: usize) -> c_int {
    with(0, |_| on_card(|card| {
        let surface = &mut card.frames.get_mut(&id).ok_or("no such frame")?.surface;
        let (w, h) = (surface.width(), surface.height());
        if px.is_null() || stride < 4 * w as usize { return Err(format!("room for {w} x {h} with rows of {stride} bytes")) }
        let to = slice::from_raw_parts_mut(px, stride * h as usize);
        if !surface.read_pixels(&info(w, h), to, stride, (0, 0)) { return Err("the frame could not be read".into()) }
        Ok(1)
    }))
}
/// A texture with what the frame holds, for the host to show. rects: what has changed since the last call for this frame, 4 whole pixels
/// each, left, top, right and bottom. out: the texture's name, the fence to wait for before it is read, and what rs_card_shown takes once
/// the host has done with the texture, which is not to change it. The texture and the fence stay ours. -> 1, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_card_show(id: u32, rects: *const i32, nrects: usize, out: *mut usize) -> c_int {
    let rects: Vec<IRect> = many(rects, nrects.saturating_mul(4)).chunks_exact(4).map(|r| IRect::new(r[0], r[1], r[2], r[3])).collect();
    with(0, |_| on_card(|card| {
        let mut f = card.frames.remove(&id).ok_or("no such frame")?;
        let shown = copy(card, &mut f, &rects);
        card.frames.insert(id, f);
        let (texture, fence, held) = shown?;
        *out = texture as usize;
        *out.add(1) = fence as usize;
        *out.add(2) = Arc::into_raw(held) as usize;
        Ok(1)
    }))
}
fn copy(card: &mut Card, f: &mut Frame, changed: &[IRect]) -> Result<(c_uint, Sync, Arc<AtomicBool>), String> {
    let all = IRect::from_wh(f.surface.width(), f.surface.height());
    for c in &mut f.copies {
        c.stale.extend_from_slice(changed);
        // one that was not shown for long: all of it, rather than a list that grows
        if c.stale.len() > 64 { c.stale = vec![all] }
    }
    let i = match f.copies.iter().position(|c| !c.held.load(SeqCst)) {
        Some(i) => i,
        None => {
            let mut surface = card.surface(all.width(), all.height()).ok_or("the graphics card gave no memory for a window")?;
            let texture = gpu::surfaces::get_backend_texture(&mut surface, BackendHandleAccess::FlushRead).and_then(|t| t.gl_texture_info()).ok_or("Skia made no OpenGL texture")?.id;
            f.copies.push(Copy { surface, texture, stale: vec![all], held: Arc::default(), fence: std::ptr::null_mut() });
            f.copies.len() - 1
        }
    };
    let c = &mut f.copies[i];
    let image = f.surface.image_snapshot();
    let mut p = Paint::default();
    p.set_blend_mode(BlendMode::Src).set_anti_alias(false);
    for r in std::mem::take(&mut c.stale) {
        if let Some(r) = IRect::intersect(&r, &all) {
            let r = Rect::from(r);
            c.surface.canvas().draw_image_rect(&image, Some((&r, skia_safe::canvas::SrcRectConstraint::Fast)), r, &p);
        }
    }
    drop(image);     // before the next drawing on the frame, which would else make a copy for it
    card.ctx.flush_and_submit().map_err(|_| "the graphics card did not take the window's copy")?;
    unsafe {
        if !c.fence.is_null() { (card.gl.delete)(c.fence) }
        c.fence = (card.gl.fence)(COMMANDS_COMPLETE, 0);
        (card.gl.flush)();
    }
    c.held.store(true, SeqCst);
    Ok((c.texture, c.fence, c.held.clone()))
}
/// The host has done with a texture. Any thread may call this, with any context current or none, and after rs_card_close too.
#[no_mangle]
pub unsafe extern "C" fn rs_card_shown(held: *const AtomicBool) { if !held.is_null() { Arc::from_raw(held).store(false, SeqCst) } }
/// Lets go of a frame. Its copies stay until the host has done with them.
#[no_mangle]
pub extern "C" fn rs_card_forget(id: u32) {
    with((), |_| CARD.with(|c| {
        if let Some(card) = c.borrow_mut().as_mut() {
            if let Some(f) = card.frames.remove(&id) { card.going.extend(f.copies) }
            card.sweep();
        }
        Ok(())
    }))
}
/// Lets go of the card and all this thread keeps on it. Harmless when it is not open.
#[no_mangle]
pub extern "C" fn rs_card_close() { with((), |s| { s.layers.clear(); CARD.set(None); Ok(()) }) }
/// How many bytes of the card's memory Skia keeps for itself: letters, pictures and what it draws with
#[no_mangle]
pub extern "C" fn rs_card_kept() -> usize { with(0, |_| on_card(|card| Ok(card.ctx.resource_cache_usage().resource_bytes))) }
