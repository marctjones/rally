//! Drawing on the graphics card for a host other than the Mac's: with OpenGL for GTK, which shows textures (card_gl.rs), and with Direct3D 12
//! for Windows (card_d3d.rs). What both have is here. Every function says when it cannot, and the host then draws on the processor with rs_paint, which
//! needs nothing from here: shaped text and pictures serve both.
//!
//! A frame is a texture that stays, drawn on by damage. What the host shows of it is a copy, since what the system has may not change: there are a
//! few, and one that comes free is brought up to date by what changed since it was last shown.
use crate::{frame, info, keep, many, with};
use skia_safe::{canvas::SrcRectConstraint, gpu::{self, DirectContext}, BlendMode, Color, Color4f, IRect, Image, Paint, Rect, Surface};
use std::{mem::ManuallyDrop, cell::RefCell, collections::HashMap, ffi::{c_int, c_void}, slice};
#[cfg(target_os = "linux")]
#[path = "card_gl.rs"]
mod system;
#[cfg(windows)]
#[path = "card_d3d.rs"]
mod system;

#[derive(Default)]
struct Frames { all: HashMap<u32, Frame>, last: u32 }
struct Frame { surface: Surface, shown: system::Shown }
struct Card { ctx: DirectContext, name: String, system: system::System, frames: Frames }
// Never dropped by the thread's end: that comes as the process goes, when the driver may have gone before, and Direct3D may not be called at all.
thread_local! { static CARD: ManuallyDrop<RefCell<Option<Card>>> = const { ManuallyDrop::new(RefCell::new(None)) }; }
fn set_card(card: Option<Card>) { CARD.with(|c| *c.borrow_mut() = card) }

/// What f does with the card. It is let go of when it turns out to be lost.
fn on_card<R>(f: impl FnOnce(&mut Card) -> Result<R, String>) -> Result<R, String> {
    CARD.with(|c| {
        let mut c = c.borrow_mut();
        let card = c.as_mut().ok_or("the graphics card is not open on this thread")?;
        let r = f(card);
        if card.ctx.abandoned() || card.ctx.oomed() { *c = None; return Err("the graphics card was lost, or has no memory left".into()) }
        r
    })
}
fn surface(ctx: &mut DirectContext, w: c_int, h: c_int) -> Option<Surface> {
    let kind = info(w, h).with_color_type(system::COLORS);
    gpu::surfaces::render_target(ctx, gpu::Budgeted::No, &kind, None, gpu::SurfaceOrigin::TopLeft, None, false, false)
}

/// Whether the card draws at all, and right: a rectangle on another colour and a copy of it, read back. Drivers are of every age, and this comes before a window shows anything
fn draws(ctx: &mut DirectContext) -> bool {
    let (Some(mut frame), Some(mut shown)) = (surface(ctx, 16, 16), surface(ctx, 16, 16)) else { return false };
    let mut red = Paint::new(Color4f::new(1.0, 0.0, 0.0, 1.0), None);
    red.set_anti_alias(true);
    frame.canvas().clear(Color::BLUE).draw_rect(Rect::new(4.0, 4.0, 12.0, 12.0), &red);
    Stale::all(IRect::from_wh(16, 16)).copy(&frame.image_snapshot(), &mut shown, IRect::from_wh(16, 16));
    let mut px = [0u8; 16 * 16 * 4];
    if !shown.read_pixels(&info(16, 16), &mut px, 64, (0, 0)) || ctx.abandoned() { return false }
    let at = |x: usize, y: usize| { let i = 4 * (16 * y + x); [px[i], px[i + 1], px[i + 2], px[i + 3]] };   // blue, green, red, alpha
    at(8, 8) == [0, 0, 255, 255] && at(5, 10) == [0, 0, 255, 255] && at(1, 8) == [255, 0, 0, 255] && at(8, 14) == [255, 0, 0, 255]
}

/// What of a frame has changed since it was copied to a surface that is shown
struct Stale(Vec<IRect>);
impl Stale {
    fn all(all: IRect) -> Stale { Stale(vec![all]) }
    fn add(&mut self, changed: &[IRect], all: IRect) {
        self.0.extend_from_slice(changed);
        // one that was not shown for long: all of it, rather than a list that grows
        if self.0.len() > 64 { self.0 = vec![all] }
    }
    /// Copies those parts, after which there are none
    fn copy(&mut self, from: &Image, to: &mut Surface, all: IRect) {
        let mut p = Paint::default();
        p.set_blend_mode(BlendMode::Src).set_anti_alias(false);
        for r in std::mem::take(&mut self.0) {
            if let Some(r) = IRect::intersect(&r, &all) {
                let r = Rect::from(r);
                to.canvas().draw_image_rect(from, Some((&r, SrcRectConstraint::Fast)), r, &p);
            }
        }
    }
}
unsafe fn boxes(rects: *const i32, n: usize) -> Vec<IRect> { many(rects, n.saturating_mul(4)).chunks_exact(4).map(|r| IRect::new(r[0], r[1], r[2], r[3])).collect() }

/// Gets this thread ready to draw. load: on Linux what gives an OpenGL function by its name, for the context that is current; else null. any: 1
/// to take a driver that draws on the processor too, which is slower than rs_paint and serves for tests. -> 1, or 0 when there is no card to use
#[no_mangle]
pub unsafe extern "C" fn rs_card_open(load: *const c_void, any: c_int) -> c_int {
    with(0, |_| {
        let (system, mut ctx, name) = system::System::open(load, any != 0)?;
        if !draws(&mut ctx) { return Err(format!("{name} does not draw what it is told to")) }
        set_card(Some(Card { ctx, name, system, frames: Frames::default() }));
        Ok(1)
    })
}
/// What the card calls itself. The bytes are kept as rs_families' are. -> their count
#[no_mangle]
pub unsafe extern "C" fn rs_card_name(out: *mut *const u8) -> usize { with(0, |_| on_card(|card| Ok(keep(card.name.clone().into_bytes(), out)))) }
/// A frame of w x h pixels, which hold anything. -> its number, or 0
#[no_mangle]
pub extern "C" fn rs_card_frame(w: c_int, h: c_int) -> u32 {
    with(0, |_| on_card(|card| {
        if w <= 0 || h <= 0 || w.max(h) > card.ctx.max_render_target_size() { return Err(format!("the graphics card has no frame of {w} x {h}")) }
        let surface = surface(&mut card.ctx, w, h).ok_or("the graphics card gave no memory for a frame")?;
        card.frames.last += 1;
        card.frames.all.insert(card.frames.last, Frame { surface, shown: Default::default() });
        Ok(card.frames.last)
    }))
}
/// As rs_paint, on a frame. -> as rs_paint, or the largest value when the card cannot draw: then it has to be opened again
#[no_mangle]
pub unsafe extern "C" fn rs_card_paint(id: u32, scale: f64, ops: *const f64, len: usize) -> usize {
    let ops = many(ops, len);
    with(usize::MAX, |s| on_card(|card| {
        let surface = &mut card.frames.all.get_mut(&id).ok_or("no such frame")?.surface;
        let bad = frame::paint(surface.canvas(), s, scale, ops, &[], frame::On::Gpu);
        card.ctx.flush_and_submit().map_err(|_| "the graphics card did not take the frame")?;
        Ok(bad)
    }))
}
/// Copies a frame's pixels to memory: premultiplied BGRA, rows of stride bytes. -> 1, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_card_read(id: u32, px: *mut u8, stride: usize) -> c_int {
    with(0, |_| on_card(|card| {
        let surface = &mut card.frames.all.get_mut(&id).ok_or("no such frame")?.surface;
        let (w, h) = (surface.width(), surface.height());
        if px.is_null() || stride < 4 * w as usize { return Err(format!("room for {w} x {h} with rows of {stride} bytes")) }
        let to = slice::from_raw_parts_mut(px, stride * h as usize);
        if !surface.read_pixels(&info(w, h), to, stride, (0, 0)) { return Err("the frame could not be read".into()) }
        Ok(1)
    }))
}
/// Lets go of a frame. What the host shows of it stays until it has done with that.
#[no_mangle]
pub extern "C" fn rs_card_forget(id: u32) {
    with((), |_| CARD.with(|c| {
        if let Some(card) = c.borrow_mut().as_mut() {
            if let Some(f) = card.frames.all.remove(&id) { card.system.forget(f.shown) }
        }
        Ok(())
    }))
}
/// Lets go of the card and all this thread keeps on it. Harmless when it is not open.
#[no_mangle]
pub extern "C" fn rs_card_close() { with((), |s| { s.layers.clear(); set_card(None); Ok(()) }) }
/// How many bytes of the card's memory Skia keeps for itself: letters, pictures and what it draws with
#[no_mangle]
pub extern "C" fn rs_card_kept() -> usize { with(0, |_| on_card(|card| Ok(card.ctx.resource_cache_usage().resource_bytes))) }
