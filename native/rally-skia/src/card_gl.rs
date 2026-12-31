//! The graphics card with OpenGL, for GTK (card.rs). The host makes the OpenGL context, for nobody else to use, and has it current whenever it
//! calls a function here. It shows textures, each a copy of a frame, and one that GTK has may not change.
use super::{boxes, on_card, surface, with, Frame, Stale};
use skia_safe::{gpu::{self, gl, DirectContext}, surface::BackendHandleAccess, ColorType, IRect, Surface};
use std::{ffi::{c_char, c_int, c_uint, c_void, CStr}, sync::{atomic::{AtomicBool, Ordering::SeqCst}, Arc}};

/// OpenGL's own order of colours, which every driver can draw on
pub const COLORS: ColorType = ColorType::RGBA8888;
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

/// A copy of a frame that the host shows. held: whether the host still has it, which tells so from wherever it lets go. fence: passed once the
/// copy is made
struct Copy { surface: Surface, texture: c_uint, stale: Stale, held: Arc<AtomicBool>, fence: Sync }
#[derive(Default)]
pub struct Shown(Vec<Copy>);
/// going: copies of frames that are gone, which the host still has
pub struct System { gl: Gl, going: Vec<Copy> }

impl System {
    pub unsafe fn open(load: *const c_void, any: bool) -> Result<(System, DirectContext, String), String> {
        if load.is_null() { return Err("there is no OpenGL here".into()) }
        let load: Load = std::mem::transmute(load);
        let gl = Gl::new(load).ok_or("this OpenGL is older than 3.2")?;
        let name = (gl.text)(RENDERER);
        if name.is_null() { return Err("no OpenGL context is current".into()) }
        let name = CStr::from_ptr(name).to_string_lossy();
        if !any && software(&name) { return Err(format!("OpenGL has no graphics card here: {name}")) }
        let interface = gl::Interface::new_load_with_cstr(|n| load(n.as_ptr())).ok_or("Skia cannot use this OpenGL")?;
        let ctx = gpu::direct_contexts::make_gl(interface, None).ok_or_else(|| format!("Skia cannot draw with {name}"))?;
        Ok((System { gl, going: Vec::new() }, ctx, name.into_owned()))
    }
    pub fn forget(&mut self, shown: Shown) {
        self.going.extend(shown.0);
        self.sweep();
    }
    fn sweep(&mut self) {
        for c in std::mem::take(&mut self.going) {
            if c.held.load(SeqCst) { self.going.push(c) } else if !c.fence.is_null() { unsafe { (self.gl.delete)(c.fence) } }
        }
    }
}
fn software(renderer: &str) -> bool {
    let r = renderer.to_lowercase();
    ["llvmpipe", "softpipe", "swrast", "swiftshader", "software", "basic render"].iter().any(|n| r.contains(n))
}

/// A texture with what the frame holds, for the host to show. rects: what has changed since the last call for this frame, 4 whole pixels
/// each, left, top, right and bottom. out: the texture's name, the fence to wait for before it is read, and what rs_card_shown takes once
/// the host has done with the texture, which is not to change it. The texture and the fence stay ours. -> 1, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_card_show(id: u32, rects: *const i32, nrects: usize, out: *mut usize) -> c_int {
    let rects = boxes(rects, nrects);
    with(0, |_| on_card(|card| {
        card.system.sweep();
        let f = card.frames.all.get_mut(&id).ok_or("no such frame")?;
        let (texture, fence, held) = copy(&mut card.ctx, &card.system.gl, f, &rects)?;
        *out = texture as usize;
        *out.add(1) = fence as usize;
        *out.add(2) = Arc::into_raw(held) as usize;
        Ok(1)
    }))
}
fn copy(ctx: &mut DirectContext, gl: &Gl, f: &mut Frame, changed: &[IRect]) -> Result<(c_uint, Sync, Arc<AtomicBool>), String> {
    let all = IRect::from_wh(f.surface.width(), f.surface.height());
    let copies = &mut f.shown.0;
    for c in copies.iter_mut() { c.stale.add(changed, all) }
    let i = match copies.iter().position(|c| !c.held.load(SeqCst)) {
        Some(i) => i,
        None => {
            let mut surface = surface(ctx, all.width(), all.height()).ok_or("the graphics card gave no memory for a window")?;
            let texture = gpu::surfaces::get_backend_texture(&mut surface, BackendHandleAccess::FlushRead).and_then(|t| t.gl_texture_info()).ok_or("Skia made no OpenGL texture")?.id;
            copies.push(Copy { surface, texture, stale: Stale::all(all), held: Arc::default(), fence: std::ptr::null_mut() });
            copies.len() - 1
        }
    };
    let c = &mut copies[i];
    // the image goes before the next drawing on the frame, which would else make a copy for it
    c.stale.copy(&f.surface.image_snapshot(), &mut c.surface, all);
    ctx.flush_and_submit().map_err(|_| "the graphics card did not take the window's copy")?;
    unsafe {
        if !c.fence.is_null() { (gl.delete)(c.fence) }
        c.fence = (gl.fence)(COMMANDS_COMPLETE, 0);
        if c.fence.is_null() { return Err("the graphics card gave no fence".into()) }
        (gl.flush)();
    }
    c.held.store(true, SeqCst);
    Ok((c.texture, c.fence, c.held.clone()))
}
/// The host has done with a texture. Any thread may call this, with any context current or none, and after rs_card_close too.
#[no_mangle]
pub unsafe extern "C" fn rs_card_shown(held: *const AtomicBool) { if !held.is_null() { Arc::from_raw(held).store(false, SeqCst) } }
