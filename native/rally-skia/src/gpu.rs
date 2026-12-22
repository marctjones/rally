//! Drawing into a Metal texture that the host owns. Every function says when it cannot, and the host then draws on the
//! processor with rs_paint, which needs nothing from here: shaped text and pictures serve both.
use crate::{frame, many, with};
use skia_safe::{gpu::{self, mtl, DirectContext}, ColorType};
use std::{cell::RefCell, ffi::{c_char, c_int, c_void}};
#[link(name = "Metal", kind = "framework")]
extern "C" { fn MTLCreateSystemDefaultDevice() -> *mut c_void; }
#[link(name = "objc")]
extern "C" { pub fn sel_registerName(n: *const c_char) -> *mut c_void; pub fn objc_msgSend(); }
thread_local! { static GPU: RefCell<Option<DirectContext>> = const { RefCell::new(None) }; }

/// Sends an Objective-C message that takes nothing and answers a pointer.
pub unsafe fn ask(o: *mut c_void, name: &std::ffi::CStr) -> *mut c_void {
    let send: extern "C" fn(*mut c_void, *mut c_void) -> *mut c_void = std::mem::transmute(objc_msgSend as *const ());
    send(o, sel_registerName(name.as_ptr()))
}
/// Gets this thread ready to draw with a MTLDevice and a MTLCommandQueue, which it retains; null for the system's own
/// device, and for a queue of its own. -> 1, or 0 when there is no usable GPU
#[no_mangle]
pub unsafe extern "C" fn rs_gpu_open(device: *mut c_void, queue: *mut c_void) -> c_int {
    with(0, |_| {
        let device = if device.is_null() { MTLCreateSystemDefaultDevice() } else { device };
        if device.is_null() { return Err("this machine has no Metal device".into()) }
        let queue = if queue.is_null() { ask(device, c"newCommandQueue") } else { queue };
        if queue.is_null() { return Err("the Metal device gave no command queue".into()) }
        let backend = mtl::BackendContext::new(device as mtl::Handle, queue as mtl::Handle);
        let ctx = gpu::direct_contexts::make_metal(&backend, None).ok_or("Skia cannot draw with this Metal device")?;
        GPU.set(Some(ctx));
        Ok(1)
    })
}
/// As rs_paint, into a MTLTexture (BGRA8Unorm, made to be drawn into) of w x h pixels, over what it holds. wait: 1 to
/// return once the GPU has finished, 0 once the work is with the queue. -> as rs_paint, or the largest value when the
/// GPU cannot draw: it was not opened, or it was lost, and then it has to be opened again
#[no_mangle]
pub unsafe extern "C" fn rs_gpu_paint(texture: *mut c_void, w: c_int, h: c_int, scale: f64, ops: *const f64, len: usize, rects: *const f64, nrects: usize, wait: c_int) -> usize {
    let (ops, rects) = (many(ops, len), many(rects, nrects.saturating_mul(4)));
    with(usize::MAX, |s| GPU.with(|g| {
        let mut g = g.borrow_mut();
        let ctx = g.as_mut().ok_or("the GPU is not open on this thread")?;
        if texture.is_null() || w <= 0 || h <= 0 { return Err(format!("a texture of {w} x {h}")) }
        let target = gpu::backend_render_targets::make_mtl((w, h), &mtl::TextureInfo::new(texture as mtl::Handle));
        let surface = gpu::surfaces::wrap_backend_render_target(ctx, &target, gpu::SurfaceOrigin::TopLeft, ColorType::BGRA8888, None, None);
        let bad = match surface {
            Some(mut surface) => {
                let bad = frame::paint(surface.canvas(), s, scale, ops, rects, frame::On::Gpu);
                let _ = if wait != 0 { ctx.flush_submit_and_sync_cpu() } else { ctx.flush_and_submit() };
                Some(bad)
            }
            None => None,
        };
        if ctx.abandoned() || ctx.oomed() { *g = None; return Err("the GPU was lost, or has no memory left".into()) }
        bad.ok_or_else(|| "Skia cannot draw into this texture".to_string())
    }))
}
/// Lets go of the GPU and all this thread keeps on it. Harmless when it is not open.
#[no_mangle]
pub extern "C" fn rs_gpu_close() { with((), |_| { GPU.set(None); Ok(()) }) }
