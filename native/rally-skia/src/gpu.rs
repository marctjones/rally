//! TRIAL, to compare only: the same frame on the GPU, off screen.
use super::*;
use skia_safe::gpu::{self, mtl, DirectContext};
use std::ffi::{c_char, c_void};
#[link(name = "Metal", kind = "framework")]
extern "C" { fn MTLCreateSystemDefaultDevice() -> *mut c_void; }
#[link(name = "objc")]
extern "C" { fn sel_registerName(n: *const c_char) -> *mut c_void; fn objc_msgSend(o: *mut c_void, s: *mut c_void) -> *mut c_void; }
thread_local! { static GPU: RefCell<Option<(DirectContext, skia_safe::Surface)>> = const { RefCell::new(None) }; }

/// Draws the list on a GPU surface that is kept, and waits until the GPU has finished. -> as rs_paint. px: when not null,
/// the pixels are read back into it.
#[no_mangle]
pub unsafe extern "C" fn rs_paint_gpu(w: c_int, h: c_int, scale: f64, ops: *const f64, len: usize, px: *mut u8) -> usize {
    GPU.with(|g| {
        let mut g = g.borrow_mut();
        let (ctx, s) = g.get_or_insert_with(|| {
            let dev = MTLCreateSystemDefaultDevice();
            let queue = objc_msgSend(dev, sel_registerName(c"newCommandQueue".as_ptr()));
            let back = mtl::BackendContext::new(dev as mtl::Handle, queue as mtl::Handle);
            let mut ctx = gpu::direct_contexts::make_metal(&back, None).expect("a Metal context");
            let info = ImageInfo::new((w, h), ColorType::BGRA8888, AlphaType::Premul, None);
            let s = gpu::surfaces::render_target(&mut ctx, gpu::Budgeted::Yes, &info, None, None, None, None, None).expect("a surface");
            (ctx, s)
        });
        let r = frame(s.canvas(), scale, slice::from_raw_parts(ops, len), &[]);
        let _ = ctx.flush_submit_and_sync_cpu();
        if !px.is_null() {
            let info = ImageInfo::new((w, h), ColorType::BGRA8888, AlphaType::Premul, None);
            s.read_pixels(&info, slice::from_raw_parts_mut(px, w as usize * 4 * h as usize), w as usize * 4, (0, 0));
        }
        r
    })
}
