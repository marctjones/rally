//! The graphics card with Direct3D 12, for Windows (card.rs). A window shows a swap chain that DirectComposition lays over what the window has of its own, so
//! that this shows again once the chain is taken away: a chain made for the window itself would keep the window from ever showing GDI's pixels.
use super::{boxes, on_card, with, Stale};
use skia_safe::{gpu::{self, d3d::BackendContext, DirectContext, FlushInfo, Protected}, surface::BackendSurfaceAccess, ColorType, IRect, Surface};
use std::{collections::HashMap, ffi::{c_int, c_void}};
use windows::{core::Interface, Win32::{Foundation::{HWND, RECT}, Graphics::{
    Direct3D::{D3D_FEATURE_LEVEL_11_0}, Direct3D12::*, DirectComposition::*, Dxgi::{Common::*, *}}}};

pub const COLORS: ColorType = ColorType::BGRA8888;
/// A swap chain's buffer, and what of the frame it has yet to get
struct Back { surface: Surface, stale: Stale }
/// frame: the one that is shown. _target and _visual hold the chain to the window
struct Window { chain: IDXGISwapChain3, backs: Vec<Back>, all: IRect, frame: u32, _target: IDCompositionTarget, _visual: IDCompositionVisual }
pub struct System { windows: HashMap<isize, Window>, composition: IDCompositionDevice, queue: ID3D12CommandQueue, factory: IDXGIFactory4 }
pub type Shown = ();
/// One is shown and one waits for the display's next refresh, so with two a frame that comes sooner would have to wait for it
const BUFFERS: u32 = 3;
/// Microsoft's vendor and the device of its driver that draws on the processor, which is not always marked as software where there is no other
const MICROSOFT_BASIC: (u32, u32) = (0x1414, 0x8c);

fn said(what: &str) -> impl Fn(windows::core::Error) -> String + '_ { move |e| format!("{what}: {e}") }

impl System {
    pub unsafe fn open(_load: *const c_void, any: bool) -> Result<(System, DirectContext, String), String> {
        let factory: IDXGIFactory4 = CreateDXGIFactory2(DXGI_CREATE_FACTORY_FLAGS(0)).map_err(said("DXGI"))?;
        let mut why = "Direct3D has no graphics card here".to_string();
        let mut found = None;
        for i in 0.. {
            let Ok(adapter) = nth(&factory, i) else { break };
            let Ok(told) = adapter.GetDesc1() else { continue };
            if told.Flags & DXGI_ADAPTER_FLAG_SOFTWARE.0 as u32 != 0 || (told.VendorId, told.DeviceId) == MICROSOFT_BASIC { continue }
            match device(&adapter) { Ok(d) => { found = Some((adapter, d)); break } Err(e) => why = e }
        }
        if found.is_none() && any {
            let adapter: IDXGIAdapter1 = factory.EnumWarpAdapter().map_err(said("Direct3D's own driver"))?;
            let d = device(&adapter)?;
            found = Some((adapter, d));
        }
        let (adapter, device) = found.ok_or(why)?;
        let name = adapter.GetDesc1().map(|d| String::from_utf16_lossy(&d.Description).trim_end_matches('\0').to_string()).unwrap_or_default();
        let kind = D3D12_COMMAND_QUEUE_DESC { Type: D3D12_COMMAND_LIST_TYPE_DIRECT, ..Default::default() };
        let queue: ID3D12CommandQueue = device.CreateCommandQueue(&kind).map_err(said("Direct3D gave no queue"))?;
        let composition: IDCompositionDevice = DCompositionCreateDevice(None).map_err(said("DirectComposition"))?;
        let backend = BackendContext { adapter, device, queue: queue.clone(), memory_allocator: None, protected_context: Protected::No };
        let ctx = gpu::direct_contexts::make_d3d(&backend, None).ok_or("Skia cannot draw with this Direct3D")?;
        Ok((System { windows: HashMap::new(), composition, queue, factory }, ctx, name))
    }
    pub fn forget(&mut self, _shown: Shown) {}
    unsafe fn window(&self, hwnd: HWND, w: i32, h: i32) -> windows::core::Result<Window> {
        let kind = DXGI_SWAP_CHAIN_DESC1 {
            Width: w as u32, Height: h as u32, Format: DXGI_FORMAT_B8G8R8A8_UNORM, SampleDesc: DXGI_SAMPLE_DESC { Count: 1, Quality: 0 },
            BufferUsage: DXGI_USAGE_RENDER_TARGET_OUTPUT, BufferCount: BUFFERS, Scaling: DXGI_SCALING_STRETCH,
            SwapEffect: DXGI_SWAP_EFFECT_FLIP_SEQUENTIAL, AlphaMode: DXGI_ALPHA_MODE_IGNORE, ..Default::default()
        };
        let chain: IDXGISwapChain3 = self.factory.CreateSwapChainForComposition(&self.queue, &kind, None)?.cast()?;
        // over the window's own pixels, and under a window that lies in it
        let target = self.composition.CreateTargetForHwnd(hwnd, false)?;
        let visual = self.composition.CreateVisual()?;
        visual.SetContent(&chain)?;
        target.SetRoot(&visual)?;
        Ok(Window { chain, backs: Vec::new(), all: IRect::from_wh(w, h), frame: 0, _target: target, _visual: visual })
    }
}
/// The adapters, those that use least power first: drawing windows needs no more
unsafe fn nth(factory: &IDXGIFactory4, i: u32) -> windows::core::Result<IDXGIAdapter1> {
    match factory.cast::<IDXGIFactory6>() {
        Ok(f) => f.EnumAdapterByGpuPreference(i, DXGI_GPU_PREFERENCE_MINIMUM_POWER),
        Err(_) => factory.EnumAdapters1(i),
    }
}
unsafe fn device(adapter: &IDXGIAdapter1) -> Result<ID3D12Device, String> {
    let mut d: Option<ID3D12Device> = None;
    D3D12CreateDevice(adapter, D3D_FEATURE_LEVEL_11_0, &mut d).map_err(said("Direct3D 12"))?;
    d.ok_or_else(|| "Direct3D 12 gave no device".into())
}

/// Shows a frame in a window. rects: as rs_card_show's on Linux. -> 1, or 0
#[no_mangle]
pub unsafe extern "C" fn rs_card_present(window: *mut c_void, id: u32, rects: *const i32, nrects: usize) -> c_int {
    let rects = boxes(rects, nrects);
    with(0, |_| on_card(|card| {
        let (ctx, system) = (&mut card.ctx, &mut card.system);
        let frame = &mut card.frames.all.get_mut(&id).ok_or("no such frame")?.surface;
        let all = IRect::from_wh(frame.width(), frame.height());
        let key = window as isize;
        let first = !system.windows.contains_key(&key);
        if first {
            let made = system.window(HWND(window), all.width(), all.height()).map_err(said("a window's swap chain"))?;
            system.windows.insert(key, made);
        }
        let w = system.windows.get_mut(&key).ok_or("no such window")?;
        if w.all != all {
            // nothing may hold the buffers, the card included, when they change
            w.backs.clear();
            ctx.flush_submit_and_sync_cpu().map_err(|_| "the graphics card did not finish")?;
            w.chain.ResizeBuffers(BUFFERS, all.width() as u32, all.height() as u32, DXGI_FORMAT_B8G8R8A8_UNORM, DXGI_SWAP_CHAIN_FLAG(0)).map_err(said("a window's new size"))?;
            w.all = all;
        }
        let whole = w.backs.is_empty() || w.frame != id;
        if w.backs.is_empty() {
            for i in 0..BUFFERS {
                let buffer: ID3D12Resource = w.chain.GetBuffer(i).map_err(said("a window's buffer"))?;
                let told = gpu::d3d::TextureResourceInfo { format: DXGI_FORMAT_B8G8R8A8_UNORM, level_count: 1, sample_quality_pattern: 0, ..gpu::d3d::TextureResourceInfo::from_resource(buffer) };
                let target = gpu::backend_render_targets::make_d3d((all.width(), all.height()), &told);
                let surface = gpu::surfaces::wrap_backend_render_target(ctx, &target, gpu::SurfaceOrigin::TopLeft, COLORS, None, None).ok_or("Skia cannot draw into a window's buffer")?;
                w.backs.push(Back { surface, stale: Stale::all(all) });
            }
        }
        let changed = if whole { vec![all] } else { rects };
        for b in &mut w.backs { b.stale.add(&changed, all) }
        let b = w.backs.get_mut(w.chain.GetCurrentBackBufferIndex() as usize).ok_or("a buffer that the window does not have")?;
        b.stale.copy(&frame.image_snapshot(), &mut b.surface, all);
        ctx.flush_surface_with_access(&mut b.surface, BackendSurfaceAccess::Present, &FlushInfo::default()).map_err(|_| "the graphics card did not take the window's copy")?;
        ctx.submit(gpu::SyncCpu::No);
        let mut dirty: Vec<RECT> = changed.iter().filter_map(|r| IRect::intersect(r, &all)).map(|r| RECT { left: r.left, top: r.top, right: r.right, bottom: r.bottom }).collect();
        let told = if whole { DXGI_PRESENT_PARAMETERS::default() } else { DXGI_PRESENT_PARAMETERS { DirtyRectsCount: dirty.len() as u32, pDirtyRects: dirty.as_mut_ptr(), ..Default::default() } };
        w.chain.Present1(0, DXGI_PRESENT(0), &told).ok().map_err(said("showing a frame"))?;
        w.frame = id;
        if first { system.composition.Commit().map_err(said("DirectComposition"))? }
        Ok(1)
    }))
}
/// The window goes, or shows pixels of its own from now on. Harmless for one that showed no frame.
#[no_mangle]
pub extern "C" fn rs_card_unpresent(window: *mut c_void) {
    with((), |_| on_card(|card| {
        if let Some(w) = card.system.windows.remove(&(window as isize)) {
            let _ = card.ctx.flush_submit_and_sync_cpu();
            drop(w);
            let _ = unsafe { card.system.composition.Commit() };
        }
        Ok(())
    }))
}
