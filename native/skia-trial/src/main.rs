//! Tries, on every system, the parts of Skia that Rally's review had set aside: speed on the processor and, on a Mac, on
//! Metal; a hash of the pixels, to see where systems differ; and a sheet of pictures in out/.
use skia_safe::{canvas::*, gradient::{Colors, Gradient, Interpolation, interpolation}, image_filters as f, runtime_effect::*, textlayout::*, *};
use std::time::Instant;
const W: i32 = 1200; const H: i32 = 800;
const NOISE: &str = "uniform float2 size; uniform float t; uniform float4 a; uniform float4 b;
float h(float2 p){return fract(sin(dot(p,float2(127.1,311.7)))*43758.5453);}
float n(float2 p){float2 i=floor(p),f=fract(p);f=f*f*(3-2*f);return mix(mix(h(i),h(i+float2(1,0)),f.x),mix(h(i+float2(0,1)),h(i+float2(1,1)),f.x),f.y);}
half4 main(float2 p){float2 q=p/size*6;float v=0.5*n(q+t)+0.25*n(2*q)+0.125*n(4*q)+0.0625*n(8*q);return half4(mix(a,b,v));}";
const RIPPLE: &str = "uniform shader src; uniform float2 c; half4 main(float2 p){float2 d=p-c;float r=length(d);return src.eval(p+d/max(r,1)*6*sin(r/12));}";
const SIMPLE: &str = "uniform float2 size; uniform float4 a; uniform float4 b; half4 main(float2 p){return half4(mix(a,b,p.x/size.x));}";
fn med(v: &mut Vec<f64>) -> f64 { v.sort_by(|a, b| a.partial_cmp(b).unwrap()); v[v.len() / 2] }
fn floats(v: &[f32]) -> Data { Data::new_copy(&v.iter().flat_map(|x| x.to_ne_bytes()).collect::<Vec<_>>()) }
fn scene(c: &Canvas, card: &Image) { c.draw_image(card, (0, 0), None); }
fn card() -> Image {
    let mut s = surfaces::raster_n32_premul((W, H)).unwrap(); let c = s.canvas();
    let mut p = Paint::default(); p.set_anti_alias(true);
    for i in 0..12 { for j in 0..8 { p.set_color(Color::from_rgb((i * 20) as u8, (90 + j * 18) as u8, 210 - (i * 9) as u8));
        c.draw_round_rect(Rect::from_xywh(i as f32 * 100. + 10., j as f32 * 100. + 10., 80., 80.), 14., 14., &p); } }
    s.image_snapshot()
}
type Draw = Box<dyn Fn(&Canvas)>;
fn filtered(name: &'static str, flt: Option<ImageFilter>, im: &Image) -> (&'static str, Draw) {
    let im = im.clone(); let mut p = Paint::default(); p.set_image_filter(flt.unwrap_or_else(|| panic!("{name}")));
    (name, Box::new(move |c| { c.save_layer(&SaveLayerRec::default().paint(&p)); scene(c, &im); c.restore(); }))
}
fn shaded(name: &'static str, s: Option<Shader>) -> (&'static str, Draw) {
    let mut p = Paint::default(); p.set_shader(s.unwrap_or_else(|| panic!("{name}"))); (name, Box::new(move |c| { c.draw_paint(&p); }))
}
fn cases() -> Vec<(&'static str, Draw)> {
    let im = card(); let mut v: Vec<(&'static str, Draw)> = vec![];
    let (a, b) = (Color4f::new(0.1, 0.2, 0.95, 1.), Color4f::new(0.98, 0.85, 0.1, 1.)); let cols = [a, b];
    let ip = |cs| Interpolation { in_premul: interpolation::InPremul::No, color_space: cs, hue_method: interpolation::HueMethod::Shorter };
    let grad = |cs| Gradient::new(Colors::new(&cols, None, TileMode::Clamp, None), ip(cs));
    let ends = (Point::new(0., 0.), Point::new(W as f32, 0.));
    use interpolation::ColorSpace as I;
    v.push(shaded("gradient, as Rally draws it", shaders::linear_gradient(ends, &grad(I::Destination), None)));
    v.push(shaded("gradient, Oklab", shaders::linear_gradient(ends, &grad(I::OKLab), None)));
    v.push(shaded("gradient, around a point", shaders::sweep_gradient((600., 400.), (0., 360.), &grad(I::OKLab), None)));
    let sz = [W as f32, H as f32]; let ab = [0.1, 0.2, 0.95, 1., 0.98, 0.85, 0.1, 1.];
    let e = RuntimeEffect::make_for_shader(SIMPLE, None).unwrap();
    v.push(shaded("own shader, the same gradient", e.make_shader(floats(&[&sz[..], &ab[..]].concat()), &[], None)));
    let e = RuntimeEffect::make_for_shader(NOISE, None).unwrap();
    v.push(shaded("own shader, clouds", e.make_shader(floats(&[&sz[..], &[0.3], &ab[..]].concat()), &[], None)));
    v.push(shaded("noise, built in", shaders::fractal_noise((0.01, 0.01), 4, 2., None)));
    v.push(("a picture, no effect", { let im = im.clone(); Box::new(move |c| scene(c, &im)) }));
    v.push(filtered("blur 8", f::blur((8., 8.), None, None, None), &im));
    v.push(filtered("shadow", f::drop_shadow((6., 6.), (5., 5.), Color4f::new(0., 0., 0., 0.5), None, None, None), &im));
    let e = RuntimeEffect::make_for_shader(RIPPLE, None).unwrap(); let mut rb = RuntimeShaderBuilder::new(e); rb.set_uniform_float("c", &[600., 400.]).unwrap();
    v.push(filtered("own shader, ripples over a picture", f::runtime_shader_with_options(&rb, 6., "src", None, false), &im));
    v.push(filtered("light from one side", f::distant_lit_diffuse((-1., -1., 1.5), Color::WHITE, 6., 1., None, None), &im));
    v.push(filtered("magnifier", f::magnifier(Rect::from_xywh(400., 250., 400., 300.), 2., 20., SamplingOptions::from(FilterMode::Linear), None, None), &im));
    v.push(filtered("displacement by noise", f::displacement_map((ColorChannel::R, ColorChannel::G), 30., f::shader(shaders::turbulence((0.02, 0.02), 2, 3., None).unwrap(), None), None, None), &im));
    v.push(filtered("sharpen 3 x 3", f::matrix_convolution((3, 3), &[0., -1., 0., -1., 5., -1., 0., -1., 0.], 1., 0., (1, 1), TileMode::Clamp, false, None, None), &im));
    v.push(filtered("thicken by 3", f::dilate((3., 3.), None, None), &im));
    // points, one command against one each
    let pts: Vec<Point> = (0..100_000u64).map(|i| { let r = |k: u64| { let mut z = (i * 2 + k).wrapping_mul(0x9E3779B97F4A7C15); z = (z ^ (z >> 30)).wrapping_mul(0xBF58476D1CE4E5B9); ((z ^ (z >> 27)) % 1_000_003) as f32 / 1_000_003. }; Point::new(r(1) * W as f32, (r(2) + r(3)) / 2. * H as f32) }).collect();
    let mut p = Paint::default(); p.set_anti_alias(true).set_color(Color::from_argb(160, 30, 90, 200)); p.set_stroke_cap(PaintCap::Round).set_stroke_width(4.);
    { let (pts, p) = (pts.clone(), p.clone()); v.push(("100,000 round points, one call", Box::new(move |c| { c.draw_points(PointMode::Points, &pts, &p); }))); }
    { let (pts, p) = (pts.clone(), p.clone()); v.push(("100,000 round points, one by one", Box::new(move |c| { for q in &pts { c.draw_circle(*q, 2., &p); } }))); }
    { let mut p = p.clone(); p.set_stroke_cap(PaintCap::Square).set_anti_alias(false); let pts = pts.clone(); v.push(("100,000 square points, one call", Box::new(move |c| { c.draw_points(PointMode::Points, &pts, &p); }))); }
    { let mut s = surfaces::raster_n32_premul((8, 8)).unwrap(); let mut q = p.clone(); q.set_style(PaintStyle::Fill); s.canvas().draw_circle((4., 4.), 2., &q); let dot = s.image_snapshot();
      let xf: Vec<RSXform> = pts.iter().map(|q| RSXform::new(1., 0., (q.x - 4., q.y - 4.))).collect(); let tex = vec![Rect::from_wh(8., 8.); pts.len()];
      v.push(("100,000 round points, small pictures", Box::new(move |c| { c.draw_atlas(&dot, &xf, &tex, None, BlendMode::SrcOver, SamplingOptions::default(), None, None); }))); }
    // vertices: a surface of 100 x 100 cells with colours at its corners
    let n = 100usize; let (mut pos, mut col, mut idx) = (vec![], vec![], vec![]);
    for j in 0..=n { for i in 0..=n { let (x, y) = (i as f32 / n as f32, j as f32 / n as f32); let z = (x * 9.).sin() * (y * 7.).cos();
        pos.push(Point::new(x * W as f32, y * H as f32 + z * 20.)); let k = ((z + 1.) * 127.) as u8; col.push(Color::from_rgb(k, 120, 255 - k)); } }
    for j in 0..n { for i in 0..n { let k = (j * (n + 1) + i) as u16; let m = (n + 1) as u16; idx.extend([k, k + 1, k + m, k + 1, k + m + 1, k + m]); } }
    let vs = Vertices::new_copy(vertices::VertexMode::Triangles, &pos, &pos, &col, Some(&idx));
    v.push(("20,000 triangles with colours", Box::new(move |c| { c.draw_vertices(&vs, BlendMode::Dst, &Paint::default()); })));
    let m = M44::perspective(0.1, 10., 0.9); let _ = m; let mut pm = Matrix::new_identity(); pm.set_poly_to_poly(&[Point::new(0., 0.), Point::new(1200., 0.), Point::new(1200., 800.), Point::new(0., 800.)], &[Point::new(150., 100.), Point::new(1100., 0.), Point::new(1100., 800.), Point::new(150., 650.)]);
    { let im = im.clone(); v.push(("a picture in perspective", Box::new(move |c| { c.save(); c.concat(&pm); c.draw_image_with_sampling_options(&im, (0, 0), FilterMode::Linear, None); c.restore(); }))); }
    for (name, mode) in [("a picture, multiply", BlendMode::Multiply), ("a picture, luminosity", BlendMode::Luminosity)] { let im = im.clone(); let mut p = Paint::default(); p.set_blend_mode(mode); v.push((name, Box::new(move |c| { c.clear(Color::from_rgb(240, 200, 120)); c.draw_image(&im, (0, 0), Some(&p)); }))); }
    v
}
fn hash(im: &Image) -> u64 {
    let i = ImageInfo::new((W, H), ColorType::BGRA8888, AlphaType::Premul, None); let mut b = vec![0u8; (W * H * 4) as usize];
    im.read_pixels(&i, &mut b, W as usize * 4, (0, 0), image::CachingHint::Disallow); b.iter().fold(0xcbf29ce484222325, |h, x| (h ^ *x as u64).wrapping_mul(0x100000001b3))
}
#[cfg(target_os = "macos")]
fn differ(im: &Image, d: &Draw) -> (f64, u8) {
    let i = ImageInfo::new((W, H), ColorType::BGRA8888, AlphaType::Premul, None); let n = (W * H * 4) as usize; let (mut a, mut b) = (vec![0u8; n], vec![0u8; n]);
    im.read_pixels(&i, &mut a, W as usize * 4, (0, 0), image::CachingHint::Disallow);
    let mut s = surfaces::raster(&i, None, None).unwrap(); s.canvas().clear(Color::WHITE); d(s.canvas()); s.image_snapshot().read_pixels(&i, &mut b, W as usize * 4, (0, 0), image::CachingHint::Disallow);
    let mut t = 0u64; let mut m = 0; for (x, y) in a.iter().zip(&b) { let e = x.abs_diff(*y); t += e as u64; m = m.max(e) } (t as f64 / n as f64, m)
}
fn save(im: &Image, n: &str) { std::fs::write(format!("out/{n}.png"), im.encode(None, EncodedImageFormat::PNG, 60).unwrap().as_bytes()).unwrap(); }
#[cfg(target_os = "macos")]
mod mac {
    use std::ffi::*; use skia_safe::gpu::{self, mtl};
    #[link(name = "Metal", kind = "framework")] extern "C" { fn MTLCreateSystemDefaultDevice() -> *mut c_void; }
    #[link(name = "objc")] extern "C" { fn sel_registerName(n: *const c_char) -> *mut c_void; fn objc_msgSend(); }
    pub fn context() -> Option<gpu::DirectContext> { unsafe {
        let d = MTLCreateSystemDefaultDevice(); if d.is_null() { return None }
        let send: extern "C" fn(*mut c_void, *mut c_void) -> *mut c_void = std::mem::transmute(objc_msgSend as *const ());
        let q = send(d, sel_registerName(c"newCommandQueue".as_ptr()));
        gpu::direct_contexts::make_metal(&mtl::BackendContext::new(d as mtl::Handle, q as mtl::Handle), None) } }
}
fn main() {
    std::fs::create_dir_all("out").unwrap(); println!("system {} {}, Skia {}", std::env::consts::OS, std::env::consts::ARCH, MILESTONE);
    let cs = cases(); let mut sheet = surfaces::raster_n32_premul((4 * 420 + 20, ((cs.len() as i32 + 3) / 4) * 300 + 20)).unwrap(); sheet.canvas().clear(Color::from_rgb(245, 245, 245));
    let lab = Font::new(FontMgr::new().new_from_data(Data::new_copy(include_bytes!("../data/inter.ttf")), None).unwrap(), 17.);
    #[cfg(target_os = "macos")] let mut ctx = mac::context(); #[cfg(target_os = "macos")] println!("Metal: {}", ctx.is_some());
    println!("{:<40}{:>9}{:>9}{:>9}{:>9}  hash", "1200 x 800, ms", "8 bits", "16 bits", "Metal", "+noAA");
    for (k, (name, d)) in cs.iter().enumerate() {
        let mut row = String::new(); let mut hs = 0;
        for ty in [ColorType::BGRA8888, ColorType::RGBAF16] {
            let cs = if ty == ColorType::RGBAF16 { Some(ColorSpace::new_srgb()) } else { None };
            let mut s = surfaces::raster(&ImageInfo::new((W, H), ty, AlphaType::Premul, cs), None, None).unwrap(); let mut t = vec![];
            for r in 0..7 { s.canvas().clear(Color::WHITE); let n = Instant::now(); d(s.canvas()); if r > 0 { t.push(n.elapsed().as_secs_f64() * 1e3) } }
            row += &format!("{:>9.2}", med(&mut t));
            if ty == ColorType::BGRA8888 { let im = s.image_snapshot(); hs = hash(&im); let (x, y) = ((k % 4) as f32 * 420. + 20., (k / 4) as f32 * 300. + 20.);
                let mut p = Paint::default(); p.set_anti_alias(true); sheet.canvas().draw_image_rect_with_sampling_options(&im, None, Rect::from_xywh(x, y, 390., 260.), SamplingOptions::from(CubicResampler::mitchell()), &p); sheet.canvas().draw_str(name, (x, y + 280.), &lab, &p); }
        }
        #[cfg(target_os = "macos")] if let Some(ctx) = ctx.as_mut() {
            let i = ImageInfo::new((W, H), ColorType::BGRA8888, AlphaType::Premul, None);
            let mut s = gpu::surfaces::render_target(ctx, gpu::Budgeted::Yes, &i, None, gpu::SurfaceOrigin::TopLeft, None, false, None).unwrap(); let mut t = vec![];
            for r in 0..7 { s.canvas().clear(Color::WHITE); let n = Instant::now(); d(s.canvas()); ctx.flush_submit_and_sync_cpu(); if r > 0 { t.push(n.elapsed().as_secs_f64() * 1e3) } }
            row += &format!("{:>9.2}", med(&mut t)); let im = s.image_snapshot(); if let Some(im) = im.make_raster_image(&mut *ctx, None) { let (mean, most) = differ(&im, d); row += &format!("  against the processor: mean {mean:.2}, most {most}"); }
        }
        println!("{name:<40}{row}  {hs:016x}");
    }
    save(&sheet.image_snapshot(), "sheet");
    // compiling a shader, a wrong one, one that never ends
    let mut t = vec![]; for i in 0..20 { let s = NOISE.replace("43758.5453", &format!("437{i}.5")); let n = Instant::now(); RuntimeEffect::make_for_shader(s, None).unwrap(); t.push(n.elapsed().as_secs_f64() * 1e3) } println!("compile the clouds shader: {:.2} ms", med(&mut t));
    println!("a wrong shader answers: {:?}", RuntimeEffect::make_for_shader("half4 main(float2 p){return colour;}", None).err());
    println!("a loop without end answers: {:?}", RuntimeEffect::make_for_shader("half4 main(float2 p){float x=0;while(true){x+=1;}return half4(x);}", None).err());
    let big = "uniform float2 size; half4 main(float2 p){float x=0;for(int i=0;i<100000;i++){x+=sin(x+p.x);}return half4(x);}"; let n = Instant::now(); let r = RuntimeEffect::make_for_shader(big, None); println!("100,000 rounds a pixel: {} after {:.1} ms", match &r { Ok(_) => "accepted".into(), Err(e) => e.clone() }, n.elapsed().as_secs_f64() * 1e3);
    // shapes
    let circle = |i: i32| Path::circle(((i % 40) as f32 * 9., (i / 40) as f32 * 9.), 7., None);
    let n = Instant::now(); let mut u = Path::new(); for i in 0..400 { u = u.op(&circle(i), PathOp::Union).unwrap() } println!("join 400 circles one by one: {:.1} ms", n.elapsed().as_secs_f64() * 1e3);
    let n = Instant::now(); let mut ob = OpBuilder::default(); for i in 0..400 { ob.add(&circle(i), PathOp::Union); } let u2 = ob.resolve().unwrap(); println!("join 400 circles at once: {:.1} ms, {} parts", n.elapsed().as_secs_f64() * 1e3, u2.count_verbs());
    let n = Instant::now(); let mut k = 0; for i in 0..100_000 { if u2.contains(((i % 360) as f32, (i / 360 % 90) as f32)) { k += 1 } } println!("is a point in it: {:.2} microseconds ({k} yes)", n.elapsed().as_secs_f64() * 10.);
    let mut pm = PathMeasure::new(&circle(5), false, None); println!("length {:.3}, a third along {:?}", pm.length(), pm.pos_tan(14.));
    println!("from SVG text: {:?}", Path::from_svg("M0 0 L10 0 L10 10 Z").map(|p| p.to_svg()));
    // moving pictures
    for (n, d) in [("gif", &include_bytes!("../data/a.gif")[..]), ("webp", &include_bytes!("../data/a.webp")[..])] {
        let mut c = match codec::Codec::from_data(Data::new_copy(d)) { Some(c) => c, None => { println!("{n}: no reader"); continue } };
        let k = c.get_frame_count(); let i = c.info().with_color_type(ColorType::BGRA8888); let mut b = vec![0u8; i.compute_min_byte_size()]; let mut t = vec![];
        for j in 0..k { let o = codec::Options { frame_index: j, prior_frame: j.checked_sub(1), ..Default::default() }; let s = Instant::now(); let r = c.get_pixels_with_options(&i, &mut b, i.min_row_bytes(), Some(&o)); if r != codec::Result::Success { println!("{n} {j}: {r:?}") } t.push(s.elapsed().as_secs_f64() * 1e3) }
        println!("{n}: {k} frames, repeats {:?}, last lasts {:?} ms, {:.2} ms a frame", c.get_repetition_count(), c.get_frame_info(k - 1).map(|x| x.duration), med(&mut t));
    }
    // text: a font's own axes, spacing, letter shapes by language
    let face = FontMgr::new().new_from_data(Data::new_copy(include_bytes!("../data/inter.ttf")), None).unwrap();
    println!("axes: {:?}", face.variation_design_parameters().map(|v| v.iter().map(|a| (a.tag.to_string(), a.min, a.def, a.max)).collect::<Vec<_>>()));
    let mut s = surfaces::raster_n32_premul((900, 420)).unwrap(); let c = s.canvas(); c.clear(Color::WHITE); let mut p = Paint::default(); p.set_anti_alias(true); let mut ws = vec![];
    for (j, w) in [100f32, 350., 437., 900.].iter().enumerate() { let co = [font_arguments::variation_position::Coordinate { axis: FourByteTag::from(('w', 'g', 'h', 't')), value: *w }];
        let g = face.clone_with_arguments(&skia_safe::FontArguments::new().set_variation_design_position(font_arguments::VariationPosition { coordinates: &co })); if let Some(g) = g { let fo = Font::new(g, 40.); ws.push(fo.measure_str("Weight", None).0); c.draw_str("Weight", (20. + 200. * j as f32, 60.), &fo, &p); } }
    println!("widths at weights 100, 350, 437, 900: {ws:?}");
    let mut fc = FontCollection::new(); fc.set_default_font_manager(FontMgr::new(), None); let mut hs = vec![];
    for (row, fam) in ["", "Noto Sans CJK JP", "Hiragino Sans", "Yu Gothic"].iter().enumerate() { for (j, l) in ["ja", "zh-Hans", "zh-Hant", "ko"].iter().enumerate() {
        let mut b = ParagraphBuilder::new(&ParagraphStyle::new(), fc.clone()); let mut st = TextStyle::new(); st.set_font_size(60.).set_locale(l).set_color(Color::BLACK); if !fam.is_empty() { st.set_font_families(&[fam]); }
        b.push_style(&st); b.add_text("直骨角"); let mut q = b.build(); q.layout(400.);
        let mut t = surfaces::raster_n32_premul((W, H)).unwrap(); t.canvas().clear(Color::WHITE); q.paint(t.canvas(), (0., 0.)); hs.push(format!("{fam} {l} {:x}", hash(&t.image_snapshot()) & 0xffff)); q.paint(c, (20. + 215. * j as f32, 90. + 80. * row as f32)); } }
    println!("the same three characters by language: {hs:?}");
    // colour-fringed text
    for (n, g) in [("grey", PixelGeometry::Unknown), ("fringed", PixelGeometry::RGBH)] { let pr = SurfaceProps::new(Default::default(), g); let mut s = surfaces::raster(&ImageInfo::new_n32_premul((300, 40), None), None, Some(&pr)).unwrap(); s.canvas().clear(Color::WHITE); let mut fo = Font::new(face.clone(), 14.); fo.set_edging(font::Edging::SubpixelAntiAlias).set_subpixel(true); s.canvas().draw_str("The quick brown fox jumps", (10, 25), &fo, &p); let im = s.image_snapshot(); let mut b = vec![0u8; 300 * 40 * 4]; im.read_pixels(&ImageInfo::new((300, 40), ColorType::BGRA8888, AlphaType::Premul, None), &mut b, 1200, (0, 0), image::CachingHint::Disallow); println!("text {n}: {} pixels with colour", b.chunks(4).filter(|q| q[0] != q[1] || q[1] != q[2]).count()); }
    save(&s.image_snapshot(), "text");
    // on paper
    for (name, d) in cs.iter().filter(|c| ["gradient, as", "gradient, Oklab", "own shader, clouds", "blur 8", "shadow", "own shader, ripples", "a picture, no", "20,000", "100,000 round points, one call", "a picture, multiply", "a picture in p"].iter().any(|x| c.0.starts_with(x))) {
        let n = Instant::now(); let mut out: Vec<u8> = vec![]; let mut pg = pdf::new_document(&mut out, None).begin_page((W, H), None); d(pg.canvas()); pg.end_page().close(); println!("PDF, {name}: {} KB, {:.0} ms", out.len() / 1024, n.elapsed().as_secs_f64() * 1e3);
        std::fs::write(format!("out/{}.pdf", name.replace([' ', ','], "-")), &out).unwrap();
    }
}
