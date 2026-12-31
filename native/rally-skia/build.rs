//! Windows loads Direct3D only when something first calls it: a program that draws on the processor needs none.
fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    if std::env::var("CARGO_CFG_TARGET_ENV").as_deref() == Ok("msvc") && std::env::var("CARGO_CFG_TARGET_OS").as_deref() == Ok("windows") {
        for dll in ["d3d12", "dxgi", "d3dcompiler_47", "dcomp"] { println!("cargo:rustc-cdylib-link-arg=/DELAYLOAD:{dll}.dll"); }
        println!("cargo:rustc-cdylib-link-arg=delayimp.lib");
    }
}
