//! What the processes of a page get from this one on Linux, where they are its children: neither the pipes to Rally nor the program's environment, in
//! which a person may have keys and passwords.
use std::fs::File;
use std::io::BufReader;
use std::os::fd::FromRawFd;
use std::sync::OnceLock;

static PIPES: OnceLock<(i32, i32)> = OnceLock::new();

/// What a program with windows needs to know of the desktop, the language, the network and the drawing
fn needed(name: &str) -> bool {
    const NAMES: &[&str] = &["PATH", "HOME", "USER", "LOGNAME", "LANG", "LANGUAGE", "TZ", "TMPDIR", "DISPLAY", "XAUTHORITY", "LD_LIBRARY_PATH", "XMODIFIERS", "NO_AT_BRIDGE",
                             "FLATPAK_ID", "SSL_CERT_FILE", "SSL_CERT_DIR", "WEBKIT_DISABLE_DMABUF_RENDERER", "WEBKIT_DISABLE_COMPOSITING_MODE"];
    const STARTS: &[&str] = &["LC_", "WAYLAND_", "XDG_", "DBUS_", "GTK_", "GDK_", "GIO_", "GSETTINGS_", "FONTCONFIG_", "IBUS_", "AT_SPI_", "GST_PLUGIN_", "LIBGL_", "MESA_", "PULSE_", "PIPEWIRE_"];
    const PROXIES: &[&str] = &["http_proxy", "https_proxy", "ftp_proxy", "all_proxy", "no_proxy"];
    NAMES.contains(&name) || STARTS.iter().any(|s| name.starts_with(s)) || PROXIES.contains(&name.to_ascii_lowercase().as_str())
}

/// Before there is a second thread
pub fn set_apart() {
    for (name, _) in std::env::vars_os() {
        if !name.to_str().is_some_and(needed) { unsafe { std::env::remove_var(&name) } }
    }
    unsafe {
        // copies that no child gets, and in the old places nothing
        let pipes = (libc::fcntl(0, libc::F_DUPFD_CLOEXEC, 3), libc::fcntl(1, libc::F_DUPFD_CLOEXEC, 3));
        let nothing = libc::open(c"/dev/null".as_ptr(), libc::O_RDWR | libc::O_CLOEXEC);
        if pipes.0 < 0 || pipes.1 < 0 || nothing < 0 { std::process::exit(3) }
        libc::dup2(nothing, 0);
        libc::dup2(nothing, 1);
        let _ = PIPES.set(pipes);
    }
}
fn pipes() -> (i32, i32) { *PIPES.get().expect("set_apart comes first") }
/// Taken once
pub fn input() -> BufReader<File> { BufReader::new(unsafe { File::from_raw_fd(pipes().0) }) }
pub fn output() -> std::mem::ManuallyDrop<File> { std::mem::ManuallyDrop::new(unsafe { File::from_raw_fd(pipes().1) }) }

#[cfg(test)]
mod tests {
    use super::needed;
    #[test]
    fn a_page_gets_nothing_that_is_the_programs() {
        for name in ["GITHUB_TOKEN", "AWS_SECRET_ACCESS_KEY", "SSH_AUTH_SOCK", "LD_PRELOAD", "WEBKIT_INSPECTOR_SERVER", "WEBKIT_DISABLE_SANDBOX_THIS_IS_DANGEROUS"] { assert!(!needed(name), "{}", name) }
        for name in ["DISPLAY", "WAYLAND_DISPLAY", "XDG_RUNTIME_DIR", "LC_ALL", "HTTPS_PROXY", "DBUS_SESSION_BUS_ADDRESS"] { assert!(needed(name), "{}", name) }
    }
}
