//! The processes of a page get this one's environment on Linux and Windows, in which a person may have keys and passwords, and in which a word can switch
//! off the web view's sandbox or open it to a debugger. So only what is known to be needed stays.

/// What a program with windows needs to know of the desktop, the language, the network and the drawing
#[cfg(any(target_os = "linux", test))]
fn needed_on_linux(name: &str) -> bool {
    const NAMES: &[&str] = &["PATH", "HOME", "USER", "LOGNAME", "LANG", "LANGUAGE", "TZ", "TMPDIR", "DISPLAY", "XAUTHORITY", "LD_LIBRARY_PATH", "XMODIFIERS", "NO_AT_BRIDGE",
                             "FLATPAK_ID", "SSL_CERT_FILE", "SSL_CERT_DIR", "WEBKIT_DISABLE_DMABUF_RENDERER", "WEBKIT_DISABLE_COMPOSITING_MODE"];
    const STARTS: &[&str] = &["LC_", "WAYLAND_", "XDG_", "DBUS_", "GTK_", "GDK_", "GIO_", "GSETTINGS_", "FONTCONFIG_", "IBUS_", "AT_SPI_", "GST_PLUGIN_", "LIBGL_", "MESA_", "PULSE_", "PIPEWIRE_"];
    NAMES.contains(&name) || STARTS.iter().any(|s| name.starts_with(s)) || proxy(name)
}
/// What Windows gives every program
#[cfg(any(windows, test))]
fn needed_on_windows(name: &str) -> bool {
    const NAMES: &[&str] = &["PATH", "PATHEXT", "COMSPEC", "OS", "SYSTEMROOT", "SYSTEMDRIVE", "WINDIR", "TEMP", "TMP", "PUBLIC", "USERNAME", "USERDOMAIN", "USERPROFILE", "HOMEDRIVE", "HOMEPATH",
                             "APPDATA", "LOCALAPPDATA", "ALLUSERSPROFILE", "COMPUTERNAME", "SESSIONNAME", "LOGONSERVER", "NUMBER_OF_PROCESSORS"];
    const STARTS: &[&str] = &["PROGRAMFILES", "PROGRAMDATA", "PROGRAMW6432", "COMMONPROGRAM", "PROCESSOR_"];
    let name = name.to_ascii_uppercase();
    NAMES.contains(&name.as_str()) || STARTS.iter().any(|s| name.starts_with(s)) || proxy(&name)
}
#[cfg(any(target_os = "linux", windows, test))]
fn proxy(name: &str) -> bool { ["http_proxy", "https_proxy", "ftp_proxy", "all_proxy", "no_proxy"].contains(&name.to_ascii_lowercase().as_str()) }

/// Before there is a second thread
#[cfg(any(target_os = "linux", windows))]
pub fn keep_what_is_needed() {
    #[cfg(windows)]
    use needed_on_windows as needed;
    #[cfg(not(windows))]
    use needed_on_linux as needed;
    for (name, _) in std::env::vars_os() {
        // Windows has some for itself that begin with an =
        if !name.to_str().is_some_and(|n| needed(n) || n.starts_with('=')) { unsafe { std::env::remove_var(&name) } }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn a_page_gets_nothing_that_is_the_programs() {
        for name in ["GITHUB_TOKEN", "AWS_SECRET_ACCESS_KEY", "SSH_AUTH_SOCK", "LD_PRELOAD", "WEBKIT_INSPECTOR_SERVER", "WEBKIT_DISABLE_SANDBOX_THIS_IS_DANGEROUS", "WEBVIEW2_ADDITIONAL_BROWSER_ARGUMENTS",
                     "WebView2_Browser_Executable_Folder", "WEBVIEW2_USER_DATA_FOLDER"] {
            assert!(!needed_on_linux(name) && !needed_on_windows(name), "{}", name)
        }
        for name in ["DISPLAY", "WAYLAND_DISPLAY", "XDG_RUNTIME_DIR", "LC_ALL", "HTTPS_PROXY", "DBUS_SESSION_BUS_ADDRESS"] { assert!(needed_on_linux(name), "{}", name) }
        for name in ["SystemRoot", "Path", "LOCALAPPDATA", "ProgramFiles(x86)", "https_proxy", "TEMP"] { assert!(needed_on_windows(name), "{}", name) }
    }
}
