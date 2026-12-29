//! A web page in a window of its own, in a process of its own, with the system's web view (rally #673). Rally starts it, and it ends when Rally closes
//! its standard input. docs/DESIGN.md has what a page can reach and what holds it; rally/private/windows/web-page.rkt is the other side.
//!
//! In, a line each. Before the window: `site ORIGIN` for each site that it may go to, `title`, `size W H`, `data FOLDER` (Windows), and `go ADDRESS` or
//! `text HTML`, then `open`. After it: `go`, `title`, `front`, `close`. Out: `open`, `refused ADDRESS`, `closed`, and `failed WHY`, which without an `open`
//! before it says that no page can be shown or held here. In a line `\n`, `\r` and `\\` are written so.
#![cfg_attr(windows, windows_subsystem = "windows")]
#[cfg(target_os = "linux")]
mod apart;
#[cfg(windows)]
mod asked;
#[cfg(any(target_os = "linux", windows))]
mod environment;
mod sites;
use std::cell::{Cell, RefCell};
use std::io::{BufRead, Write};
use std::sync::{mpsc::{sync_channel, SyncSender}, Mutex};
use std::time::Instant;
use tao::{dpi::LogicalSize, event::{Event, WindowEvent}, event_loop::{ControlFlow, EventLoopBuilder}, window::WindowBuilder};
use wry::{NewWindowResponse, PermissionResponse, WebContext, WebViewBuilder};

/// The two ends of what is said between Rally and this program
#[cfg(target_os = "linux")]
use apart::{input, output};
#[cfg(not(target_os = "linux"))]
fn input() -> std::io::BufReader<std::io::Stdin> { std::io::BufReader::new(std::io::stdin()) }
#[cfg(not(target_os = "linux"))]
fn output() -> std::io::Stdout { std::io::stdout() }

fn say(word: &str, rest: &str) {
    static ONE_AT_A_TIME: Mutex<()> = Mutex::new(());
    let _held = ONE_AT_A_TIME.lock();
    let mut out = output();
    let _ = out.write_all(format!("{} {}\n", word, rest.replace(['\n', '\r'], " ")).as_bytes());
    let _ = out.flush();
}
fn end(word: &str, why: &str) -> ! {
    say(word, why);
    std::process::exit(if word == "closed" { 0 } else { 3 })
}
/// What a page tries can come as often and be as long as it likes. Some of it is told, by a thread of its own: Rally may not be reading, and the window
/// waits for nobody.
fn refused(address: &str) {
    static LATELY: Mutex<Option<(Instant, u32, SyncSender<String>)>> = Mutex::new(None);
    if address.len() > 4000 { return }
    let Ok(mut lately) = LATELY.lock() else { return };
    let (since, count, teller) = lately.get_or_insert_with(|| {
        let (teller, told) = sync_channel::<String>(20);
        std::thread::spawn(move || for address in told { say("refused", &address) });
        (Instant::now(), 0, teller)
    });
    if since.elapsed().as_secs() >= 1 { (*since, *count) = (Instant::now(), 0) }
    *count += 1;
    if *count <= 10 { let _ = teller.try_send(address.into()); }
}
fn plain(line: &str) -> String {
    let mut out = String::with_capacity(line.len());
    let mut chars = line.chars();
    while let Some(c) = chars.next() {
        match c {
            '\\' => match chars.next() { Some('n') => out.push('\n'), Some('r') => out.push('\r'), Some(c) => out.push(c), None => {} },
            c => out.push(c),
        }
    }
    out
}
fn word_and_rest(line: &str) -> (&str, &str) { line.split_once(' ').unwrap_or((line, "")) }

#[derive(Default)]
struct Asked { sites: Vec<String>, title: String, size: (f64, f64), data: Option<String>, go: Option<String>, text: Option<String> }
fn read_asked(lines: &mut impl Iterator<Item = std::io::Result<String>>) -> Option<Asked> {
    let mut a = Asked { size: (900.0, 700.0), ..Default::default() };
    for line in lines.by_ref() {
        let line = line.ok()?;
        let (word, rest) = word_and_rest(&line);
        match word {
            "site" => a.sites.push(rest.into()),
            "title" => a.title = plain(rest),
            "size" => { let mut n = rest.split(' ').filter_map(|s| s.parse().ok()); a.size = (n.next()?, n.next()?) }
            "data" => a.data = Some(plain(rest)),
            "go" => a.go = Some(rest.into()),
            "text" => a.text = Some(plain(rest)),
            "open" => return Some(a),
            _ => {}
        }
    }
    None
}

/// Why no page can be held here, or nothing. WebKitGTK starts a page's process with bubblewrap, or in a Flatpak with Flatpak's own way. It is asked
/// here for the same things, since WebKitGTK ends the program when it gets none, and in some containers goes on without.
#[cfg(target_os = "linux")]
fn not_held() -> Option<String> {
    use std::process::{Command, Stdio};
    let mut c = if std::path::Path::new("/.flatpak-info").exists() {
        let mut c = Command::new("/usr/bin/flatpak-spawn");
        c.args(["--sandbox", "true"]);
        c
    } else {
        // the one that WebKitGTK takes, where a system has it in the usual place
        let usual = "/usr/bin/bwrap";
        let mut c = Command::new(if std::path::Path::new(usual).exists() { usual } else { "bwrap" });
        c.args(["--unshare-user", "--unshare-pid", "--unshare-uts", "--ro-bind", "/", "/", "--proc", "/proc", "--dev", "/dev", "true"]);
        c
    };
    match c.stdin(Stdio::null()).stdout(Stdio::null()).stderr(Stdio::piped()).output() {
        Ok(o) if o.status.success() => None,
        Ok(o) => Some(format!("this system does not let the web view hold a page: {}", String::from_utf8_lossy(&o.stderr).trim())),
        Err(e) => Some(format!("the web view cannot hold a page without bubblewrap: {}", e)),
    }
}

fn main() {
    std::panic::set_hook(Box::new(|p| end("failed", &p.to_string())));
    #[cfg(any(target_os = "linux", windows))]
    environment::keep_what_is_needed();
    #[cfg(target_os = "linux")]
    apart::keep_pipes();
    let mut lines = input().lines();
    let asked = match read_asked(&mut lines) { Some(a) => a, None => return };
    #[cfg(target_os = "linux")]
    {
        // before the first process of WebKitGTK's; wry has no way to ask for it
        unsafe { std::env::set_var("WEBKIT_FORCE_SANDBOX", "1") };
        if let Some(why) = not_held() { end("failed", &why) }
        // tao ends the program without a word when there is no screen
        if std::env::var_os("DISPLAY").is_none() && std::env::var_os("WAYLAND_DISPLAY").is_none() { end("failed", "there is no screen") }
    }
    if let Err(e) = wry::webview_version() { end("failed", &format!("this system has no web view: {}", e)) }

    #[allow(unused_mut)]
    let mut events = EventLoopBuilder::<String>::with_user_event().build();
    #[cfg(target_os = "macos")]
    {
        // no icon of its own in the Dock: the window belongs to the program that asked for it
        use tao::platform::macos::{ActivationPolicy, EventLoopExtMacOS};
        events.set_activation_policy(ActivationPolicy::Accessory);
        menu::add();
    }
    let proxy = events.create_proxy();
    let gone = events.create_proxy();
    std::thread::spawn(move || {
        for line in lines {
            match line { Ok(l) => if proxy.send_event(l).is_err() { return }, Err(_) => break }
        }
        let _ = proxy.send_event("close".into());      // the program is gone
    });
    let window = match WindowBuilder::new().with_title(&asked.title).with_inner_size(LogicalSize::new(asked.size.0, asked.size.1)).build(&events) {
        Ok(w) => w,
        Err(e) => end("failed", &e.to_string()),
    };

    let sites = asked.sites;
    // A page given as text has an address that the web view makes up, about:blank or a long data: one. It may stay there and nowhere else.
    let is_text = asked.text.is_some();
    let own: RefCell<Option<String>> = RefCell::new(None);
    let may_go: std::rc::Rc<dyn Fn(&str) -> bool> = std::rc::Rc::new(move |to: &str| {
        let page = to.split('#').next().unwrap_or("");
        // only Windows makes up a data: address, and asks about it before the page is there to ask for one itself
        if is_text && own.borrow().is_none() && (if cfg!(windows) { page.starts_with("data:text/html") } else { page == "about:blank" }) { *own.borrow_mut() = Some(page.into()) }
        if own.borrow().as_deref() == Some(page) { return true }
        // what a frame without an address shows, which this is asked about too, but for Windows (asked.rs): there an address that the engine refuses
        // itself becomes about:blank, and the page would be gone
        !cfg!(windows) && (page == "about:blank" || page == "about:srcdoc") || sites::origin(to).is_some_and(|o| sites.contains(&o))
    });
    #[cfg(windows)]
    let asked_of = may_go.clone();
    let mut context = WebContext::new(asked.data.clone().map(Into::into));
    #[allow(unused_mut)]
    let mut web = WebViewBuilder::new_with_web_context(&mut context)
        .with_incognito(true)
        .with_clipboard(false)
        .with_devtools(false)
        .with_autoplay(false)
        .with_hotkeys_zoom(true)
        .with_navigation_handler(move |to| { let ok = may_go(&to); if !ok { refused(&to) }; ok })
        .with_new_window_req_handler(|to, _| { refused(&to); NewWindowResponse::Deny })
        .with_download_started_handler(|from, _| { refused(&from); false })
        .with_permission_handler(|_| PermissionResponse::Deny);
    #[cfg(not(windows))]
    {
        if let Some(address) = &asked.go { web = web.with_url(address) }
        if let Some(text) = &asked.text { web = web.with_html(text) }
    }
    #[cfg(target_os = "macos")]
    { use wry::WebViewBuilderExtDarwin; web = web.with_on_web_content_process_terminate_handler(|| end("failed", "the page's process ended")) }
    #[cfg(target_os = "linux")]
    let web = { use tao::platform::unix::WindowExtUnix; use wry::WebViewBuilderExtUnix; web.build_gtk(window.default_vbox().unwrap()) };
    #[cfg(not(target_os = "linux"))]
    let web = web.build(&window);
    let web = match web { Ok(w) => w, Err(e) => end("failed", &e.to_string()) };
    #[cfg(windows)]
    {
        // the page comes once everything about it is asked
        if let Err(e) = asked::before_a_request(&web, asked_of, refused) { end("failed", &e.to_string()) }
        let shown = match (&asked.go, &asked.text) { (Some(address), _) => web.load_url(address), (_, Some(text)) => web.load_html(text), _ => Ok(()) };
        if let Err(e) = shown { end("failed", &e.to_string()) }
    }
    #[cfg(target_os = "macos")]
    unsafe {
        // without its title bar the window could pass for something else, and wry allows it
        use objc2::{runtime::NSObjectProtocol, sel};
        use objc2_foundation::{ns_string, NSNumber, NSObjectNSKeyValueCoding};
        use wry::WebViewExtMacOS;
        let kept = web.webview().configuration().preferences();
        if kept.respondsToSelector(sel!(setElementFullscreenEnabled:)) { kept.setElementFullscreenEnabled(false) }
        else { kept.setValue_forKey(Some(&NSNumber::new_bool(false)), ns_string!("fullScreenEnabled")) }
    }
    #[cfg(target_os = "linux")]
    {
        use webkit2gtk::{AuthenticationRequestExt, SettingsExt, WebContextExt, WebViewExt};
        use wry::WebViewExtUnix;
        let view = web.webview();
        if !view.context().is_some_and(|c| c.is_sandbox_enabled()) { end("failed", "the web view does not hold its pages") }
        // a page could open the system's dialog again and again, and nothing else is heard meanwhile; on macOS a page can't print either
        view.connect_print(|_, _| true);
        // without its title bar the window could pass for something else; on Windows a page fills its window at most
        if let Some(settings) = view.settings() { settings.set_enable_fullscreen(false) }
        view.connect_enter_fullscreen(|_| true);
        // a site's question for a password would come in the system's look, with words of the site's
        view.connect_authenticate(|_, question| { question.cancel(); true });
        view.connect_web_process_terminated(|_, why| end("failed", &format!("the page's process ended: {:?}", why)));
    }
    say("open", "");

    let closing = Cell::new(false);
    let mut web = Some(web);
    events.run(move |event, _, flow| {
        *flow = ControlFlow::Wait;
        let _ = (&gone, &context);      // they live as long as the window
        match event {
            Event::UserEvent(line) => {
                let (word, rest) = word_and_rest(&line);
                match word {
                    "go" => { if let Some(web) = &web { let _ = web.load_url(rest); } }
                    "title" => window.set_title(&plain(rest)),
                    "front" => { window.set_minimized(false); window.set_focus() }
                    "close" => { closing.set(true); *flow = ControlFlow::Exit }
                    _ => {}
                }
            }
            Event::WindowEvent { event: WindowEvent::CloseRequested, .. } => { closing.set(true); *flow = ControlFlow::Exit }
            Event::LoopDestroyed => {
                if closing.get() { say("closed", "") }
                web = None;
                // the browser's processes let go of the folder a moment later; Rally may be gone by then
                if let Some(folder) = &asked.data { for _ in 0..16 {
                    if std::fs::remove_dir_all(folder).is_ok() || !std::path::Path::new(folder).exists() { break }
                    std::thread::sleep(std::time::Duration::from_millis(250));
                } }
            }
            _ => {}
        }
    });
}

/// The shortcuts of copying, closing and so on are a menu's on macOS, which shows it while the window is in front
#[cfg(target_os = "macos")]
mod menu {
    use objc2::{sel, runtime::Sel, MainThreadMarker, MainThreadOnly};
    use objc2_app_kit::{NSApplication, NSMenu, NSMenuItem};
    use objc2_foundation::{ns_string, NSString};
    fn of(mtm: MainThreadMarker, title: &NSString, items: &[(&NSString, Sel, &NSString)]) -> objc2::rc::Retained<NSMenuItem> {
        let menu = NSMenu::initWithTitle(NSMenu::alloc(mtm), title);
        for (name, action, key) in items {
            let item = unsafe { NSMenuItem::initWithTitle_action_keyEquivalent(NSMenuItem::alloc(mtm), name, Some(*action), key) };
            menu.addItem(&item);
        }
        let top = NSMenuItem::new(mtm);
        top.setSubmenu(Some(&menu));
        top
    }
    pub fn add() {
        let mtm = MainThreadMarker::new().expect("the main thread");
        let bar = NSMenu::new(mtm);
        // cmd-Q closes this window and not the program that opened it
        bar.addItem(&of(mtm, ns_string!("Window"), &[(ns_string!("Close"), sel!(performClose:), ns_string!("w")), (ns_string!("Close Page"), sel!(performClose:), ns_string!("q")),
                                                    (ns_string!("Minimize"), sel!(performMiniaturize:), ns_string!("m"))]));
        bar.addItem(&of(mtm, ns_string!("Edit"), &[(ns_string!("Undo"), sel!(undo:), ns_string!("z")), (ns_string!("Cut"), sel!(cut:), ns_string!("x")),
                                                  (ns_string!("Copy"), sel!(copy:), ns_string!("c")), (ns_string!("Paste"), sel!(paste:), ns_string!("v")),
                                                  (ns_string!("Select All"), sel!(selectAll:), ns_string!("a"))]));
        NSApplication::sharedApplication(mtm).setMainMenu(Some(&bar));
    }
}
