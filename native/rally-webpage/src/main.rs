// TRIAL (#673): one page in a window of its own, in a process of its own, with the system's web view.
// Commands come in on standard input, a line each: go URL, title TEXT, size W H, front, close. What happens goes out, a line each.
#![cfg_attr(windows, windows_subsystem = "windows")]
use std::io::{BufRead, Write};
use tao::{dpi::LogicalSize, event::{Event, WindowEvent}, event_loop::{ControlFlow, EventLoopBuilder}, window::WindowBuilder};
use wry::{NewWindowResponse, PageLoadEvent, PermissionResponse, WebViewBuilder};

fn say(line: String) {
    let mut o = std::io::stdout().lock();
    let _ = writeln!(o, "{}", line.replace(['\n', '\r'], " "));
    let _ = o.flush();
}

fn main() {
    // WebKitGTK holds a page's process to a sandbox only when asked, before its first process; wry has no way to ask
    #[cfg(target_os = "linux")]
    unsafe { std::env::set_var("WEBKIT_FORCE_SANDBOX", "1") };
    let mut args = std::env::args().skip(1);
    let url = args.next().expect("an address");
    let allowed = args.next().expect("what it may go to, as the start of an address");
    let began = std::time::Instant::now();
    let mut builder = EventLoopBuilder::<String>::with_user_event();
    let events = builder.build();
    let proxy = events.create_proxy();
    std::thread::spawn(move || {
        for line in std::io::stdin().lock().lines() {
            match line { Ok(l) => { if proxy.send_event(l).is_err() { return } } Err(_) => break }
        }
        let _ = proxy.send_event("close".into());      // the program is gone
    });
    let window = WindowBuilder::new().with_title("A page").with_inner_size(LogicalSize::new(800.0, 600.0)).build(&events).unwrap();
    let web = WebViewBuilder::new()
        .with_incognito(true)
        .with_clipboard(false)
        .with_devtools(false)
        .with_navigation_handler(move |to| { let ok = to.starts_with(&allowed); say(format!("navigate {} {}", ok, to)); ok })
        .with_new_window_req_handler(|to, _| { say(format!("window refused {}", to)); NewWindowResponse::Deny })
        .with_download_started_handler(|from, _| { say(format!("download refused {}", from)); false })
        .with_permission_handler(|kind| { say(format!("permission refused {:?}", kind)); PermissionResponse::Deny })
        .with_document_title_changed_handler(|t| say(format!("title {}", t)))
        .with_on_page_load_handler(move |e, u| say(format!("{} {} ms {}", match e { PageLoadEvent::Started => "started", PageLoadEvent::Finished => "finished" }, began.elapsed().as_millis(), u)))
        .with_url(&url);
    #[cfg(target_os = "linux")]
    let web = { use tao::platform::unix::WindowExtUnix; use wry::WebViewBuilderExtUnix; web.build_gtk(window.default_vbox().unwrap()) };
    #[cfg(not(target_os = "linux"))]
    let web = web.build(&window);
    let web = match web { Ok(w) => w, Err(e) => { say(format!("failed {}", e)); std::process::exit(3) } };
    #[cfg(target_os = "linux")]
    {
        use webkit2gtk::{WebContextExt, WebViewExt}; use wry::WebViewExtUnix;
        say(format!("sandbox {}", web.webview().context().unwrap().is_sandbox_enabled()));
    }
    say(format!("engine {:?}", wry::webview_version()));
    events.run(move |event, _, flow| {
        *flow = ControlFlow::Wait;
        match event {
            Event::UserEvent(line) => {
                let (word, rest) = line.split_once(' ').unwrap_or((&line, ""));
                match word {
                    "go" => { let _ = web.load_url(rest); }
                    "title" => window.set_title(rest),
                    "front" => window.set_focus(),
                    "close" => *flow = ControlFlow::Exit,
                    _ => say(format!("unknown {}", word)),
                }
            }
            Event::WindowEvent { event: WindowEvent::CloseRequested, .. } => { say("closed".into()); *flow = ControlFlow::Exit }
            _ => {}
        }
    });
}
