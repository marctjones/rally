//! WebView2 asks before the window goes somewhere, but may have sent the request by then, and wry doesn't hear what it asks about frames. So a page or a
//! frame of a site that isn't named gets no answer from outside: the request ends here.
use std::rc::Rc;
use webview2_com::{Microsoft::Web::WebView2::Win32::*, *};
use windows::core::{w, Interface, Result, PWSTR};
use wry::{WebView, WebViewExtWindows};

pub fn before_a_request(web: &WebView, may_go: Rc<dyn Fn(&str) -> bool>, refused: fn(&str)) -> Result<()> {
    let (view, maker) = (web.webview(), web.environment());
    let mut token = 0;
    unsafe {
        let in_frame = move |to: &str| matches!(to.split('#').next(), Some("about:blank" | "about:srcdoc")) || may_go(to);
        let answered = in_frame.clone();
        view.add_FrameNavigationStarting(&NavigationStartingEventHandler::create(Box::new(move |_, about| {
            let Some(about) = about else { return Ok(()) };
            let mut to = PWSTR::null();
            about.Uri(&mut to)?;
            let to = take_pwstr(to);
            if !in_frame(&to) {
                refused(&to);
                about.SetCancel(true)?;
            }
            Ok(())
        })), &mut token)?;
        // a site's question for a password would come in the browser's look, with words of the site's
        if let Ok(newer) = view.cast::<ICoreWebView2_10>() {
            newer.add_BasicAuthenticationRequested(&BasicAuthenticationRequestedEventHandler::create(Box::new(|_, question| {
                if let Some(question) = question { question.SetCancel(true)? }
                Ok(())
            })), &mut token)?;
        }
        match view.cast::<ICoreWebView2_22>() {
            // frames of other sites too
            Ok(newer) => newer.AddWebResourceRequestedFilterWithRequestSourceKinds(w!("*"), COREWEBVIEW2_WEB_RESOURCE_CONTEXT_DOCUMENT, COREWEBVIEW2_WEB_RESOURCE_REQUEST_SOURCE_KINDS_ALL)?,
            Err(_) => view.AddWebResourceRequestedFilter(w!("*"), COREWEBVIEW2_WEB_RESOURCE_CONTEXT_DOCUMENT)?,
        }
        view.add_WebResourceRequested(&WebResourceRequestedEventHandler::create(Box::new(move |_, about| {
            let Some(about) = about else { return Ok(()) };
            let mut to = PWSTR::null();
            about.Request()?.Uri(&mut to)?;
            if !answered(&take_pwstr(to)) {
                // no content: whatever is shown stays
                about.SetResponse(&maker.CreateWebResourceResponse(None, 204, w!("No Content"), w!(""))?)?;
            }
            Ok(())
        })), &mut token)?;
    }
    Ok(())
}
