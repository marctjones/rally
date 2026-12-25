//! A small C interface over AccessKit's platform adapters for Rally, a Racket GUI framework:
//! AT-SPI on Linux (accesskit_unix), UI Automation on Windows (accesskit_windows).
//!
//! Rally builds AccessKit `TreeUpdate`s in Racket and hands them over as AccessKit's own JSON
//! (its serde form), so this library has no schema of its own to keep in step. Actions from
//! assistive technologies are queued as JSON `ActionRequest`s and Racket is woken, so it picks them
//! up on its own thread: AccessKit calls its handlers from another thread, and Racket code must not
//! run there. On Linux an eventfd becomes readable; on Windows a message is posted to the window,
//! whose window procedure (Racket's) then takes the actions.
//!
//! On Windows the adapter subclasses the window (SubclassingAdapter), so it answers WM_GETOBJECT
//! itself, from the whole tree it keeps, without calling into Racket; it tracks the window's focus
//! from WM_SETFOCUS and WM_KILLFOCUS, so rally_ak_set_window_focused does nothing there.
//!
//! Rally makes no tree until {"action":"activated"} says that an assistive technology asks for one; the
//! activation handler answers with none then, and AccessKit waits for the first update. From then on the adapter
//! keeps the whole tree (every update merged in), so when an assistive technology comes again, the handler
//! answers with the full tree without calling into Racket.
//!
//! Nothing here unwinds into its caller, neither Racket nor AccessKit's thread: a panic becomes the function's "could not"
//! answer, said on standard error, and a lock that a panic left is taken all the same.
//!
//! C interface (all strings UTF-8, NUL-terminated; NULL for the RallyAk is answered as "could not"):
//!   int  rally_ak_interface(void);          the number of this interface, for a caller made for another one to tell
//!   RallyAk *rally_ak_new(const char *toolkit_name, const char *toolkit_version);         Linux
//!   RallyAk *rally_ak_new_window(const char *toolkit_name, const char *toolkit_version,
//!                                void *hwnd, unsigned wake_message);    Windows: before the window
//!                                is first shown; actions post wake_message to hwnd
//!   int  rally_ak_update(RallyAk *, const char *tree_update_json);   0 ok, -1 bad JSON or could not
//!   void rally_ak_set_window_focused(RallyAk *, int focused);
//!   void rally_ak_set_window_bounds(RallyAk *, double x, double y, double w, double h);
//!   int  rally_ak_action_fd(RallyAk *);      readable while actions are queued (Linux; -1 elsewhere)
//!   char *rally_ak_take_action(RallyAk *);   the oldest action as JSON, or NULL; {"action":"activated"}
//!                                is not one: an assistive technology has just asked for the tree
//!   int  rally_ak_is_active(RallyAk *);      an assistive technology has asked for the tree
//!   void rally_ak_free_string(char *);
//!   void rally_ak_free(RallyAk *);

use accesskit::{ActionRequest, Node, NodeId, TreeId, TreeInfo, TreeUpdate};
use std::collections::{HashMap, VecDeque};
use std::ffi::{c_char, c_int, CStr, CString};
#[cfg(target_os = "linux")]
use std::os::fd::{AsRawFd, FromRawFd, OwnedFd};
use std::sync::atomic::{AtomicBool, Ordering};
use std::panic::{catch_unwind, AssertUnwindSafe};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};

/// The number of this interface. It goes up when a function here takes or answers something else.
#[no_mangle]
pub extern "C" fn rally_ak_interface() -> c_int { 1 }

/// Runs f; a panic in it is said, and `bad` is the answer.
fn guarded<R>(bad: R, f: impl FnOnce() -> R) -> R {
    catch_unwind(AssertUnwindSafe(f)).unwrap_or_else(|p| {
        let why = p.downcast_ref::<String>().map(String::as_str).or_else(|| p.downcast_ref::<&str>().copied()).unwrap_or("no reason given");
        // not eprintln!, which panics where there is no standard error
        let _ = std::io::Write::write_all(&mut std::io::stderr(), format!("rally-accesskit: {why}\n").as_bytes());
        bad
    })
}
/// What is shared, whatever became of the last who had it: each change to it leaves it whole.
fn locked(shared: &Mutex<Shared>) -> MutexGuard<'_, Shared> { shared.lock().unwrap_or_else(PoisonError::into_inner) }

/// More actions than a person's clicks: past this many nobody is taking them, and the newest are dropped.
const MOST_ACTIONS: usize = 10_000;

#[derive(Default)]
struct Shared {
    nodes: HashMap<NodeId, Node>,
    root: Option<NodeId>,
    focus: Option<NodeId>,
    toolkit: (Option<String>, Option<String>),
    actions: VecDeque<String>,
    /// Whether an update was refused, so that the adapter lacks what it said.
    behind: bool,
}

impl Shared {
    fn push(&mut self, action: String) {
        if self.actions.len() < MOST_ACTIONS { self.actions.push_back(action) }
    }
    /// -> whether what there is now is a tree. AccessKit panics at one that is not, on a thread of its own too.
    fn merge(&mut self, u: &TreeUpdate) -> bool {
        if let Some(t) = &u.tree {
            self.root = Some(t.root);
        }
        for (id, n) in &u.nodes {
            self.nodes.insert(*id, n.clone());
        }
        self.focus = Some(u.focus);
        // keep only what is reachable from the root, so removed nodes go away
        let Some(root) = self.root else { return false };
        let mut whole = true;
        let mut keep = HashMap::new();
        let mut stack = vec![root];
        while let Some(id) = stack.pop() {
            match self.nodes.remove(&id) {
                Some(n) => {
                    stack.extend(n.children().iter().copied());
                    keep.insert(id, n);
                }
                None => whole = false,      // no such node, or one in two places
            }
        }
        self.nodes = keep;
        whole && self.nodes.contains_key(&u.focus)
    }

    fn full(&self) -> Option<TreeUpdate> {
        if self.behind { return None }
        let root = self.root?;
        let mut info = TreeInfo::new(root);
        info.toolkit_name = self.toolkit.0.clone();
        info.toolkit_version = self.toolkit.1.clone();
        Some(TreeUpdate {
            nodes: self.nodes.iter().map(|(k, v)| (*k, v.clone())).collect(),
            tree: Some(info),
            tree_id: TreeId::ROOT,
            focus: self.focus.unwrap_or(root),
        })
    }
}

/// How Racket is woken when an action is queued: an eventfd (Linux), or a message posted to the
/// window (Windows; the HWND as an integer, so the handler is Send).
/// The adapter's action handler can outlive rally_ak_free, on AccessKit's thread: the eventfd closes with
/// the last of the two that hold it.
#[derive(Clone)]
enum Waker {
    #[cfg(target_os = "linux")]
    Fd(Arc<OwnedFd>),
    #[cfg(windows)]
    Window(isize, u32),
}

pub struct RallyAk {
    shared: Arc<Mutex<Shared>>,
    active: Arc<AtomicBool>,
    waker: Waker,
    #[cfg(target_os = "linux")]
    adapter: accesskit_unix::Adapter,
    #[cfg(windows)]
    adapter: accesskit_windows::SubclassingAdapter,
}

struct Activation(Arc<Mutex<Shared>>, Arc<AtomicBool>, Waker);
/// Queued as an action when an assistive technology first asks: Rally then sends the texts whole.
const ACTIVATED: &str = r#"{"action":"activated"}"#;
impl accesskit::ActivationHandler for Activation {
    fn request_initial_tree(&mut self) -> Option<TreeUpdate> {
        guarded(None, || {
            self.1.store(true, Ordering::SeqCst);
            let mut s = locked(&self.0);
            s.push(ACTIVATED.into());
            signal(&self.2);
            s.full()
        })
    }
}

struct Actions(Arc<Mutex<Shared>>, Waker);
impl accesskit::ActionHandler for Actions {
    fn do_action(&mut self, request: ActionRequest) {
        guarded((), || {
            if let Ok(json) = serde_json::to_string(&request) {
                locked(&self.0).push(json);
                signal(&self.1);
            }
        })
    }
}

#[cfg(target_os = "linux")]
struct Deactivation(Arc<AtomicBool>);
#[cfg(target_os = "linux")]
impl accesskit::DeactivationHandler for Deactivation {
    fn deactivate_accessibility(&mut self) {
        self.0.store(false, Ordering::SeqCst);
    }
}

#[cfg(target_os = "linux")]
fn make_fd() -> OwnedFd {
    let fd = unsafe { libc::eventfd(0, libc::EFD_NONBLOCK | libc::EFD_CLOEXEC) };
    assert!(fd >= 0, "eventfd: {}", std::io::Error::last_os_error());
    unsafe { OwnedFd::from_raw_fd(fd) }
}

#[cfg(windows)]
#[link(name = "user32")]
extern "system" {
    fn PostMessageW(hwnd: isize, msg: u32, wparam: usize, lparam: isize) -> i32;
}

fn signal(w: &Waker) {
    match w {
        #[cfg(target_os = "linux")]
        Waker::Fd(fd) => {
            let one: u64 = 1;
            unsafe {
                libc::write(fd.as_raw_fd(), &one as *const u64 as *const libc::c_void, 8);
            }
        }
        // one message per action; the window procedure takes them all at the first
        #[cfg(windows)]
        Waker::Window(hwnd, msg) => unsafe {
            PostMessageW(*hwnd, *msg, 0, 0);
        },
    }
}

fn drain(w: &Waker) {
    match w {
        #[cfg(target_os = "linux")]
        Waker::Fd(fd) => {
            let mut v: u64 = 0;
            unsafe {
                libc::read(fd.as_raw_fd(), &mut v as *mut u64 as *mut libc::c_void, 8);
            }
        }
        #[cfg(windows)]
        Waker::Window(..) => {}
    }
}

unsafe fn opt_str(p: *const c_char) -> Option<String> {
    if p.is_null() {
        None
    } else {
        Some(CStr::from_ptr(p).to_string_lossy().into_owned())
    }
}

unsafe fn new_shared(toolkit_name: *const c_char, toolkit_version: *const c_char) -> (Arc<Mutex<Shared>>, Arc<AtomicBool>) {
    let shared = Arc::new(Mutex::new(Shared::default()));
    locked(&shared).toolkit = (opt_str(toolkit_name), opt_str(toolkit_version));
    (shared, Arc::new(AtomicBool::new(false)))
}

#[cfg(target_os = "linux")]
#[no_mangle]
pub unsafe extern "C" fn rally_ak_new(toolkit_name: *const c_char, toolkit_version: *const c_char) -> *mut RallyAk {
    guarded(std::ptr::null_mut(), || {
        let (shared, active) = new_shared(toolkit_name, toolkit_version);
        let waker = Waker::Fd(Arc::new(make_fd()));
        let adapter = accesskit_unix::Adapter::new(
            Activation(Arc::clone(&shared), Arc::clone(&active), waker.clone()),
            Actions(Arc::clone(&shared), waker.clone()),
            Deactivation(Arc::clone(&active)),
        );
        Box::into_raw(Box::new(RallyAk { shared, active, waker, adapter }))
    })
}

/// Windows: the adapter for one window, which must not have been shown yet (AccessKit subclasses
/// it). Returns NULL if hwnd is NULL.
#[cfg(windows)]
#[no_mangle]
pub unsafe extern "C" fn rally_ak_new_window(
    toolkit_name: *const c_char,
    toolkit_version: *const c_char,
    hwnd: *mut std::ffi::c_void,
    wake_message: u32,
) -> *mut RallyAk {
    if hwnd.is_null() {
        return std::ptr::null_mut();
    }
    guarded(std::ptr::null_mut(), || {
        let (shared, active) = new_shared(toolkit_name, toolkit_version);
        let waker = Waker::Window(hwnd as isize, wake_message);
        let adapter = accesskit_windows::SubclassingAdapter::new(
            accesskit_windows::HWND(hwnd),
            Activation(Arc::clone(&shared), Arc::clone(&active), waker.clone()),
            Actions(Arc::clone(&shared), waker.clone()),
        );
        Box::into_raw(Box::new(RallyAk { shared, active, waker, adapter }))
    })
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_update(ak: *mut RallyAk, json: *const c_char) -> c_int {
    if ak.is_null() || json.is_null() {
        return -1;
    }
    guarded(-1, || {
        let ak = &mut *ak;
        let text = CStr::from_ptr(json).to_string_lossy();
        let update: TreeUpdate = match serde_json::from_str(&text) {
            Ok(u) => u,
            Err(e) => {
                eprintln!("rally-accesskit: bad tree update: {e}");
                return -1;
            }
        };
        let first = {
            let mut s = locked(&ak.shared);
            let first = s.root.is_none();
            if !s.merge(&update) {
                s.behind = true;
                return -1;
            }
            std::mem::take(&mut s.behind) || first
        };
        let shared = Arc::clone(&ak.shared);
        let factory = move || {
            // the adapter's first tree must be whole, and one after an update it was not given
            if first { locked(&shared).full().unwrap_or(update) } else { update }
        };
        #[cfg(target_os = "linux")]
        ak.adapter.update_if_active(factory);
        // UI Automation's events are raised here, on the window's thread, with no lock held
        #[cfg(windows)]
        if let Some(events) = ak.adapter.update_if_active(factory) {
            events.raise();
        }
        0
    })
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_set_window_focused(ak: *mut RallyAk, focused: c_int) {
    #[cfg(target_os = "linux")]
    if !ak.is_null() {
        guarded((), || (*ak).adapter.update_window_focus_state(focused != 0));
    }
    #[cfg(not(target_os = "linux"))]
    let _ = (ak, focused);
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_set_window_bounds(ak: *mut RallyAk, x: f64, y: f64, w: f64, h: f64) {
    let r = accesskit::Rect { x0: x, y0: y, x1: x + w, y1: y + h };
    #[cfg(target_os = "linux")]
    if !ak.is_null() {
        guarded((), || (*ak).adapter.set_root_window_bounds(r, r));
    }
    #[cfg(not(target_os = "linux"))]
    let _ = (ak, r);
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_action_fd(ak: *mut RallyAk) -> c_int {
    if ak.is_null() {
        return -1;
    }
    match &(*ak).waker {
        #[cfg(target_os = "linux")]
        Waker::Fd(fd) => fd.as_raw_fd(),
        #[allow(unreachable_patterns)]
        _ => -1,
    }
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_take_action(ak: *mut RallyAk) -> *mut c_char {
    if ak.is_null() {
        return std::ptr::null_mut();
    }
    guarded(std::ptr::null_mut(), || {
        let ak = &*ak;
        let mut s = locked(&ak.shared);
        let action = s.actions.pop_front();
        if s.actions.is_empty() {
            drain(&ak.waker);
        }
        action.and_then(|json| CString::new(json).ok()).map_or(std::ptr::null_mut(), CString::into_raw)
    })
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_is_active(ak: *mut RallyAk) -> c_int {
    (!ak.is_null() && (*ak).active.load(Ordering::SeqCst)) as c_int
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_free_string(s: *mut c_char) {
    if !s.is_null() {
        drop(CString::from_raw(s));
    }
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_free(ak: *mut RallyAk) {
    if !ak.is_null() {
        // Windows: dropping the adapter removes its subclass from the window
        guarded((), || drop(Box::from_raw(ak)));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use accesskit::Role;

    #[test]
    fn a_panic_is_an_answer_and_leaves_the_lock_usable() {
        let shared = Arc::new(Mutex::new(Shared::default()));
        let answer = guarded(-1, || {
            let _held = shared.lock().unwrap();
            panic!("in the middle");
        });
        assert_eq!(answer, -1);
        assert!(shared.is_poisoned());
        locked(&shared).push("{}".into());
        assert_eq!(locked(&shared).actions.len(), 1);
    }
    #[test]
    fn actions_that_nobody_takes_do_not_pile_up() {
        let mut s = Shared::default();
        for _ in 0..MOST_ACTIONS + 5 { s.push(String::new()) }
        assert_eq!(s.actions.len(), MOST_ACTIONS);
    }
    #[test]
    fn what_is_no_tree_is_told_apart() {
        let node = |children: &[u64]| {
            let mut n = Node::new(Role::Group);
            n.set_children(children.iter().map(|c| NodeId(*c)).collect::<Vec<_>>());
            n
        };
        let update = |nodes: Vec<(u64, Node)>, focus: u64| TreeUpdate {
            nodes: nodes.into_iter().map(|(id, n)| (NodeId(id), n)).collect(),
            tree: Some(TreeInfo::new(NodeId(1))),
            tree_id: TreeId::ROOT,
            focus: NodeId(focus),
        };
        let mut s = Shared::default();
        assert!(s.merge(&update(vec![(1, node(&[2, 3])), (2, node(&[])), (3, node(&[]))], 2)));
        assert!(!s.merge(&update(vec![], 9)), "the focus is on no node");
        assert!(!s.merge(&update(vec![(1, node(&[2, 3, 4]))], 1)), "a child is missing");
        assert!(!s.merge(&update(vec![(1, node(&[2, 3])), (2, node(&[3]))], 1)), "a node is in two places");
        assert!(s.merge(&update(vec![(1, node(&[2])), (2, node(&[]))], 1)));
        assert_eq!(s.nodes.len(), 2);
    }
    #[test]
    fn nothing_is_asked_of_no_adapter() {
        let none = std::ptr::null_mut();
        unsafe {
            assert_eq!(rally_ak_update(none, c"{}".as_ptr()), -1);
            assert!(rally_ak_take_action(none).is_null());
            assert_eq!((rally_ak_is_active(none), rally_ak_action_fd(none)), (0, -1));
            rally_ak_free(none);
        }
    }

    #[test]
    fn json_round_trip_and_merge_drops_unreachable_nodes() {
        let mut root = Node::new(Role::Window);
        root.set_children(vec![NodeId(2), NodeId(3)]);
        let mut b = Node::new(Role::Button);
        b.set_label("OK");
        let u = TreeUpdate {
            nodes: vec![(NodeId(1), root), (NodeId(2), b), (NodeId(3), Node::new(Role::TextInput))],
            tree: Some(TreeInfo::new(NodeId(1))),
            tree_id: TreeId::ROOT,
            focus: NodeId(2),
        };
        let json = serde_json::to_string(&u).unwrap();
        println!("{json}");
        let back: TreeUpdate = serde_json::from_str(&json).unwrap();
        let mut s = Shared::default();
        s.merge(&back);
        assert_eq!(s.nodes.len(), 3);
        let mut root2 = Node::new(Role::Window);
        root2.set_children(vec![NodeId(2)]);
        s.merge(&TreeUpdate { nodes: vec![(NodeId(1), root2)], tree: None, tree_id: TreeId::ROOT, focus: NodeId(1) });
        assert_eq!(s.nodes.len(), 2);
        assert_eq!(s.full().unwrap().focus, NodeId(1));
    }
}
