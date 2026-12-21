//! A small C interface over AccessKit's platform adapter for Rally, a Racket GUI framework.
//!
//! Rally builds AccessKit `TreeUpdate`s in Racket and hands them over as AccessKit's own JSON
//! (its serde form), so this library has no schema of its own to keep in step. Actions from
//! assistive technologies are queued as JSON `ActionRequest`s and an eventfd becomes readable,
//! so Racket picks them up on its own thread: AccessKit calls its handlers from another thread,
//! and Racket code must not run there.
//!
//! The adapter keeps the whole tree (every update merged in), so when an assistive technology
//! starts later, the activation handler answers with the full tree without calling into Racket.
//!
//! C interface (all strings UTF-8, NUL-terminated):
//!   RallyAk *rally_ak_new(const char *toolkit_name, const char *toolkit_version);
//!   int  rally_ak_update(RallyAk *, const char *tree_update_json);   0 ok, -1 bad JSON
//!   void rally_ak_set_window_focused(RallyAk *, int focused);
//!   void rally_ak_set_window_bounds(RallyAk *, double x, double y, double w, double h);
//!   int  rally_ak_action_fd(RallyAk *);      readable while actions are queued
//!   char *rally_ak_take_action(RallyAk *);   the oldest action as JSON, or NULL
//!   int  rally_ak_is_active(RallyAk *);      an assistive technology has asked for the tree
//!   void rally_ak_free_string(char *);
//!   void rally_ak_free(RallyAk *);

use accesskit::{ActionRequest, Node, NodeId, TreeId, TreeInfo, TreeUpdate};
use std::collections::{HashMap, VecDeque};
use std::ffi::{c_char, c_int, CStr, CString};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

#[derive(Default)]
struct Shared {
    nodes: HashMap<NodeId, Node>,
    root: Option<NodeId>,
    focus: Option<NodeId>,
    toolkit: (Option<String>, Option<String>),
    actions: VecDeque<String>,
}

impl Shared {
    fn merge(&mut self, u: &TreeUpdate) {
        if let Some(t) = &u.tree {
            self.root = Some(t.root);
        }
        for (id, n) in &u.nodes {
            self.nodes.insert(*id, n.clone());
        }
        self.focus = Some(u.focus);
        // keep only what is reachable from the root, so removed nodes go away
        if let Some(root) = self.root {
            let mut keep = HashMap::new();
            let mut stack = vec![root];
            while let Some(id) = stack.pop() {
                if let Some(n) = self.nodes.remove(&id) {
                    stack.extend(n.children().iter().copied());
                    keep.insert(id, n);
                }
            }
            self.nodes = keep;
        }
    }

    fn full(&self) -> Option<TreeUpdate> {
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

pub struct RallyAk {
    shared: Arc<Mutex<Shared>>,
    active: Arc<AtomicBool>,
    event_fd: c_int,
    #[cfg(target_os = "linux")]
    adapter: accesskit_unix::Adapter,
}

struct Activation(Arc<Mutex<Shared>>, Arc<AtomicBool>);
impl accesskit::ActivationHandler for Activation {
    fn request_initial_tree(&mut self) -> Option<TreeUpdate> {
        self.1.store(true, Ordering::SeqCst);
        self.0.lock().unwrap().full()
    }
}

struct Actions(Arc<Mutex<Shared>>, c_int);
impl accesskit::ActionHandler for Actions {
    fn do_action(&mut self, request: ActionRequest) {
        if let Ok(json) = serde_json::to_string(&request) {
            self.0.lock().unwrap().actions.push_back(json);
            signal(self.1);
        }
    }
}

struct Deactivation(Arc<AtomicBool>);
impl accesskit::DeactivationHandler for Deactivation {
    fn deactivate_accessibility(&mut self) {
        self.0.store(false, Ordering::SeqCst);
    }
}

#[cfg(target_os = "linux")]
fn make_fd() -> c_int {
    unsafe { libc::eventfd(0, libc::EFD_NONBLOCK | libc::EFD_CLOEXEC) }
}
#[cfg(target_os = "linux")]
fn signal(fd: c_int) {
    let one: u64 = 1;
    unsafe {
        libc::write(fd, &one as *const u64 as *const libc::c_void, 8);
    }
}
#[cfg(target_os = "linux")]
fn drain(fd: c_int) {
    let mut v: u64 = 0;
    unsafe {
        libc::read(fd, &mut v as *mut u64 as *mut libc::c_void, 8);
    }
}

unsafe fn opt_str(p: *const c_char) -> Option<String> {
    if p.is_null() {
        None
    } else {
        Some(CStr::from_ptr(p).to_string_lossy().into_owned())
    }
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_new(toolkit_name: *const c_char, toolkit_version: *const c_char) -> *mut RallyAk {
    let shared = Arc::new(Mutex::new(Shared::default()));
    shared.lock().unwrap().toolkit = (opt_str(toolkit_name), opt_str(toolkit_version));
    let active = Arc::new(AtomicBool::new(false));
    let fd = make_fd();
    #[cfg(target_os = "linux")]
    let adapter = accesskit_unix::Adapter::new(
        Activation(Arc::clone(&shared), Arc::clone(&active)),
        Actions(Arc::clone(&shared), fd),
        Deactivation(Arc::clone(&active)),
    );
    Box::into_raw(Box::new(RallyAk { shared, active, event_fd: fd, adapter }))
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_update(ak: *mut RallyAk, json: *const c_char) -> c_int {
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
        let mut s = ak.shared.lock().unwrap();
        let first = s.root.is_none();
        s.merge(&update);
        first
    };
    let shared = Arc::clone(&ak.shared);
    ak.adapter.update_if_active(move || {
        // the adapter's first tree must be whole
        if first { shared.lock().unwrap().full().unwrap_or(update) } else { update }
    });
    0
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_set_window_focused(ak: *mut RallyAk, focused: c_int) {
    (*ak).adapter.update_window_focus_state(focused != 0);
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_set_window_bounds(ak: *mut RallyAk, x: f64, y: f64, w: f64, h: f64) {
    let r = accesskit::Rect { x0: x, y0: y, x1: x + w, y1: y + h };
    (*ak).adapter.set_root_window_bounds(r, r);
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_action_fd(ak: *mut RallyAk) -> c_int {
    (*ak).event_fd
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_take_action(ak: *mut RallyAk) -> *mut c_char {
    let ak = &*ak;
    let mut s = ak.shared.lock().unwrap();
    match s.actions.pop_front() {
        Some(json) => {
            if s.actions.is_empty() {
                drain(ak.event_fd);
            }
            CString::new(json).map(|c| c.into_raw()).unwrap_or(std::ptr::null_mut())
        }
        None => {
            drain(ak.event_fd);
            std::ptr::null_mut()
        }
    }
}

#[no_mangle]
pub unsafe extern "C" fn rally_ak_is_active(ak: *mut RallyAk) -> c_int {
    (*ak).active.load(Ordering::SeqCst) as c_int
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
        let ak = Box::from_raw(ak);
        libc::close(ak.event_fd);
        drop(ak);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use accesskit::Role;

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
