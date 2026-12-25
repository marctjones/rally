//! Windows: the program runs in an AppContainer of its own, in a job. The container may open what every packaged application may
//! (Windows itself, Program Files) and what its own identity is given; it has no capability, so it reaches no network, this computer's own
//! included. The job lets it start nothing, and keeps it from the clipboard and other programs' windows.
//!
//! Its identity is given the files by an entry in their access lists, which --release takes away again. The identity is new for
//! each start, so an entry that stays, since the computer was turned off, is nobody's.
use super::{racket, Request};
use std::ffi::{c_void, OsStr, OsString};
use std::os::windows::ffi::OsStrExt;
use std::{mem, ptr};
use windows_sys::core::PWSTR;
use windows_sys::Win32::Foundation::*;
use windows_sys::Win32::Security::Authorization::*;
use windows_sys::Win32::Security::Isolation::*;
use windows_sys::Win32::Security::*;
use windows_sys::Win32::Storage::FileSystem::*;
use windows_sys::Win32::System::Console::*;
use windows_sys::Win32::System::JobObjects::*;
use windows_sys::Win32::System::SystemServices::{JOB_OBJECT_MSG_JOB_MEMORY_LIMIT, JOB_OBJECT_MSG_PROCESS_MEMORY_LIMIT};
use windows_sys::Win32::System::Threading::*;
use windows_sys::Win32::System::IO::*;

/// The exit code that says that the memory limit was met; rally/platform/private/processes-windows.rkt has it too.
const OUT_OF_MEMORY: i32 = 0x5261_4D4D;
/// Every packaged application, S-1-15-2-1: what may be read by it, a container can read with no entry of its own.
const EVERY_PACKAGE: &str = "S-1-15-2-1";
const READ: u32 = FILE_GENERIC_READ | FILE_GENERIC_EXECUTE;
/// Of winbase.h: the program may start no other.
const PROCESS_CREATION_CHILD_PROCESS_RESTRICTED: u32 = 1;
const WRITE: u32 = FILE_GENERIC_READ | FILE_GENERIC_WRITE | DELETE;

fn failed(what: &str) -> String { format!("{what}: {}", std::io::Error::last_os_error()) }
fn failed_with(what: &str, code: u32) -> String { format!("{what}: {}", std::io::Error::from_raw_os_error(code as i32)) }
fn wide(s: &OsStr) -> Vec<u16> { s.encode_wide().chain([0]).collect() }

/// A handle that is closed, or a pointer that is freed, when it goes.
struct Handle(HANDLE);
impl Drop for Handle { fn drop(&mut self) { unsafe { CloseHandle(self.0); } } }
struct Local(*mut c_void);
impl Drop for Local { fn drop(&mut self) { unsafe { LocalFree(self.0); } } }
struct Sid(PSID);
impl Drop for Sid { fn drop(&mut self) { unsafe { FreeSid(self.0); } } }

// ---- the container ----

fn make_container(name: &OsStr) -> Result<Sid, String> {
    if name.is_empty() { return Err("no --container".into()) }
    let name = wide(name);
    let mut sid = ptr::null_mut();
    let r = unsafe { CreateAppContainerProfile(name.as_ptr(), name.as_ptr(), name.as_ptr(), ptr::null(), 0, &mut sid) };
    if r != 0 { return Err(format!("this Windows makes no AppContainer (error {r:#x}); Windows 10 or later has what is needed")) }
    Ok(Sid(sid))
}
fn container_sid(name: &OsStr) -> Result<Sid, String> {
    let mut sid = ptr::null_mut();
    let r = unsafe { DeriveAppContainerSidFromAppContainerName(wide(name).as_ptr(), &mut sid) };
    if r != 0 { return Err(format!("the AppContainer's identity (error {r:#x})")) }
    Ok(Sid(sid))
}
fn remove_container(name: &OsStr) { unsafe { DeleteAppContainerProfile(wide(name).as_ptr()); } }

// ---- access lists ----

/// Runs f while no other rally_sandbox changes access lists: a change reads the list, and writes it whole.
fn alone<R>(f: impl FnOnce() -> R) -> Result<R, String> {
    let m = unsafe { CreateMutexW(ptr::null(), 0, wide(OsStr::new("Local\\rally-sandbox-access")).as_ptr()) };
    if m.is_null() { return Err(failed("the lock of the access lists")) }
    let m = Handle(m);
    if unsafe { WaitForSingleObject(m.0, INFINITE) } == WAIT_FAILED { return Err(failed("the lock of the access lists")) }
    let r = f();
    unsafe { ReleaseMutex(m.0) };
    Ok(r)
}

/// The access list of a file or folder, and what it lies in.
fn access_list(path: &[u16]) -> Result<(*mut ACL, Local), u32> {
    let (mut list, mut whole) = (ptr::null_mut(), ptr::null_mut());
    let e = unsafe { GetNamedSecurityInfoW(path.as_ptr(), SE_FILE_OBJECT, DACL_SECURITY_INFORMATION, ptr::null_mut(), ptr::null_mut(), &mut list, ptr::null_mut(), &mut whole) };
    if e == 0 { Ok((list, Local(whole))) } else { Err(e) }
}

/// What a list lets an identity do: here, and with all that comes to lie below.
struct Rights { here: u32, below: u32, named: bool }
fn rights_of(list: *const ACL, who: PSID) -> Rights {
    let mut rights = Rights { here: 0, below: 0, named: false };
    if list.is_null() { return rights }
    for i in 0..unsafe { (*list).AceCount } as u32 {
        let mut entry = ptr::null_mut();
        if unsafe { GetAce(list, i, &mut entry) } == 0 { continue }
        let entry = entry as *const ACCESS_ALLOWED_ACE;
        const ALLOWED: u8 = 0;
        unsafe {
            if (*entry).Header.AceType != ALLOWED || EqualSid(ptr::addr_of!((*entry).SidStart) as PSID, who) == 0 { continue }
            let (flags, mask) = ((*entry).Header.AceFlags as u32, specific((*entry).Mask));
            rights.named = true;
            if flags & INHERIT_ONLY_ACE == 0 { rights.here |= mask }
            if flags & BELOW == BELOW { rights.below |= mask }
        }
    }
    rights
}
const BELOW: u32 = CONTAINER_INHERIT_ACE | OBJECT_INHERIT_ACE;
/// An entry that is only there to be inherited may name the general rights, which stand for these of a file.
fn specific(mask: u32) -> u32 {
    [(GENERIC_READ, FILE_GENERIC_READ), (GENERIC_EXECUTE, FILE_GENERIC_EXECUTE), (GENERIC_WRITE, FILE_GENERIC_WRITE), (GENERIC_ALL, FILE_ALL_ACCESS)]
        .iter().filter(|(general, _)| mask & general != 0).fold(mask, |m, (_, these)| m | these)
}

/// Whether every package may read here and below, as in Program Files. An entry would then add nothing, and it takes seconds to
/// write one to each of the files of a large folder.
fn open_to_packages(list: *const ACL, folder: bool) -> bool {
    let mut packages = ptr::null_mut();
    if unsafe { ConvertStringSidToSidW(wide(OsStr::new(EVERY_PACKAGE)).as_ptr(), &mut packages) } == 0 { return false }
    let packages = Local(packages);
    let rights = rights_of(list, packages.0);
    rights.here & READ == READ && (!folder || rights.below & READ == READ)
}

/// Gives the identity the rights on path and all below it, or with none takes away what it was given.
fn change_access(path: &OsStr, sid: &Sid, rights: Option<u32>) -> Result<(), String> {
    let name = wide(path);
    let (old, _whole) = access_list(&name).map_err(|e| failed_with(&format!("the access list of {path:?}"), e))?;
    // it is open to all, and with an entry it would be open to the container alone
    if old.is_null() { return Err(format!("{path:?} has no access list to add to")) }
    if rights == Some(READ) && open_to_packages(old, std::path::Path::new(path).is_dir()) { return Ok(()) }
    if rights.is_none() && !rights_of(old, sid.0).named { return Ok(()) }
    let entry = EXPLICIT_ACCESS_W {
        grfAccessPermissions: rights.unwrap_or(0),
        grfAccessMode: if rights.is_some() { GRANT_ACCESS } else { REVOKE_ACCESS },
        grfInheritance: SUB_CONTAINERS_AND_OBJECTS_INHERIT,
        Trustee: TRUSTEE_W { pMultipleTrustee: ptr::null_mut(), MultipleTrusteeOperation: NO_MULTIPLE_TRUSTEE, TrusteeForm: TRUSTEE_IS_SID,
                             TrusteeType: TRUSTEE_IS_UNKNOWN, ptstrName: sid.0 as PWSTR },
    };
    let mut new = ptr::null_mut();
    let e = unsafe { SetEntriesInAclW(1, &entry, old, &mut new) };
    if e != 0 { return Err(failed_with("a new access list", e)) }
    let new = Local(new as *mut c_void);
    let e = unsafe { SetNamedSecurityInfoW(name.as_ptr(), SE_FILE_OBJECT, DACL_SECURITY_INFORMATION, ptr::null_mut(), ptr::null_mut(), new.0 as *const ACL, ptr::null()) };
    if e != 0 { return Err(failed_with(&format!("giving access to {path:?}"), e)) }
    Ok(())
}

// ---- the start ----

/// The arguments as one line, by the rules that Microsoft's C runtime reads it with.
fn command_line(words: &[OsString]) -> Vec<u16> {
    let (quote, slash) = (b'"' as u16, b'\\' as u16);
    let mut line = Vec::new();
    for w in words {
        if !line.is_empty() { line.push(b' ' as u16) }
        line.push(quote);
        let mut slashes = 0;
        for c in w.encode_wide() {
            // slashes count double before a quote only
            if c == quote { line.extend(std::iter::repeat_n(slash, slashes + 1)) }
            slashes = if c == slash { slashes + 1 } else { 0 };
            line.push(c);
        }
        line.extend(std::iter::repeat_n(slash, slashes));
        line.push(quote);
    }
    line.push(0);
    line
}

/// The variables that are kept, sorted, each with a zero after it, and one more at the end.
fn environment(keep: &[OsString]) -> Vec<u16> {
    let mut entries: Vec<OsString> = keep.iter().filter_map(|name| {
        let mut e = name.to_ascii_uppercase();
        e.push("=");
        e.push(super::kept(name)?);
        Some(e)
    }).collect();
    entries.sort();
    entries.dedup();
    let mut block: Vec<u16> = entries.iter().flat_map(|e| wide(e)).collect();
    if block.is_empty() { block.push(0) }
    block.push(0);
    block
}

fn make_job(memory: Option<usize>) -> Result<(Handle, Handle), String> {
    unsafe {
        let job = CreateJobObjectW(ptr::null(), ptr::null());
        if job.is_null() { return Err(failed("a job")) }
        let job = Handle(job);
        let set = |class, value: *const c_void, size: usize, what: &str| {
            if SetInformationJobObject(job.0, class, value, size as u32) == 0 { Err(failed(what)) } else { Ok(()) }
        };
        let mut limits: JOBOBJECT_EXTENDED_LIMIT_INFORMATION = mem::zeroed();
        limits.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE | JOB_OBJECT_LIMIT_ACTIVE_PROCESS | JOB_OBJECT_LIMIT_DIE_ON_UNHANDLED_EXCEPTION;
        limits.BasicLimitInformation.ActiveProcessLimit = 1;
        if let Some(bytes) = memory {
            // the job's counts what the process shares with itself, too
            limits.BasicLimitInformation.LimitFlags |= JOB_OBJECT_LIMIT_PROCESS_MEMORY | JOB_OBJECT_LIMIT_JOB_MEMORY;
            limits.ProcessMemoryLimit = bytes;
            limits.JobMemoryLimit = bytes;
        }
        set(JobObjectExtendedLimitInformation, &limits as *const _ as _, mem::size_of_val(&limits), "the job's limits")?;
        let screen: JOB_OBJECT_UILIMIT = JOB_OBJECT_UILIMIT_HANDLES | JOB_OBJECT_UILIMIT_READCLIPBOARD | JOB_OBJECT_UILIMIT_WRITECLIPBOARD | JOB_OBJECT_UILIMIT_SYSTEMPARAMETERS
            | JOB_OBJECT_UILIMIT_DISPLAYSETTINGS | JOB_OBJECT_UILIMIT_GLOBALATOMS | JOB_OBJECT_UILIMIT_DESKTOP | JOB_OBJECT_UILIMIT_EXITWINDOWS;
        let ui = JOBOBJECT_BASIC_UI_RESTRICTIONS { UIRestrictionsClass: screen };
        set(JobObjectBasicUIRestrictions, &ui as *const _ as _, mem::size_of_val(&ui), "the job's limits on the screen")?;
        let port = CreateIoCompletionPort(INVALID_HANDLE_VALUE, ptr::null_mut(), 0, 1);
        if port.is_null() { return Err(failed("the job's messages")) }
        let port = Handle(port);
        let told = JOBOBJECT_ASSOCIATE_COMPLETION_PORT { CompletionKey: ptr::null_mut(), CompletionPort: port.0 };
        set(JobObjectAssociateCompletionPortInformation, &told as *const _ as _, mem::size_of_val(&told), "the job's messages")?;
        Ok((job, port))
    }
}
fn met_its_limit(port: &Handle) -> bool {
    let (mut message, mut key, mut about) = (0u32, 0usize, ptr::null_mut());
    while unsafe { GetQueuedCompletionStatus(port.0, &mut message, &mut key, &mut about, 0) } != 0 {
        if message == JOB_OBJECT_MSG_PROCESS_MEMORY_LIMIT || message == JOB_OBJECT_MSG_JOB_MEMORY_LIMIT { return true }
    }
    false
}

/// A list of attributes for a start, over the memory it lies in.
struct Attributes(Vec<usize>);
impl Attributes {
    fn new(count: u32) -> Result<Attributes, String> {
        let mut size = 0;
        unsafe { InitializeProcThreadAttributeList(ptr::null_mut(), count, 0, &mut size) };
        let mut a = Attributes(vec![0; size.div_ceil(size_of::<usize>())]);
        if unsafe { InitializeProcThreadAttributeList(a.list(), count, 0, &mut size) } == 0 { return Err(failed("the start's attributes")) }
        Ok(a)
    }
    fn list(&mut self) -> LPPROC_THREAD_ATTRIBUTE_LIST { self.0.as_mut_ptr() as _ }
    /// value stays where it is until the start
    fn set<T: ?Sized>(&mut self, attribute: u32, value: &T) -> Result<(), String> {
        let r = unsafe { UpdateProcThreadAttribute(self.list(), 0, attribute as usize, value as *const T as *const c_void, mem::size_of_val(value), ptr::null_mut(), ptr::null()) };
        if r == 0 { Err(failed("an attribute of the start")) } else { Ok(()) }
    }
}
impl Drop for Attributes { fn drop(&mut self) { unsafe { DeleteProcThreadAttributeList(self.list()) } } }

/// Whether the program is one that Windows starts at one address only, and so not in a container.
fn stands_in(program: &OsStr) -> bool { std::fs::read(program).is_ok_and(|file| racket::at_one_address(&file)) }
fn own_path() -> Result<OsString, String> { std::env::current_exe().map(OsString::from).map_err(|e| format!("rally_sandbox's own file: {e}")) }

/// Starts the program in the container and the job, with the three standard handles and no other.
fn run(r: &Request, sid: &Sid) -> Result<i32, String> {
    let program = &r.program[0];
    let lower = program.to_ascii_lowercase();
    // Windows would give these to its command line, with other rules for the arguments
    if [".bat", ".cmd"].iter().any(|e| lower.to_string_lossy().trim_end_matches(['.', ' ']).ends_with(e)) { return Err(format!("{program:?} is not a program")) }
    // rally_sandbox in the place of a Racket.exe, which Windows would not start here
    let words: Vec<OsString> = if stands_in(program) {
        [own_path()?, racket::OPTION.into()].into_iter().chain(r.program.iter().cloned()).collect()
    } else {
        r.program.clone()
    };
    let program = &words[0];
    let (job, port) = make_job(r.memory)?;
    let standard = [STD_INPUT_HANDLE, STD_OUTPUT_HANDLE, STD_ERROR_HANDLE].map(|n| unsafe { GetStdHandle(n) });
    let mut given: Vec<HANDLE> = Vec::new();
    for h in standard {
        if h.is_null() || h == INVALID_HANDLE_VALUE || given.contains(&h) { continue }
        if unsafe { SetHandleInformation(h, HANDLE_FLAG_INHERIT, HANDLE_FLAG_INHERIT) } == 0 { return Err(failed("a standard handle")) }
        given.push(h);
    }
    let identity = SECURITY_CAPABILITIES { AppContainerSid: sid.0, Capabilities: ptr::null_mut(), CapabilityCount: 0, Reserved: 0 };
    let (jobs, no_children) = ([job.0], PROCESS_CREATION_CHILD_PROCESS_RESTRICTED);
    let mut attributes = Attributes::new(4)?;
    attributes.set(PROC_THREAD_ATTRIBUTE_SECURITY_CAPABILITIES, &identity)?;
    attributes.set(PROC_THREAD_ATTRIBUTE_JOB_LIST, &jobs)?;
    attributes.set(PROC_THREAD_ATTRIBUTE_CHILD_PROCESS_POLICY, &no_children)?;
    let inherits = !given.is_empty() as i32;      // with no list it would get all that this process could give
    if !given.is_empty() { attributes.set(PROC_THREAD_ATTRIBUTE_HANDLE_LIST, given.as_slice())? }
    let mut about: STARTUPINFOEXW = unsafe { mem::zeroed() };
    about.StartupInfo.cb = size_of::<STARTUPINFOEXW>() as u32;
    about.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
    [about.StartupInfo.hStdInput, about.StartupInfo.hStdOutput, about.StartupInfo.hStdError] = standard;
    about.lpAttributeList = attributes.list();
    let (name, mut line, variables) = (wide(program), command_line(&words), environment(&r.keep));
    // no console: that would be another process
    let flags = EXTENDED_STARTUPINFO_PRESENT | CREATE_UNICODE_ENVIRONMENT | DETACHED_PROCESS;
    let mut made: PROCESS_INFORMATION = unsafe { mem::zeroed() };
    let ok = unsafe { CreateProcessW(name.as_ptr(), line.as_mut_ptr(), ptr::null(), ptr::null(), inherits, flags, variables.as_ptr() as _, ptr::null(),
                                     &about.StartupInfo, &mut made) };
    if ok == 0 { return Err(failed(&format!("{program:?}"))) }
    let (process, _thread) = (Handle(made.hProcess), Handle(made.hThread));
    // the pipes end when the program does, and not when this process does
    for h in given { unsafe { CloseHandle(h) }; }
    let mut code = 0;
    if unsafe { WaitForSingleObject(process.0, INFINITE) } == WAIT_FAILED || unsafe { GetExitCodeProcess(process.0, &mut code) } == 0 { return Err(failed("the program's end")) }
    Ok(match (code as i32, met_its_limit(&port)) {
        (0, _) => 0,
        (_, true) => OUT_OF_MEMORY,
        (OUT_OF_MEMORY, false) => 1,      // the program says so, and it is not true
        (code, false) => code,
    })
}

pub fn start(r: &Request) -> Result<i32, String> {
    let sid = make_container(&r.container)?;
    alone(|| {
        for p in &r.read { change_access(p, &sid, Some(READ))? }
        for p in &r.write { change_access(p, &sid, Some(WRITE))? }
        if stands_in(&r.program[0]) { change_access(&own_path()?, &sid, Some(READ))? }
        Ok::<(), String>(())
    })??;
    run(r, &sid)
}

pub fn release(r: &Request) -> Result<(), String> {
    let sid = container_sid(&r.container)?;
    // one that is gone needs nothing taken back
    alone(|| for p in r.read.iter().chain(&r.write).chain(&own_path()) { let _ = change_access(p, &sid, None); })?;
    remove_container(&r.container);
    Ok(())
}

pub fn check() -> Result<(), String> {
    let name = OsString::from(format!("rally.sandbox.check.{}", std::process::id()));
    let made = make_container(&name);
    remove_container(&name);
    made.and_then(|_| make_job(None)).map(|_| ())
}

#[cfg(test)]
mod tests {
    use super::*;
    fn line(words: &[&str]) -> String { String::from_utf16(&command_line(&words.iter().map(OsString::from).collect::<Vec<_>>())).unwrap() }

    #[test]
    fn what_a_program_files_folder_gives_every_package_is_seen() {
        let (list, _whole) = access_list(&wide(&std::env::var_os("ProgramFiles").unwrap())).unwrap();
        assert!(open_to_packages(list, true));
        let folder = std::env::temp_dir().join(format!("rally-sandbox-{}", std::process::id()));
        std::fs::create_dir_all(&folder).unwrap();
        let (list, _whole) = access_list(&wide(folder.as_os_str())).unwrap();
        assert!(!open_to_packages(list, true));
        std::fs::remove_dir(&folder).unwrap();
    }
    #[test]
    fn arguments_come_through_as_they_were() {
        assert_eq!(line(&["a b", "", r"c:\x\"]), "\"a b\" \"\" \"c:\\x\\\\\"\0");
        assert_eq!(line(&[r#"say "hi""#, r#"\" & calc"#]), "\"say \\\"hi\\\"\" \"\\\\\\\" & calc\"\0");
    }
}
