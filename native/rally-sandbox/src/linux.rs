//! Linux: Landlock holds the files and seccomp the system calls that Landlock does not. Both bind this process for good, and exec keeps them.
//!
//! Landlock from its third version (Linux 6.2) is needed: before it, a program could cut off any file it may write to by its
//! permissions. seccomp refuses what reaches around the files: sockets of every kind (so no network, no door, no desktop
//! bus, no X server), io_uring, other processes, keys, shared memory, memory that is a file, and changing the permissions, times and
//! attributes of files. The program may become another one that it can run (exec), held as it was; there is never a second process.
use super::Request;
use std::ffi::{CString, OsStr, OsString};
use std::io::Error;
use std::os::unix::ffi::OsStrExt;
use std::ptr;

// ---- Landlock (linux/landlock.h) ----
const EXECUTE: u64 = 1 << 0;
const WRITE_FILE: u64 = 1 << 1;
const READ_FILE: u64 = 1 << 2;
const READ_DIR: u64 = 1 << 3;
const REMOVE_DIR: u64 = 1 << 4;
const REMOVE_FILE: u64 = 1 << 5;
const MAKE_DIR: u64 = 1 << 7;
const MAKE_REG: u64 = 1 << 8;
const REFER: u64 = 1 << 13;
const TRUNCATE: u64 = 1 << 14;
const READ: u64 = EXECUTE | READ_FILE | READ_DIR;
/// Not to start what it wrote as a program (it can still load it as a library), and to make no links, sockets or devices: a link would lead whoever reads the folder afterwards elsewhere.
const WRITE: u64 = READ_FILE | READ_DIR | WRITE_FILE | REMOVE_DIR | REMOVE_FILE | MAKE_DIR | MAKE_REG | REFER | TRUNCATE;
/// Those of a file; the others are a folder's only.
const OF_A_FILE: u64 = EXECUTE | READ_FILE | WRITE_FILE | TRUNCATE;
const LEAST_VERSION: i64 = 3;

#[repr(C)]
struct Ruleset { files: u64, network: u64, scoped: u64 }
#[repr(C, packed)]
struct Beneath { allowed: u64, parent: i32 }

/// What every program needs to start, and has nothing of the person's. Those that this system lacks are passed over.
const SYSTEM: &[&str] = &["/usr", "/lib", "/lib64", "/lib32", "/bin", "/sbin", "/nix/store", "/gnu/store", "/etc/ld.so.cache", "/etc/localtime", "/etc/fonts",
                          "/dev/zero", "/dev/random", "/dev/urandom"];

fn failed(what: &str) -> String { format!("{what}: {}", Error::last_os_error()) }
fn c_string(s: &OsStr) -> Result<CString, String> { CString::new(s.as_bytes()).map_err(|_| format!("a zero in {s:?}")) }

fn landlock_version() -> Result<i64, String> {
    const VERSION: u32 = 1;
    let v = unsafe { libc::syscall(libc::SYS_landlock_create_ruleset, ptr::null::<Ruleset>(), 0usize, VERSION) };
    match v {
        v if v >= LEAST_VERSION => Ok(v),
        v if v > 0 => Err(format!("this Linux has version {v} of Landlock, and version {LEAST_VERSION} is needed (Linux 6.2)")),
        _ => Err("this Linux has no Landlock, or it is turned off (Linux 6.2 or later has what is needed)".into()),
    }
}

/// A file or folder, and what may be done under it. absent_ok: whether one that is not there is passed over.
fn allow(ruleset: i32, path: &OsStr, rights: u64, absent_ok: bool) -> Result<(), String> {
    let c = c_string(path)?;
    let fd = unsafe { libc::open(c.as_ptr(), libc::O_PATH | libc::O_CLOEXEC) };
    if fd < 0 {
        return if absent_ok { Ok(()) } else { Err(failed(&format!("{path:?}"))) };
    }
    let mut about: libc::stat = unsafe { std::mem::zeroed() };
    if unsafe { libc::fstat(fd, &mut about) } != 0 { return Err(failed("fstat")) }
    let folder = about.st_mode & libc::S_IFMT == libc::S_IFDIR;
    let rule = Beneath { allowed: if folder { rights } else { rights & OF_A_FILE }, parent: fd };
    const PATH_BENEATH: i32 = 1;
    let r = unsafe { libc::syscall(libc::SYS_landlock_add_rule, ruleset, PATH_BENEATH, &rule as *const Beneath, 0u32) };
    let result = if r == 0 { Ok(()) } else { Err(failed(&format!("Landlock on {path:?}"))) };
    unsafe { libc::close(fd) };
    result
}

fn hold_files(r: &Request) -> Result<(), String> {
    let version = landlock_version()?;
    // every right that this version knows is held, and a rule gives some back: up to 15 for files, the network's two, the scopes' two
    let attributes = Ruleset {
        files: if version >= 5 { (1 << 16) - 1 } else { (1 << 15) - 1 },
        network: if version >= 4 { 3 } else { 0 },
        scoped: if version >= 6 { 3 } else { 0 },
    };
    // an older kernel takes the longer structure as long as the part it does not know is 0
    let ruleset = unsafe { libc::syscall(libc::SYS_landlock_create_ruleset, &attributes as *const Ruleset, size_of::<Ruleset>(), 0u32) } as i32;
    if ruleset < 0 { return Err(failed("Landlock's ruleset")) }
    for p in SYSTEM { allow(ruleset, OsStr::new(p), READ, true)? }
    allow(ruleset, OsStr::new("/dev/null"), READ_FILE | WRITE_FILE, true)?;
    if let Some(program) = r.program.first() { allow(ruleset, program, EXECUTE | READ_FILE, false)? }
    for p in &r.read { allow(ruleset, p, READ, false)? }
    for p in &r.write { allow(ruleset, p, WRITE, false)? }
    if unsafe { libc::syscall(libc::SYS_landlock_restrict_self, ruleset, 0u32) } != 0 { return Err(failed("Landlock")) }
    unsafe { libc::close(ruleset) };
    Ok(())
}

// ---- seccomp ----
/// Refused with "not permitted", whatever the arguments.
fn refused() -> Vec<i64> {
    #[allow(unused_mut)]
    let mut calls = vec![
        // the network, and every program that listens on a socket: the door, the desktop's bus, the X server
        libc::SYS_socket, libc::SYS_socketpair, libc::SYS_connect, libc::SYS_bind, libc::SYS_listen, libc::SYS_accept, libc::SYS_accept4,
        // other processes
        libc::SYS_ptrace, libc::SYS_process_vm_readv, libc::SYS_process_vm_writev, libc::SYS_process_madvise, libc::SYS_process_mrelease, libc::SYS_kcmp,
        libc::SYS_pidfd_getfd, libc::SYS_pidfd_send_signal, libc::SYS_tkill, libc::SYS_setpriority, libc::SYS_ioprio_set, libc::SYS_sched_setaffinity,
        libc::SYS_sched_setscheduler, libc::SYS_sched_setparam, libc::SYS_sched_setattr, libc::SYS_migrate_pages, libc::SYS_move_pages,
        // its group: Racket hears of the end of processes in its own
        libc::SYS_setsid, libc::SYS_setpgid,
        // what programs of one person share: keys, System V's and POSIX's shared memory and queues
        libc::SYS_add_key, libc::SYS_request_key, libc::SYS_keyctl, libc::SYS_shmget, libc::SYS_shmat, libc::SYS_shmctl, libc::SYS_semget, libc::SYS_semctl,
        libc::SYS_semop, libc::SYS_semtimedop, libc::SYS_msgget, libc::SYS_msgsnd, libc::SYS_msgrcv, libc::SYS_msgctl, libc::SYS_mq_open, libc::SYS_mq_unlink,
        // what Landlock does not hold of files: permissions, owners, times, attributes, watching, handles in place of names
        libc::SYS_fchmod, libc::SYS_fchmodat, libc::SYS_fchmodat2, libc::SYS_fchown, libc::SYS_fchownat, libc::SYS_utimensat,
        libc::SYS_setxattr, libc::SYS_lsetxattr, libc::SYS_fsetxattr, libc::SYS_removexattr, libc::SYS_lremovexattr, libc::SYS_fremovexattr,
        SETXATTRAT, REMOVEXATTRAT, FILE_SETATTR, libc::SYS_inotify_init1, libc::SYS_inotify_add_watch, libc::SYS_fanotify_init,
        // those that programs keep with files that were not given, such as where one was loaded from
        libc::SYS_getxattr, libc::SYS_lgetxattr, libc::SYS_listxattr, libc::SYS_llistxattr, GETXATTRAT, LISTXATTRAT,
        libc::SYS_name_to_handle_at, libc::SYS_open_by_handle_at,
        // namespaces and mounts
        libc::SYS_unshare, libc::SYS_setns, libc::SYS_mount, libc::SYS_umount2, libc::SYS_pivot_root, libc::SYS_chroot, libc::SYS_move_mount,
        libc::SYS_open_tree, OPEN_TREE_ATTR, libc::SYS_fsopen, libc::SYS_fsconfig, libc::SYS_fsmount, libc::SYS_fspick, libc::SYS_mount_setattr,
        // parts of the kernel that no worker needs, and that have had faults
        libc::SYS_bpf, libc::SYS_perf_event_open, libc::SYS_userfaultfd, libc::SYS_kexec_load, libc::SYS_init_module, libc::SYS_finit_module,
        libc::SYS_delete_module, libc::SYS_reboot, libc::SYS_swapon, libc::SYS_swapoff, libc::SYS_acct, libc::SYS_quotactl, libc::SYS_quotactl_fd, libc::SYS_syslog,
    ];
    #[cfg(target_arch = "x86_64")]
    calls.extend([libc::SYS_fork, libc::SYS_vfork, libc::SYS_chmod, libc::SYS_chown, libc::SYS_lchown, libc::SYS_utime, libc::SYS_utimes, libc::SYS_futimesat,
                  libc::SYS_inotify_init, libc::SYS_modify_ldt, libc::SYS_iopl, libc::SYS_ioperm]);
    calls
}
/// Said not to be there, so that a program takes the older way: clone3's flags are in memory, where a filter cannot see them, and
/// io_uring does its work past the filter. openat2 has a new file's permissions in memory. A memory file is not counted by a limit on
/// the address space. pidfd_open leads to what the kernel says of other processes.
const ABSENT: &[i64] = &[libc::SYS_openat2, libc::SYS_memfd_create, libc::SYS_memfd_secret, libc::SYS_pidfd_open, libc::SYS_clone3, libc::SYS_io_uring_setup, libc::SYS_io_uring_enter, libc::SYS_io_uring_register];
const SETXATTRAT: i64 = 463;
const GETXATTRAT: i64 = 464;
const LISTXATTRAT: i64 = 465;
const REMOVEXATTRAT: i64 = 466;
const OPEN_TREE_ATTR: i64 = 467;
const FILE_SETATTR: i64 = 469;
/// The last call looked at for this list (Linux 6.17). A later one is said not to be there.
const LAST: i64 = FILE_SETATTR;

#[cfg(target_arch = "x86_64")]
const ARCHITECTURE: u32 = 0xC000_003E;
#[cfg(target_arch = "aarch64")]
const ARCHITECTURE: u32 = 0xC000_00B7;

const NUMBER: u32 = 0;
const KIND: u32 = 4;
/// Where an argument's low and high words are, on the little-endian processors this is for.
const fn low(argument: u32) -> u32 { 16 + 8 * argument }

fn step(code: u32, k: u32) -> libc::sock_filter { libc::sock_filter { code: code as u16, jt: 0, jf: 0, k } }
fn load(offset: u32) -> libc::sock_filter { step(libc::BPF_LD | libc::BPF_W | libc::BPF_ABS, offset) }
fn answer(k: u32) -> libc::sock_filter { step(libc::BPF_RET | libc::BPF_K, k) }
/// Goes on when the test holds, and past the next `over` steps when not.
fn when(test: u32, k: u32, over: u8) -> libc::sock_filter { libc::sock_filter { code: (libc::BPF_JMP | test | libc::BPF_K) as u16, jt: 0, jf: over, k } }
/// The other way round.
fn unless(test: u32, k: u32, over: u8) -> libc::sock_filter { libc::sock_filter { code: (libc::BPF_JMP | test | libc::BPF_K) as u16, jt: over, jf: 0, k } }

/// The filter for the process `pid`. Each part has the call's number loaded when it starts, or has answered.
fn filter(pid: u32) -> Vec<libc::sock_filter> {
    let (yes, no) = (answer(libc::SECCOMP_RET_ALLOW), answer(libc::SECCOMP_RET_ERRNO | libc::EPERM as u32));
    let absent = answer(libc::SECCOMP_RET_ERRNO | libc::ENOSYS as u32);
    let (equal, any_bit) = (libc::BPF_JEQ, libc::BPF_JSET);
    // another architecture's calls have other numbers
    let mut f = vec![load(KIND), unless(equal, ARCHITECTURE, 1), answer(libc::SECCOMP_RET_KILL_PROCESS), load(NUMBER)];
    // later ones, and x32's, whose numbers start at 2^30
    f.extend([when(libc::BPF_JGT, LAST as u32, 1), absent]);
    for c in ABSENT { f.extend([when(equal, *c as u32, 1), absent]) }
    for c in refused() { f.extend([when(equal, c as u32, 1), no]) }
    // a thread, and no process: then the limits and an end hold for all there is of the program
    f.extend([when(equal, libc::SYS_clone as u32, 4), load(low(0)), when(any_bit, libc::CLONE_THREAD as u32, 1), yes, no]);
    // signals to itself only
    for c in [libc::SYS_kill, libc::SYS_tgkill, libc::SYS_rt_sigqueueinfo, libc::SYS_rt_tgsigqueueinfo] {
        f.extend([when(equal, c as u32, 4), load(low(0)), when(equal, pid, 1), yes, no]);
    }
    // its own limits only
    f.extend([when(equal, libc::SYS_prlimit64 as u32, 5), load(low(0)), unless(equal, 0, 1), when(equal, pid, 1), yes, no]);
    // to have the kernel signal another process
    let own = [libc::F_SETOWN as u32, F_SETSIG, F_SETOWN_EX];
    f.extend([when(equal, libc::SYS_fcntl as u32, 6), load(low(1)), unless(equal, own[0], 2), unless(equal, own[1], 1), when(equal, own[2], 1), no, yes]);
    // what a device or a file system does beside reading and writing: only what every program asks of a pipe or a terminal. The rest would type
    // into the terminal, take it, or change the attributes of a file that may only be read
    let known = IOCTLS.len() as u8;
    f.extend([when(equal, libc::SYS_ioctl as u32, known + 3), load(low(1))]);
    f.extend(IOCTLS.iter().zip(0..).map(|(k, i)| unless(equal, *k, known - i)));
    f.extend([answer(libc::SECCOMP_RET_ERRNO | libc::ENOTTY as u32), yes]);
    // a new file that runs as its owner, for whoever starts it
    #[cfg(target_arch = "x86_64")]
    for (call, mode) in [(libc::SYS_creat, 1), (libc::SYS_mknod, 1)] { f.extend([when(equal, call as u32, 4), load(low(mode)), when(any_bit, SET_ID, 1), no, yes]) }
    f.extend([when(equal, libc::SYS_mknodat as u32, 4), load(low(2)), when(any_bit, SET_ID, 1), no, yes]);
    let mut opens = vec![(libc::SYS_openat, 2)];
    #[cfg(target_arch = "x86_64")]
    opens.push((libc::SYS_open, 1));
    for (call, flags) in opens {
        // without these flags the mode is not given, and is whatever was there
        f.extend([when(equal, call as u32, 6), load(low(flags)), when(any_bit, MAKES, 3), load(low(flags + 1)), when(any_bit, SET_ID, 1), no, yes]);
    }
    f.push(yes);
    f
}
const F_SETSIG: u32 = 10;
const F_SETOWN_EX: u32 = 15;
/// TCGETS, TCSETS, TCSETSW, TCSETSF, TCGETS2, TIOCGPGRP, TIOCGWINSZ, FIONREAD, FIONBIO, FIONCLEX and FIOCLEX
const IOCTLS: &[u32] = &[0x5401, 0x5402, 0x5403, 0x5404, 0x802C_542A, 0x540F, 0x5413, 0x541B, 0x5421, 0x5450, 0x5451];
const SET_ID: u32 = 0o6000;
/// O_CREAT, and what is O_TMPFILE's own
const MAKES: u32 = 0o100 | 0o20_000_000;

fn hold_calls() -> Result<(), String> {
    let mut f = filter(std::process::id());
    let program = libc::sock_fprog { len: f.len() as u16, filter: f.as_mut_ptr() };
    if unsafe { libc::syscall(libc::SYS_seccomp, libc::SECCOMP_SET_MODE_FILTER, 0u32, &program as *const libc::sock_fprog) } != 0 { return Err(failed("seccomp")) }
    Ok(())
}

/// Root's rights, for a program that runs as root. With no new privileges, exec does not bring them back.
fn drop_rights() -> Result<(), String> {
    const VERSION_3: u32 = 0x2008_0522;
    let (header, none) = ([VERSION_3, 0], [0u32; 6]);
    if unsafe { libc::syscall(libc::SYS_capset, header.as_ptr(), none.as_ptr()) } != 0 { return Err(failed("root's rights")) }
    Ok(())
}

/// Holds this process, and sees that it is held.
fn hold(r: &Request) -> Result<(), String> {
    let none = libc::rlimit { rlim_cur: 0, rlim_max: 0 };
    unsafe {
        // no file of its memory when it crashes
        libc::setrlimit(libc::RLIMIT_CORE, &none);
        if libc::prctl(libc::PR_SET_NO_NEW_PRIVS, 1, 0, 0, 0) != 0 { return Err(failed("no-new-privileges")) }
    }
    hold_files(r)?;
    drop_rights()?;
    hold_calls()?;
    let root = unsafe { libc::open(c"/".as_ptr(), libc::O_RDONLY | libc::O_DIRECTORY | libc::O_CLOEXEC) };
    if root >= 0 || Error::last_os_error().raw_os_error() != Some(libc::EACCES) { return Err("the files are not held".into()) }
    if unsafe { libc::socket(libc::AF_INET, libc::SOCK_STREAM, 0) } >= 0 { return Err("the network is not held".into()) }
    Ok(())
}

pub fn check() -> Result<(), String> { hold(&Request::default()) }
pub fn release(_: &Request) -> Result<(), String> { Ok(()) }

pub fn start(r: &Request) -> Result<i32, String> {
    let c_strings = |v: &[OsString]| v.iter().map(|s| c_string(s)).collect::<Result<Vec<_>, _>>();
    let pointers = |v: &[CString]| v.iter().map(|s| s.as_ptr()).chain([ptr::null()]).collect::<Vec<_>>();
    let program = c_strings(&r.program)?;
    let kept: Vec<OsString> = r.keep.iter().filter_map(|name| {
        let mut entry = name.clone();
        entry.push("=");
        entry.push(super::kept(name)?);
        Some(entry)
    }).collect();
    let kept = c_strings(&kept)?;
    hold(r)?;
    if unsafe { libc::syscall(libc::SYS_close_range, 3u32, u32::MAX, 0u32) } != 0 { return Err(failed("close_range")) }
    unsafe { libc::execve(program[0].as_ptr(), pointers(&program).as_ptr(), pointers(&kept).as_ptr()) };
    Err(failed(&format!("{:?}", r.program[0])))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// What the filter answers, by running its steps here.
    fn run(f: &[libc::sock_filter], number: u32, arguments: [u64; 6], kind: u32) -> u32 {
        let mut data = [0u8; 64];
        data[0..4].copy_from_slice(&number.to_le_bytes());
        data[4..8].copy_from_slice(&kind.to_le_bytes());
        for (i, a) in arguments.iter().enumerate() { data[16 + 8 * i..24 + 8 * i].copy_from_slice(&a.to_le_bytes()) }
        let (mut at, mut loaded) = (0, 0u32);
        loop {
            let s = &f[at];
            let code = s.code as u32;
            at += 1;
            match code & 7 {
                libc::BPF_LD => loaded = u32::from_le_bytes(data[s.k as usize..s.k as usize + 4].try_into().unwrap()),
                libc::BPF_RET => return s.k,
                _ => {
                    let holds = match code & 0xf0 { libc::BPF_JEQ => loaded == s.k, libc::BPF_JGT => loaded > s.k, libc::BPF_JSET => loaded & s.k != 0, _ => panic!() };
                    at += (if holds { s.jt } else { s.jf }) as usize;
                }
            }
        }
    }
    const NO: u32 = libc::SECCOMP_RET_ERRNO | libc::EPERM as u32;
    const GONE: u32 = libc::SECCOMP_RET_ERRNO | libc::ENOSYS as u32;
    const NOT_A_TERMINAL: u32 = libc::SECCOMP_RET_ERRNO | libc::ENOTTY as u32;
    const YES: u32 = libc::SECCOMP_RET_ALLOW;
    fn say(call: i64, arguments: &[u64]) -> u32 {
        let mut all = [0; 6];
        all[..arguments.len()].copy_from_slice(arguments);
        run(&filter(42), call as u32, all, ARCHITECTURE)
    }

    #[test]
    fn calls_by_their_number() {
        assert_eq!(run(&filter(42), libc::SYS_read as u32, [0; 6], ARCHITECTURE ^ 1), libc::SECCOMP_RET_KILL_PROCESS);
        for c in refused() { assert_eq!(say(c, &[]), NO, "{c}") }
        for c in ABSENT { assert_eq!(say(*c, &[]), GONE) }
        for c in [LAST + 1, 1 << 30, (1 << 30) + libc::SYS_socket, 0xffff_ffff] { assert_eq!(say(c, &[]), GONE) }
        for c in [libc::SYS_read, libc::SYS_openat, libc::SYS_mmap, libc::SYS_execve, libc::SYS_futex, libc::SYS_exit_group] { assert_eq!(say(c, &[]), YES) }
    }
    #[test]
    fn calls_by_their_arguments() {
        let thread = libc::CLONE_THREAD as u64;
        for (call, arguments, answer) in [
            (libc::SYS_clone, &[thread | 0x100][..], YES), (libc::SYS_clone, &[17], NO), (libc::SYS_clone, &[libc::CLONE_NEWUSER as u64], NO),
            (libc::SYS_kill, &[42, 9], YES), (libc::SYS_kill, &[1, 9], NO), (libc::SYS_kill, &[u64::MAX, 9], NO), (libc::SYS_kill, &[0, 9], NO),
            (libc::SYS_tgkill, &[42, 43, 6], YES), (libc::SYS_tgkill, &[7, 7, 6], NO),
            (libc::SYS_prlimit64, &[0], YES), (libc::SYS_prlimit64, &[42], YES), (libc::SYS_prlimit64, &[41], NO),
            (libc::SYS_fcntl, &[1, 3], YES), (libc::SYS_fcntl, &[1, 8], NO), (libc::SYS_fcntl, &[1, 10], NO), (libc::SYS_fcntl, &[1, 15], NO),
            // the kernel looks at the low half of the word only
            (libc::SYS_ioctl, &[0, 0x5401], YES), (libc::SYS_ioctl, &[0, 0x5451], YES), (libc::SYS_ioctl, &[0, 0x5412], NOT_A_TERMINAL), (libc::SYS_ioctl, &[0, 0x1_0000_5412], NOT_A_TERMINAL),
            (libc::SYS_ioctl, &[0, 0x541C], NOT_A_TERMINAL), (libc::SYS_ioctl, &[0, 0x4008_6602], NOT_A_TERMINAL), (libc::SYS_ioctl, &[0, 0], NOT_A_TERMINAL),
            (libc::SYS_openat, &[0, 0, 0o101, 0o644], YES), (libc::SYS_openat, &[0, 0, 0o101, 0o4755], NO), (libc::SYS_openat, &[0, 0, 0o20_200_000, 0o2755], NO),
            (libc::SYS_openat, &[0, 0, 0, 0o4755], YES), (libc::SYS_mknodat, &[0, 0, 0o104_755], NO), (libc::SYS_mknodat, &[0, 0, 0o100_755], YES),
        ] {
            assert_eq!(say(call, arguments), answer, "{call} {arguments:?}");
        }
    }
    #[test]
    fn rights_over_a_file_are_those_a_file_can_have() { assert_eq!(WRITE & OF_A_FILE, READ_FILE | WRITE_FILE | TRUNCATE) }
}
