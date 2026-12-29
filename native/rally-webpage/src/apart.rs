//! The processes of a page are this one's children on Linux. They don't get the pipes to Rally.
use std::fs::File;
use std::io::BufReader;
use std::os::fd::FromRawFd;
use std::sync::OnceLock;

static PIPES: OnceLock<(i32, i32)> = OnceLock::new();

/// Before there is a second thread
pub fn keep_pipes() {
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
fn pipes() -> (i32, i32) { *PIPES.get().expect("keep_pipes comes first") }
/// Taken once
pub fn input() -> BufReader<File> { BufReader::new(unsafe { File::from_raw_fd(pipes().0) }) }
pub fn output() -> std::mem::ManuallyDrop<File> { std::mem::ManuallyDrop::new(unsafe { File::from_raw_fd(pipes().1) }) }
