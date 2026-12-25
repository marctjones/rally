//! rally_sandbox: starts one program that the system holds to the files it is given, with no network and no other process.
//! rally/platform/processes runs it (launch-sandboxed-worker); macOS has /usr/bin/sandbox-exec instead.
//!
//!   rally_sandbox --check                              0 when this system can hold a program, else 125 and why, on standard output
//!   rally_sandbox [option ...] -- PROGRAM ARG ...      PROGRAM is a complete path
//!   rally_sandbox --release [option ...]               Windows: takes back what a start with the same options gave
//!
//!   --read PATH     a file, or a folder with all in it, that the program may read, and run
//!   --write PATH    the same, that it may read and change, and not start
//!   --keep NAME     an environment variable that it gets; it gets no other. Its value is that of RALLY_KEEP_NAME here, since some, such as
//!                   LD_PRELOAD, would act on this program, which nothing holds yet
//!   --container ID  Windows: the name of its AppContainer, new for each start
//!   --memory BYTES  Windows: the most memory it may hold. Elsewhere whoever starts this has set a limit, which the program inherits
//!
//! In a container on Windows it is also started as `rally_sandbox --racket PROGRAM ARG ...`, in the place of Racket.exe (racket.rs).
//!
//! On Linux this process becomes the program. On Windows it stays, answers with the program's exit code, and the program ends when it does.
//! Whatever cannot be done ends it with 125 before the program has run: it never starts one unprotected.
use std::ffi::OsString;

#[cfg(target_os = "linux")]
mod linux;
#[cfg(target_os = "linux")]
use linux as system;
#[cfg(windows)]
mod windows;
#[cfg(windows)]
use windows as system;

mod racket;

const CANNOT: i32 = 125;

#[derive(Default, Debug, PartialEq)]
pub struct Request {
    read: Vec<OsString>,
    write: Vec<OsString>,
    keep: Vec<OsString>,
    container: OsString,
    memory: Option<usize>,
    program: Vec<OsString>,
}

fn kept(name: &OsString) -> Option<OsString> {
    let mut ours = OsString::from("RALLY_KEEP_");
    ours.push(name);
    std::env::var_os(ours)
}

#[derive(Debug, PartialEq)]
enum Task {
    Check,
    Start(Request),
    Release(Request),
}

fn parse(mut args: impl Iterator<Item = OsString>) -> Result<Task, String> {
    let (mut r, mut check, mut release) = (Request::default(), false, false);
    while let Some(a) = args.next() {
        let option = a.to_str().ok_or("an option that is not text")?;
        match option {
            "--" => {
                r.program = args.collect();
                break;
            }
            "--check" => check = true,
            "--release" => release = true,
            _ => {
                let value = args.next().ok_or_else(|| format!("{option} needs a value"))?;
                match option {
                    "--read" => r.read.push(value),
                    "--write" => r.write.push(value),
                    "--keep" => r.keep.push(value),
                    "--container" => r.container = value,
                    "--memory" => r.memory = Some(value.to_str().and_then(|v| v.parse().ok()).ok_or("--memory needs a number")?),
                    _ => return Err(format!("no option {option}")),
                }
            }
        }
    }
    match (check, release, r.program.is_empty()) {
        (true, false, true) => Ok(Task::Check),
        (false, true, true) => Ok(Task::Release(r)),
        (false, false, false) => Ok(Task::Start(r)),
        _ => Err("give one of --check, --release and a program after --".into()),
    }
}

fn main() {
    #[cfg(windows)]
    {
        let words: Vec<OsString> = std::env::args_os().skip(1).collect();
        if let [first, program, arguments @ ..] = words.as_slice() {
            if first == racket::OPTION { end(racket::run(program, arguments)) }
        }
    }
    let done = parse(std::env::args_os().skip(1)).and_then(|task| match task {
        Task::Check => system::check().map(|()| 0).inspect_err(|e| println!("{e}")),
        Task::Release(r) => system::release(&r).map(|()| 0),
        Task::Start(r) => system::start(&r),
    });
    end(done)
}
fn end(done: Result<i32, String>) -> ! {
    std::process::exit(done.unwrap_or_else(|e| {
        eprintln!("rally_sandbox: {e}");
        CANNOT
    }))
}

#[cfg(test)]
mod tests {
    use super::*;
    fn words(s: &str) -> impl Iterator<Item = OsString> + '_ { s.split(' ').map(OsString::from) }

    #[test]
    fn what_follows_the_dashes_is_the_programs() {
        let Ok(Task::Start(r)) = parse(words("--read /a --keep HOME -- /p --read --")) else { panic!() };
        assert_eq!((r.read, r.keep), (vec!["/a".into()], vec!["HOME".into()]));
        assert_eq!(r.program, ["/p", "--read", "--"].map(OsString::from));
    }
    #[test]
    fn a_request_that_is_not_understood_starts_nothing() {
        for bad in ["--reed /a -- /p", "--read", "--read /a", "--check -- /p", "--memory x -- /p", "--"] {
            assert!(parse(words(bad)).is_err(), "{bad}");
        }
    }
}
