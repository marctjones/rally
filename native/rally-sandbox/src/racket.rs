//! Racket's program in a container. Racket.exe, and each program that `raco exe` makes from it, is linked for one address, and Windows
//! starts no such program in an AppContainer (error 623). It is a small one: it starts Racket, which is a library, with what is
//! written in its own file. So rally_sandbox starts itself in the container, and does that in its place.
//!
//! What is written there is found as Racket's own tools find it (compiler/embed, setup/dirs), by the words before it. The rest is
//! racket/src/cs/c/main.c and racket/src/start/config.inc of Racket 9.3.
//!
//! Reading the file is here for every system, so that it is tested on each; starting it is for Windows.
#![cfg_attr(not(windows), allow(dead_code))]
use std::path::{Path, PathBuf};

/// What rally_sandbox is started with to do so.
pub const OPTION: &str = "--racket";

fn number<const N: usize>(file: &[u8], at: usize) -> Option<u64> {
    let bytes = file.get(at..at.checked_add(N)?)?;
    Some(bytes.iter().rev().fold(0, |n, b| n << 8 | *b as u64))
}
fn u16_at(file: &[u8], at: usize) -> Option<usize> { number::<2>(file, at).map(|n| n as usize) }
fn u32_at(file: &[u8], at: usize) -> Option<usize> { number::<4>(file, at).map(|n| n as usize) }

/// Where a program's header begins, after its signature.
fn header(file: &[u8]) -> Option<usize> {
    let at = u32_at(file, 60)?;
    (file.get(..2)? == b"MZ" && file.get(at..at.checked_add(4)?)? == b"PE\0\0").then_some(at + 4)
}

/// Whether the program can only be loaded at the address that it was linked for.
pub fn at_one_address(file: &[u8]) -> bool {
    const RELOCS_STRIPPED: usize = 1;
    header(file).and_then(|h| u16_at(file, h + 18)).is_some_and(|flags| flags & RELOCS_STRIPPED != 0)
}

/// Where the resource of type `id` begins in the file: its number 1, in the language 1033, as Racket's tools write each of theirs.
fn resource(file: &[u8], id: usize) -> Option<usize> {
    let header = header(file)?;
    let sections = header + 20 + u16_at(file, header + 16)?;
    let section = (0..u16_at(file, header + 2)?).map(|i| sections + 40 * i).find(|&s| file.get(s..s + 8) == Some(b".rsrc\0\0\0"))?;
    let (address, start) = (u32_at(file, section + 12)?, u32_at(file, section + 20)?);
    let below = |table: usize, id: usize| {
        let entries = table + 16 + 8 * u16_at(file, table + 12)?;
        let entry = (0..u16_at(file, table + 14)?).map(|i| entries + 8 * i).find(|&e| u32_at(file, e) == Some(id))?;
        Some(start + (u32_at(file, entry + 4)? & 0x7FFF_FFFF))
    };
    let data = below(below(below(start, id)?, 1)?, 1033)?;
    (u32_at(file, data)? + start).checked_sub(address)
}

/// What stands in the file after these words.
fn after(file: &[u8], words: &[u8]) -> Option<usize> { file.windows(words.len()).position(|w| w == words).map(|at| at + words.len()) }
fn until_zero(file: &[u8], at: usize) -> Option<&[u8]> { file.get(at..)?.split(|b| *b == 0).next() }

/// What a program that starts Racket says in its file.
#[derive(Debug, PartialEq)]
pub struct Starter {
    /// Racket's library, and the folder that it is in, from the program's.
    library: String,
    folder: String,
    /// Where the three parts of Racket begin in the library's resource, and the last one ends.
    parts: [usize; 4],
    /// Each ends with a zero, and the list with one more.
    collections: Vec<u8>,
    configuration: Vec<u8>,
    /// Arguments that come before those it is given. launches: the first is the program that it stands for.
    arguments: Vec<Vec<u8>>,
    launches: bool,
}

/// None for a program that is no such one, or that has its libraries in itself (raco exe --embed-dlls).
pub fn read(file: &[u8]) -> Option<Starter> {
    let kind = after(file, b"bINARy tYPe:")?;
    if file.get(kind + 2)? != &b's' || resource(file, 258).is_some() { return None }     // s: Racket CS
    let library = until_zero(file, after(file, b"libracketcs")? - b"libracketcs".len())?;
    let wide: Vec<u8> = "dLl dIRECTORy:".encode_utf16().flat_map(u16::to_le_bytes).collect();
    let folder: Vec<u16> = file[after(file, &wide)?..].chunks_exact(2).map(|c| u16::from_le_bytes([c[0], c[1]])).take_while(|c| *c != 0).collect();
    let parts = after(file, b"BooT FilE OffsetS:")?;
    let parts = [u32_at(file, parts)?, u32_at(file, parts + 4)?, u32_at(file, parts + 8)?, u32_at(file, parts + 12)?];
    if !parts.is_sorted() { return None }
    let collections = after(file, b"coLLECTs dIRECTORy:")?;
    let list = file[collections..].windows(2).position(|w| w == [0, 0])? + 2;
    let configuration = until_zero(file, after(file, b"coNFIg dIRECTORy:")?)?;
    // the first 12 bytes of "[Replace me for EXE hack" say where the arguments are, when there are any
    let place = after(file, b"for EXE hack")? - 24;
    let (arguments, launches) = match file.get(place)? {
        b'[' => (Vec::new(), false),
        &mark @ (b'?' | b'*') => {
            let start = resource(file, 257)? + u32_at(file, place + 4)?;
            (strings(file.get(start..start + u32_at(file, place + 8)?)?)?, mark == b'*')
        }
        _ => return None,
    };
    if folder.first() == Some(&(b'<' as u16)) || launches && arguments.is_empty() { return None }
    Some(Starter {
        library: String::from_utf8(library.to_vec()).ok()?,
        folder: String::from_utf16(&folder).ok()?,
        parts,
        collections: file[collections..collections + list].to_vec(),
        configuration: [configuration, &[0]].concat(),
        arguments,
        launches,
    })
}
/// Each has its length before it, and the last one has the length 0.
fn strings(mut bytes: &[u8]) -> Option<Vec<Vec<u8>>> {
    let mut all = Vec::new();
    loop {
        match u32_at(bytes, 0)? {
            0 => return Some(all),
            n => {
                all.push(bytes.get(4..4 + n)?.to_vec());
                bytes = &bytes[4 + n..];
            }
        }
    }
}

/// The library's path, for the program at this path. An absolute folder takes the place of the program's.
fn library_path(program: &Path, s: &Starter) -> PathBuf { program.parent().unwrap_or(program).join(&s.folder).join(&s.library) }

/// Runs Racket as the program would, with these arguments. It ends the process itself.
#[cfg(windows)]
pub fn run(program: &std::ffi::OsStr, arguments: &[std::ffi::OsString]) -> Result<i32, String> {
    use std::ffi::{c_char, c_int, c_long, c_void, OsStr};
    use std::os::windows::ffi::OsStrExt;
    use std::ptr;
    use windows_sys::Win32::System::LibraryLoader::{GetProcAddress, LoadLibraryW};

    /// racket_boot_arguments_t of racketcsboot.h
    #[repr(C)]
    struct Boot {
        parts: [Part; 3],
        argc: c_int,
        argv: *const *const c_char,
        exec_file: *const c_char,
        run_file: *const c_char,
        collects_dir: *const c_char,
        config_dir: *const c_char,
        dll_dir: *const c_void,
        k_file: *const c_char,
        cs_compiled_subdir: c_int,
        segment_offset: c_long,
        dll_open: *const c_void,
        dll_find_object: *const c_void,
        dll_close: *const c_void,
        exit_after: c_int,
        is_gui: c_int,
        wm_is_gracket: c_int,
        gracket_guid: *const c_char,
    }
    #[repr(C)]
    struct Part { path: *const c_char, data: *const c_void, offset: c_long, length: c_long }

    let path = Path::new(program);
    let file = std::fs::read(path).map_err(|e| format!("{program:?}: {e}"))?;
    let s = read(&file).ok_or_else(|| format!("{program:?} runs at one address only, and Windows holds no such program; only for one that starts Racket, with its libraries beside it, is there a way"))?;
    let library = library_path(path, &s);
    let parts = resource(&std::fs::read(&library).map_err(|e| format!("{library:?}: {e}"))?, 259).ok_or_else(|| format!("{library:?} has no Racket in it"))?;
    let wide = |s: &OsStr| s.encode_wide().chain([0]).collect::<Vec<u16>>();
    let zero_ended = |mut bytes: Vec<u8>| { bytes.push(0); bytes };
    let text = |s: &OsStr| zero_ended(s.to_string_lossy().into_owned().into_bytes());

    let own = text(program);
    let mut built_in = s.arguments.iter().cloned();
    let launched = if s.launches { built_in.next() } else { None };
    let launched = launched.map(|name| text(path.parent().unwrap_or(path).join(String::from_utf8_lossy(&name).as_ref()).as_os_str()));
    let all: Vec<Vec<u8>> = built_in.map(zero_ended).chain(arguments.iter().map(|a| text(a))).collect();
    let argv: Vec<*const c_char> = all.iter().map(|a| a.as_ptr() as _).chain([ptr::null()]).collect();
    let (library_text, folder) = (text(library.as_os_str()), wide(library.parent().unwrap_or(path).as_os_str()));
    let part = |i: usize| Part { path: library_text.as_ptr() as _, data: ptr::null(), offset: (parts + s.parts[i]) as c_long, length: (s.parts[i + 1] - s.parts[i]) as c_long };
    let boot = Boot {
        parts: [part(0), part(1), part(2)],
        argc: all.len() as c_int,
        argv: argv.as_ptr(),
        exec_file: launched.as_ref().unwrap_or(&own).as_ptr() as _,
        run_file: own.as_ptr() as _,
        collects_dir: s.collections.as_ptr() as _,
        config_dir: s.configuration.as_ptr() as _,
        dll_dir: folder.as_ptr() as _,
        k_file: own.as_ptr() as _,
        cs_compiled_subdir: 0,
        segment_offset: resource(&file, 257).unwrap_or(0) as c_long,
        dll_open: ptr::null(),
        dll_find_object: ptr::null(),
        dll_close: ptr::null(),
        exit_after: 1,
        is_gui: 0,
        wm_is_gracket: 0,
        gracket_guid: c"".as_ptr(),
    };
    // SAFETY: the library is the one that the program loads, and boot is as its header has it; what it points to lives until Racket ends the process
    unsafe {
        let loaded = LoadLibraryW(wide(library.as_os_str()).as_ptr());
        if loaded.is_null() { return Err(format!("{library:?}: {}", std::io::Error::last_os_error())) }
        let start = GetProcAddress(loaded, c"racket_boot".as_ptr() as _).ok_or_else(|| format!("{library:?} has no racket_boot"))?;
        let start: extern "C" fn(*const Boot) = std::mem::transmute(start);
        start(&boot);
    }
    Ok(0)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A program's file with one section, the resources: (id, bytes) each; and then `rest`.
    fn program(flags: u16, resources: &[(u32, &[u8])], rest: &[&[u8]]) -> Vec<u8> {
        const START: usize = 0x200;
        const ADDRESS: u32 = 0x5000;
        let mut file = vec![0; START];
        let put = |file: &mut Vec<u8>, at: usize, bytes: &[u8]| {
            if file.len() < at + bytes.len() { file.resize(at + bytes.len(), 0) }
            file[at..at + bytes.len()].copy_from_slice(bytes);
        };
        put(&mut file, 0, b"MZ");
        put(&mut file, 60, &0x80u32.to_le_bytes());
        put(&mut file, 0x80, b"PE\0\0");
        put(&mut file, 0x84 + 2, &1u16.to_le_bytes());
        put(&mut file, 0x84 + 18, &flags.to_le_bytes());
        put(&mut file, 0x84 + 20, b".rsrc\0\0\0");
        put(&mut file, 0x84 + 20 + 12, &ADDRESS.to_le_bytes());
        put(&mut file, 0x84 + 20 + 20, &(START as u32).to_le_bytes());
        // three tables, one below the other, and what the last says of the data
        put(&mut file, START + 14, &(resources.len() as u16).to_le_bytes());
        for (i, (id, bytes)) in resources.iter().enumerate() {
            let at = 0x100 * (i + 1);
            let mut entry = |table: usize, slot: usize, id: u32, to: usize| {
                put(&mut file, START + table + 16 + 8 * slot, &id.to_le_bytes());
                put(&mut file, START + table + 20 + 8 * slot, &(to as u32 | 0x8000_0000).to_le_bytes());
            };
            entry(0, i, *id, at);
            entry(at, 0, 1, at + 0x20);
            entry(at + 0x20, 0, 1033, at + 0x40);
            put(&mut file, START + at + 14, &1u16.to_le_bytes());
            put(&mut file, START + at + 0x20 + 14, &1u16.to_le_bytes());
            put(&mut file, START + at + 0x40, &(ADDRESS + at as u32 + 0x60).to_le_bytes());
            put(&mut file, START + at + 0x60, bytes);
        }
        rest.iter().for_each(|r| file.extend_from_slice(r));
        file
    }
    fn starter(arguments: &[u8], resources: &[(u32, &[u8])]) -> Vec<u8> {
        let folder: Vec<u8> = "dLl dIRECTORy:lib\0***".encode_utf16().flat_map(u16::to_le_bytes).collect();
        let place = [arguments, &b"[Replace me for EXE hack     ]\0"[arguments.len()..]].concat();
        program(0x227, resources, &[b"libracketcs_abc.dll\0\0", b"BooT FilE OffsetS:\0\0\0\0\x05\0\0\0\x07\0\0\0\x09\0\0\0", &folder,
                                    b"coNFIg dIRECTORy:etc\0**", b"coLLECTs dIRECTORy:collects\0more\0\0***", b"bINARy tYPe:zis\0", &place])
    }

    #[test]
    fn what_racket_says_in_its_program_is_found() {
        let s = read(&starter(b"", &[])).unwrap();
        assert_eq!((s.library.as_str(), s.folder.as_str(), s.parts), ("libracketcs_abc.dll", "lib", [0, 5, 7, 9]));
        assert_eq!((s.collections, s.configuration), (b"collects\0more\0\0".to_vec(), b"etc\0".to_vec()));
        assert_eq!((s.arguments, s.launches), (vec![], false));
    }
    #[test]
    fn a_program_that_raco_made_has_arguments_of_its_own() {
        let own = b"code\x02\0\0\0-k\x01\0\0\x000\0\0\0\0";
        let place = |mark: &[u8]| [mark, b"...", &4u32.to_le_bytes(), &15u32.to_le_bytes()].concat();
        let s = read(&starter(&place(b"?"), &[(3, b"icon"), (257, own)])).unwrap();
        assert_eq!((s.arguments, s.launches), (vec![b"-k".to_vec(), b"0".to_vec()], false));
        assert!(read(&starter(&place(b"*"), &[(257, own)])).unwrap().launches);
        assert_eq!(read(&starter(&place(b"?"), &[])), None, "they are not there");
        assert_eq!(read(&starter(b"", &[(258, b"libraries")])), None, "its libraries are in it");
    }
    #[test]
    fn a_file_that_is_cut_short_or_is_no_program_is_none() {
        let whole = starter(b"", &[(257, b"\0\0\0\0")]);
        for n in 0..whole.len() { let _ = (read(&whole[..n]), at_one_address(&whole[..n]), resource(&whole[..n], 257)); }
        assert_eq!(read(b"#!/bin/sh"), None);
    }
    #[test]
    fn only_a_program_without_relocations_is_at_one_address() {
        assert!(at_one_address(&program(0x227, &[], &[])));
        assert!(!at_one_address(&program(0x22, &[], &[])));
        assert!(!at_one_address(b"MZ"));
    }
}
