//! `cd` and `pwd`.
use std::os::unix::ffi::OsStrExt;
use std::os::unix::fs::MetadataExt;

use super::error;
use super::invalid_option;
use super::out_line;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io;
use crate::process;
use crate::shell::Shell;
use crate::shell::Unwind;

/// Returns true if two paths refer to the same directory.
pub fn is_same_dir(a: &[u8], b: &[u8]) -> bool {
    let Ok(a) = std::fs::metadata(std::ffi::OsStr::from_bytes(a)) else {
        return false;
    };

    let Ok(b) = std::fs::metadata(std::ffi::OsStr::from_bytes(b)) else {
        return false;
    };

    a.dev() == b.dev() && a.ino() == b.ino()
}

/// Removes `.` and `..` components lexically.
fn canonicalize(path: &[u8]) -> Vec<u8> {
    let mut components: Vec<&[u8]> = Vec::new();
    for component in io::split(path, b'/') {
        match component {
            b"" | b"." => {}
            b".." => {
                components.pop();
            }
            _ => components.push(component),
        }
    }

    let mut result = Vec::new();
    for component in components {
        result.push(b'/');
        result.extend_from_slice(component);
    }

    if result.is_empty() {
        result.push(b'/');
    }

    result
}

fn getcwd() -> Option<Vec<u8>> {
    let cwd = std::env::current_dir().ok()?;
    Some(cwd.as_os_str().as_bytes().to_vec())
}

pub fn cd(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // Options.
    let mut physical = false;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'P') => physical = true,
            Opt::Minus(b'L') => physical = false,
            _ => return Ok(invalid_option(b"cd", opt)),
        }
    }

    // The target directory: an argument, `-` (OLDPWD), or HOME.
    let mut print_dir = false;
    let dir = match parser.operands().first() {
        Some(arg) if arg == b"-" => {
            print_dir = true;
            match shell.get_var("OLDPWD") {
                Some(dir) => dir.to_vec(),
                None => {
                    error(b"cd", "OLDPWD not set");
                    return Ok(1);
                }
            }
        }
        Some(arg) => arg.clone(),
        None => match shell.get_var("HOME") {
            Some(home) => home.to_vec(),
            None => {
                error(b"cd", "HOME not set");
                return Ok(1);
            }
        },
    };

    // Search CDPATH for a relative directory.
    let mut candidates = Vec::new();
    let relative = !(dir.starts_with(b"/") || dir.starts_with(b"./") || dir.starts_with(b"../"));
    if relative && dir != b"." && dir != b".." {
        if let Some(cdpath) = shell.get_var("CDPATH") {
            for prefix in io::split(cdpath, b':') {
                if prefix.is_empty() {
                    continue;
                }

                let mut candidate = prefix.to_vec();
                candidate.push(b'/');
                candidate.extend_from_slice(&dir);
                candidates.push((candidate, true));
            }
        }
    }

    candidates.push((dir.clone(), false));

    let old_pwd = shell.get_var("PWD").unwrap_or_default().to_vec();
    for (candidate, from_cdpath) in candidates {
        // Build the logical path.
        let logical = if candidate.starts_with(b"/") || old_pwd.is_empty() {
            canonicalize(&candidate)
        } else {
            let mut path = old_pwd.clone();
            path.push(b'/');
            path.extend_from_slice(&candidate);
            canonicalize(&path)
        };

        let target = if physical {
            candidate.clone()
        } else {
            logical.clone()
        };
        let ctarget = process::to_cstring(&target);
        if unsafe { libc::chdir(ctarget.as_ptr()) } != 0 {
            if !from_cdpath {
                let message = format!("{}: {}", super::lossy(&dir), io::strerror_last());
                error(b"cd", &message);
                return Ok(1);
            }

            continue;
        }

        let new_pwd = if physical {
            getcwd().unwrap_or(logical)
        } else {
            logical
        };
        let _ = shell.set_var("OLDPWD", old_pwd);
        let _ = shell.set_var("PWD", new_pwd.clone());
        if print_dir || from_cdpath {
            out_line(&[&new_pwd]);
        }

        return Ok(0);
    }

    Ok(1)
}

pub fn pwd(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let physical = argv.len() > 1 && argv[argv.len() - 1] == b"-P";

    // Use PWD if it's still correct.
    let mut dir = None;
    if !physical {
        if let Some(pwd) = shell.get_var("PWD") {
            if pwd.starts_with(b"/") && is_same_dir(pwd, b".") {
                dir = Some(pwd.to_vec());
            }
        }
    }

    if dir.is_none() {
        dir = getcwd();
    }

    let Some(dir) = dir else {
        error(b"pwd", &io::strerror_last());
        return Ok(1);
    };

    out_line(&[&dir]);
    Ok(0)
}
