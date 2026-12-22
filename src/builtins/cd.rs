//! `cd` and `pwd`.
use std::env;
use std::ffi::OsStr;
use std::fs;
use std::os::unix::ffi::OsStrExt;
use std::os::unix::ffi::OsStringExt;
use std::os::unix::fs::MetadataExt;

use super::error;
use super::invalid_option;
use super::write_stdout_line;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io;
use crate::process;
use crate::shell::Shell;
use crate::shell::Unwind;

/// Returns true if two paths refer to the same directory.
pub fn is_same_dir(a: &[u8], b: &[u8]) -> bool {
    let Ok(a) = fs::metadata(OsStr::from_bytes(a)) else {
        return false;
    };

    let Ok(b) = fs::metadata(OsStr::from_bytes(b)) else {
        return false;
    };

    a.dev() == b.dev() && a.ino() == b.ino()
}

/// Removes `.` and `..` components lexically. When a `..` follows a
/// component, that component must refer to a directory (POSIX cd step 9).
/// Returns `None` if it does not.
fn canonicalize(path: &[u8]) -> Option<Vec<u8>> {
    let mut components: Vec<&[u8]> = Vec::new();
    for component in io::split(path, b'/') {
        match component {
            b"" | b"." => {}
            b".." => {
                // `..` at the root stays at the root.
                if components.is_empty() {
                    continue;
                }

                if !is_directory_component(&components) {
                    return None;
                }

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

    Some(result)
}

/// Returns true if the path made of `components` refers to a directory.
fn is_directory_component(components: &[&[u8]]) -> bool {
    let mut path = Vec::new();
    for component in components {
        path.push(b'/');
        path.extend_from_slice(component);
    }

    if path.is_empty() {
        return true;
    }

    let path = OsStr::from_bytes(&path);
    match fs::metadata(path) {
        Ok(meta) => meta.is_dir(),
        Err(_) => false,
    }
}

/// True if the absolute path contains a `.` or `..` component.
fn has_dot_component(path: &[u8]) -> bool {
    for component in io::split(path, b'/') {
        if component == b"." || component == b".." {
            return true;
        }
    }

    false
}

/// Builds an absolute logical path from a base directory and a candidate.
fn logical_path(base: &[u8], candidate: &[u8]) -> Option<Vec<u8>> {
    let mut path = Vec::new();
    if candidate.starts_with(b"/") {
        path.extend_from_slice(candidate);
    } else {
        path.extend_from_slice(base);
        if !path.ends_with(b"/") {
            path.push(b'/');
        }

        path.extend_from_slice(candidate);
    }

    canonicalize(&path)
}

fn getcwd() -> Option<Vec<u8>> {
    let cwd = env::current_dir().ok()?;
    Some(cwd.into_os_string().into_vec())
}

pub fn cd(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // Options.
    let mut physical = false;
    let mut check_pwd = false;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'P') => physical = true,
            Opt::Minus(b'L') => physical = false,
            Opt::Minus(b'e') => check_pwd = true,
            _ => return Ok(invalid_option("cd", opt)),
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
                    error("cd", "no previous directory (OLDPWD is not set)");
                    return Ok(1);
                }
            }
        }
        Some(arg) => arg.clone(),
        None => match shell.get_var("HOME") {
            Some(home) => home.to_vec(),
            None => {
                error("cd", "HOME is not set");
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
                // An empty entry is the current directory (not printed).
                if prefix.is_empty() {
                    candidates.push((dir.clone(), false));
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

    let old_pwd = match shell.get_var("PWD") {
        Some(value) => value.to_vec(),
        None => getcwd().unwrap_or_default(),
    };
    let base = if old_pwd.starts_with(b"/") {
        old_pwd.clone()
    } else {
        match getcwd() {
            Some(cwd) => cwd,
            None => b"/".to_vec(),
        }
    };

    for (candidate, from_cdpath) in candidates {
        // Build the logical path.
        let logical = if physical {
            candidate.clone()
        } else {
            match logical_path(&base, &candidate) {
                Some(path) => path,
                None => {
                    if from_cdpath {
                        continue;
                    }

                    error(
                        "cd",
                        format_args!("{}: not a directory", io::Utf8Lossy(&dir)),
                    );
                    return Ok(1);
                }
            }
        };

        let target = if physical {
            candidate.clone()
        } else {
            logical.clone()
        };
        let ctarget = process::to_cstring(&target);
        if unsafe { libc::chdir(ctarget.as_ptr()) } != 0 {
            if !from_cdpath {
                error(
                    "cd",
                    format_args!("{}: {}", io::Utf8Lossy(&dir), io::strerror_last()),
                );
                return Ok(1);
            }

            continue;
        }

        let new_pwd = if physical {
            getcwd()
        } else {
            Some(logical)
        };
        let status = if new_pwd.is_none() && check_pwd { 1 } else { 0 };
        let new_pwd = match new_pwd {
            Some(new_pwd) => new_pwd,
            None => candidate.clone(),
        };
        let _ = shell.set_var("OLDPWD", old_pwd);
        let _ = shell.set_var("PWD", new_pwd.clone());
        if print_dir || from_cdpath {
            let _ = write_stdout_line(&[&new_pwd]);
        }

        return Ok(status);
    }

    Ok(1)
}

pub fn pwd(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // The last of -L and -P wins.
    let mut physical = false;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'L') => physical = false,
            Opt::Minus(b'P') => physical = true,
            _ => return Ok(invalid_option("pwd", opt)),
        }
    }

    // Use PWD if it's still correct.
    let mut dir = None;
    if !physical {
        if let Some(pwd) = shell.get_var("PWD") {
            if pwd.starts_with(b"/") && !has_dot_component(pwd) && is_same_dir(pwd, b".") {
                dir = Some(pwd.to_vec());
            }
        }
    }

    if dir.is_none() {
        dir = getcwd();
    }

    let Some(dir) = dir else {
        error("pwd", io::strerror_last());
        return Ok(1);
    };

    if write_stdout_line(&[&dir]).is_err() {
        return Ok(1);
    }

    Ok(0)
}
