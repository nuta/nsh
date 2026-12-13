//! `eval`, `.`, and `exec`.
use std::os::unix::ffi::OsStrExt;

use super::error;
use super::lossy;
use super::special_builtin_error;
use crate::io;
use crate::lexer::Lexer;
use crate::shell::Shell;
use crate::shell::Unwind;

pub fn eval(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let text = argv[1..].join(&b' ');
    shell.status = 0;
    shell.run_string(&text)?;
    Ok(shell.status)
}

/// Finds a file for `.`: a path with a slash, or a readable file in PATH.
fn find_script(shell: &Shell, name: &[u8]) -> Option<Vec<u8>> {
    if name.contains(&b'/') {
        return Some(name.to_vec());
    }

    let path = shell.get_var("PATH").unwrap_or_default();
    for dir in io::split(path, b':') {
        let mut candidate = dir.to_vec();
        if candidate.is_empty() {
            candidate.push(b'.');
        }

        candidate.push(b'/');
        candidate.extend_from_slice(name);
        let is_file = match std::fs::metadata(std::ffi::OsStr::from_bytes(&candidate)) {
            Ok(meta) => meta.is_file(),
            Err(_) => false,
        };

        if is_file {
            return Some(candidate);
        }
    }

    None
}

pub fn dot(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let Some(name) = argv.get(1) else {
        return special_builtin_error(shell, b".", "filename argument required");
    };

    let Some(path) = find_script(shell, name) else {
        error(b".", &format!("{}: not found", lossy(name)));
        shell.status = 1;
        return Err(Unwind::Error);
    };

    let text = match std::fs::read(std::ffi::OsStr::from_bytes(&path)) {
        Ok(text) => text,
        Err(err) => {
            let errno = err.raw_os_error().unwrap_or(0);
            error(b".", &format!("{}: {}", lossy(&path), io::strerror(errno)));
            shell.status = 1;
            return Err(Unwind::Error);
        }
    };

    // Extra arguments replace the positional parameters temporarily.
    let mut saved_args = None;
    if argv.len() > 2 {
        saved_args = Some(std::mem::replace(&mut shell.args, argv[2..].to_vec()));
    }

    shell.status = 0;
    shell.dot_depth += 1;
    let interactive = shell.interactive;
    shell.interactive = false;
    let mut lexer = Lexer::from_bytes(text);
    let result = shell.run_source(&mut lexer);
    shell.interactive = interactive;
    shell.dot_depth -= 1;

    if let Some(args) = saved_args {
        shell.args = args;
    }

    match result {
        Ok(()) | Err(Unwind::Return) => Ok(shell.status),
        Err(unwind) => Err(unwind),
    }
}

pub fn exec(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // Without a command, redirections take effect in the current shell.
    if argv.len() == 1 {
        return Ok(0);
    }

    let mut args = &argv[1..];
    if args[0] == b"--" {
        args = &args[1..];
        if args.is_empty() {
            return Ok(0);
        }
    }

    shell.exec_external(args)
}
