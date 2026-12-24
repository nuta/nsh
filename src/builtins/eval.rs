//! `eval`, `.` (and its alias `source`), and `exec`.
use std::ffi::OsStr;
use std::fs;
use std::mem;
use std::os::unix::ffi::OsStrExt;

use super::error;
use super::special_builtin_error;
use crate::io;
use crate::lexer::Lexer;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::signal;

pub fn eval(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let text = argv[1..].join(&b' ');
    shell.run_string(text)?;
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
        let is_file = match fs::metadata(OsStr::from_bytes(&candidate)) {
            Ok(meta) => meta.is_file(),
            Err(_) => false,
        };

        if is_file {
            return Some(candidate);
        }
    }

    None
}

/// `.` and `source` (a Bash alias, also in busybox ash and mksh).
pub fn dot(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // Errors name the builtin as invoked: `.` or `source`.
    let cmd = String::from_utf8_lossy(&argv[0]);

    // Utility Syntax Guideline 10: `--` ends options.
    let mut index = 1;
    if argv.len() > 1 && argv[1] == b"--" {
        index = 2;
    }

    let Some(name) = argv.get(index) else {
        return special_builtin_error(shell, &cmd, "missing file name");
    };

    let Some(path) = find_script(shell, name) else {
        error(&cmd, format_args!("{}: file not found", io::Utf8Lossy(name)));
        shell.status = 1;
        return Err(Unwind::Error);
    };

    let text = match fs::read(OsStr::from_bytes(&path)) {
        Ok(text) => text,
        Err(err) => {
            let errno = err.raw_os_error().unwrap_or(0);
            let message = io::strerror(errno);
            error(&cmd, format_args!("{}: {}", io::Utf8Lossy(&path), message));
            shell.status = 1;
            return Err(Unwind::Error);
        }
    };

    // Extra arguments replace the positional parameters temporarily.
    let mut saved_args = None;
    if argv.len() > index + 1 {
        saved_args = Some(mem::replace(
            &mut shell.args,
            argv[index + 1..].to_vec(),
        ));
    }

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

    // The new program must not inherit the shell's own signal actions.
    if shell.interactive_signals {
        signal::reset_interactive(&shell.traps);
    }

    shell.status = shell.exec_external(args);

    // It failed: exit the shell, but go back to the prompt if interactive.
    if shell.interactive_signals {
        signal::setup_interactive(&shell.traps, shell.opts.monitor);
        return Err(Unwind::Error);
    }

    Err(Unwind::Exit)
}
