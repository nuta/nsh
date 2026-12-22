//! `break`, `continue`, `return`, and `exit`.
use std::str;

use super::error_bytes;
use super::parse_count;
use crate::io::Utf8Lossy;
use crate::shell::Shell;
use crate::shell::Unwind;

/// Parses the optional loop count of `break` and `continue`.
fn loop_count(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<usize, i32> {
    // The count is capped by the number of enclosing loops.
    let Some(arg) = argv.get(1) else {
        return Ok(1.min(shell.loop_depth));
    };

    match parse_count(arg) {
        Some(n) if n > 0 => Ok(n.min(shell.loop_depth)),
        _ => {
            error_bytes(&argv[0], "loop count must be a positive number");
            Err(1)
        }
    }
}

pub fn do_break(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let n = match loop_count(shell, argv) {
        Ok(n) => n,
        Err(status) => return Ok(status),
    };

    // Outside a loop, it does nothing.
    if n == 0 {
        return Ok(0);
    }

    shell.status = 0;
    Err(Unwind::Break(n))
}

pub fn do_continue(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let n = match loop_count(shell, argv) {
        Ok(n) => n,
        Err(status) => return Ok(status),
    };

    if n == 0 {
        return Ok(0);
    }

    shell.status = 0;
    Err(Unwind::Continue(n))
}

/// Parses an exit status argument. Defaults to `$?`.
fn status_arg(shell: &Shell, argv: &[Vec<u8>]) -> Result<i32, ()> {
    let Some(arg) = argv.get(1) else {
        return Ok(shell.status);
    };

    let text = match str::from_utf8(arg) {
        Ok(text) => text,
        Err(_) => {
            error_bytes(
                &argv[0],
                format_args!("{}: exit status must be a number", Utf8Lossy(arg)),
            );
            return Err(());
        }
    };

    match text.parse::<i32>() {
        Ok(status) => Ok(status & 0xff),
        Err(_) => {
            error_bytes(
                &argv[0],
                format_args!("{}: exit status must be a number", text),
            );
            Err(())
        }
    }
}

pub fn do_return(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    if shell.func_depth == 0 && shell.dot_depth == 0 {
        error_bytes(
            &argv[0],
            "only allowed inside a function or a sourced script",
        );
        return Ok(1);
    }

    match status_arg(shell, argv) {
        Ok(status) => shell.status = status,
        Err(()) => shell.status = 2,
    }

    Err(Unwind::Return)
}

pub fn exit(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    if shell.warn_stopped_jobs() {
        return Ok(1);
    }

    // `exit` in a trap action defaults to the status before the action.
    if argv.len() == 1
        && let Some(status) = shell.trap_status
    {
        shell.status = status;
        return Err(Unwind::Exit);
    }

    match status_arg(shell, argv) {
        Ok(status) => shell.status = status,
        Err(()) => shell.status = 2,
    }

    Err(Unwind::Exit)
}
