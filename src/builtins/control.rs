//! `break`, `continue`, `return`, and `exit`.
use super::error;
use super::parse_count;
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
            error(&argv[0], "bad number");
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

    match super::lossy(arg).parse::<i32>() {
        Ok(status) => Ok(status & 0xff),
        Err(_) => {
            error(&argv[0], &format!("illegal number: {}", super::lossy(arg)));
            Err(())
        }
    }
}

pub fn do_return(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    if shell.func_depth == 0 && shell.dot_depth == 0 {
        error(&argv[0], "not in a function");
        return Ok(1);
    }

    match status_arg(shell, argv) {
        Ok(status) => shell.status = status,
        Err(()) => shell.status = 2,
    }

    Err(Unwind::Return)
}

pub fn exit(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    match status_arg(shell, argv) {
        Ok(status) => shell.status = status,
        Err(()) => shell.status = 2,
    }

    Err(Unwind::Exit)
}
