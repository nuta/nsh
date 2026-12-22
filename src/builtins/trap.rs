//! `trap` and `kill`.
use std::str;

use super::error;
use super::quote;
use super::special_builtin_error;
use super::write_stdout;
use super::write_stdout_line;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io::Utf8Lossy;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::signal;
use crate::word::is_digits;
use std::collections::BTreeMap;

/// Returns the traps to list: the parent's traps in a subshell that hasn't
/// changed any trap yet.
fn listed_traps(shell: &Shell) -> &BTreeMap<i32, Vec<u8>> {
    match &shell.parent_traps {
        Some(traps) => traps,
        None => &shell.traps,
    }
}

fn print_traps(shell: &Shell) {
    for (sig, action) in listed_traps(shell) {
        let name = signal::signal_name(*sig).unwrap_or("?");
        let _ = write_stdout_line(&[b"trap -- ", &quote(action), b" ", name.as_bytes()]);
    }
}

fn print_some_traps(shell: &Shell, conditions: &[Vec<u8>]) -> i32 {
    let mut status = 0;
    for condition in conditions {
        let Ok(name) = str::from_utf8(condition) else {
            error(
                "trap",
                format_args!("{}: unknown signal", Utf8Lossy(condition)),
            );
            status = 1;
            continue;
        };

        let Some(sig) = signal::parse(name) else {
            error("trap", format_args!("{}: unknown signal", name));
            status = 1;
            continue;
        };

        if let Some(action) = listed_traps(shell).get(&sig) {
            let name = signal::signal_name(sig).unwrap_or("?");
            let _ = write_stdout_line(&[b"trap -- ", &quote(action), b" ", name.as_bytes()]);
        }
    }

    status
}

pub fn trap(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut print = false;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'p') => print = true,
            _ => {
                return special_builtin_error(
                    shell,
                    "trap",
                    format_args!("{}: invalid option", opt),
                );
            }
        }
    }

    // `trap` and `trap -p` print the traps.
    let args = parser.operands();
    if args.is_empty() {
        print_traps(shell);
        return Ok(0);
    }

    // `trap -p sig...` prints the traps of the given conditions.
    if print {
        return Ok(print_some_traps(shell, args));
    }

    // `trap - sig...`, `trap sig` and `trap N...` reset to the default.
    let (action, conditions) = if args[0] == b"-" {
        (None, &args[1..])
    } else if args.len() == 1 || is_digits(&args[0]) {
        (None, args)
    } else {
        (Some(args[0].clone()), &args[1..])
    };

    // From now on, `trap` lists this shell's own traps.
    shell.parent_traps = None;

    let mut status = 0;
    for condition in conditions {
        let Ok(name) = str::from_utf8(condition) else {
            error(
                "trap",
                format_args!("{}: unknown signal", Utf8Lossy(condition)),
            );
            status = 1;
            continue;
        };

        let Some(sig) = signal::parse(name) else {
            error("trap", format_args!("{}: unknown signal", name));
            status = 1;
            continue;
        };

        if sig == libc::SIGKILL || sig == libc::SIGSTOP {
            error(
                "trap",
                format_args!("{}: this signal cannot be trapped", name),
            );
            status = 1;
            continue;
        }

        // POSIX doesn't require an error for this.
        if shell.ignored_signals.contains(&sig) {
            continue;
        }

        match &action {
            None => {
                shell.traps.remove(&sig);
                if sig != 0 {
                    reset_signal(shell, sig);
                }
            }
            Some(action) => {
                shell.traps.insert(sig, action.clone());
                if sig != 0 {
                    if action.is_empty() {
                        signal::set_ignore(sig);
                    } else {
                        signal::set_handler(sig);
                    }
                }
            }
        }
    }

    Ok(status)
}

/// Restores the shell's own disposition of a signal.
fn reset_signal(shell: &Shell, sig: i32) {
    if shell.interactive_signals {
        signal::set_interactive_default(sig, shell.opts.monitor);
    } else {
        signal::set_default(sig);
    }
}

pub fn kill(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut sig = libc::SIGTERM;
    let mut i = 1;

    // `kill -l [status]` lists signal names.
    if argv.len() > 1 && argv[1] == b"-l" {
        if let Some(arg) = argv.get(2) {
            let parsed = match str::from_utf8(arg) {
                Ok(text) => text.parse::<i32>().ok(),
                Err(_) => None,
            };

            let Some(mut num) = parsed else {
                error("kill", format_args!("{}: unknown signal", Utf8Lossy(arg)));
                return Ok(1);
            };

            if num > 128 {
                num -= 128;
            }

            let Some(name) = signal::signal_name(num) else {
                error("kill", format_args!("{}: unknown signal", num));
                return Ok(1);
            };

            let _ = write_stdout(format!("{}\n", name).as_bytes());
            return Ok(0);
        }

        let mut names = Vec::new();
        for (name, _) in signal::SIGNALS {
            names.push(*name);
        }

        let _ = write_stdout(format!("{}\n", names.join(" ")).as_bytes());
        return Ok(0);
    }

    // The signal: `-s name`, `-name`, or `-num`.
    if i < argv.len() && argv[i].len() > 1 && argv[i][0] == b'-' {
        let spec: &[u8] = if argv[i] == b"-s" {
            i += 1;
            match argv.get(i) {
                Some(name) => name,
                None => {
                    error("kill", "-s: missing option argument");
                    return Ok(2);
                }
            }
        } else {
            &argv[i][1..]
        };

        if spec != b"-" {
            let parsed = match str::from_utf8(spec) {
                Ok(text) => signal::parse(text),
                Err(_) => None,
            };

            match parsed {
                Some(num) => sig = num,
                None => {
                    error("kill", format_args!("{}: unknown signal", Utf8Lossy(spec)));
                    return Ok(2);
                }
            }
        }

        i += 1;
    }

    if i < argv.len() && argv[i] == b"--" {
        i += 1;
    }

    if i >= argv.len() {
        error("kill", "usage: kill [-s sigspec | -signum] pid...");
        return Ok(2);
    }

    let mut status = 0;
    for target in &argv[i..] {
        let Some(pids) = resolve_target(shell, target) else {
            status = 1;
            continue;
        };

        for pid in pids {
            if unsafe { libc::kill(pid, sig) } < 0 {
                error(
                    "kill",
                    format_args!("{}: {}", pid, crate::io::strerror_last()),
                );
                status = 1;
                continue;
            }

            // A stopped job can't handle the signal until it continues.
            let is_job = target.first() == Some(&b'%');
            if is_job && (sig == libc::SIGTERM || sig == libc::SIGHUP) {
                unsafe { libc::kill(pid, libc::SIGCONT) };
            }
        }
    }

    Ok(status)
}

/// Resolves a process ID or a job ID into arguments for kill(2).
fn resolve_target(shell: &Shell, target: &[u8]) -> Option<Vec<i32>> {
    if target.first() == Some(&b'%') {
        let index = match shell.find_job(target) {
            Ok(index) => index,
            Err(err) => {
                error("kill", format_args!("{}: {}", Utf8Lossy(target), err));
                return None;
            }
        };

        // Signal the whole process group with job control.
        let job = &shell.jobs[index];
        if let Some(pgid) = job.pgid {
            return Some(vec![-pgid]);
        }

        let mut pids = Vec::new();
        for process in &job.processes {
            pids.push(process.pid);
        }

        return Some(pids);
    }

    if let Ok(text) = str::from_utf8(target)
        && let Ok(pid) = text.parse::<i32>()
    {
        return Some(vec![pid]);
    }

    error("kill", format_args!("{}: job not found", Utf8Lossy(target)));
    None
}
