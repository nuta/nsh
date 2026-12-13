//! `trap` and `kill`.
use super::error;
use super::lossy;
use super::out;
use super::out_line;
use super::quote;
use super::special_builtin_error;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::signal;
use crate::word::is_digits;

fn print_traps(shell: &Shell) {
    for (sig, action) in &shell.traps {
        let name = signal::signal_name(*sig).unwrap_or("?");
        out_line(&[b"trap -- ", &quote(action), b" ", name.as_bytes()]);
    }
}

pub fn trap(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut print = false;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'p') => print = true,
            _ => return special_builtin_error(shell, b"trap", &format!("{}: invalid option", opt)),
        }
    }

    // `trap` and `trap -p` print the traps.
    let args = parser.operands();
    if print || args.is_empty() {
        print_traps(shell);
        return Ok(0);
    }

    // `trap - sig...`, `trap sig` and `trap N...` reset to the default.
    let (action, conditions) = if args[0] == b"-" {
        (None, &args[1..])
    } else if args.len() == 1 || is_digits(&args[0]) {
        (None, args)
    } else {
        (Some(args[0].clone()), &args[1..])
    };

    let mut status = 0;
    for condition in conditions {
        let name = lossy(condition);
        let Some(sig) = signal::parse(&name) else {
            error(b"trap", &format!("{}: bad trap", name));
            status = 1;
            continue;
        };

        if sig == libc::SIGKILL || sig == libc::SIGSTOP {
            error(b"trap", &format!("{}: cannot be trapped", name));
            status = 1;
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
    if shell.interactive && sig == libc::SIGINT {
        signal::set_handler(sig);
    } else if shell.interactive && (sig == libc::SIGQUIT || sig == libc::SIGTERM) {
        signal::set_ignore(sig);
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
            let Ok(mut num) = lossy(arg).parse::<i32>() else {
                error(b"kill", &format!("{}: invalid signal", lossy(arg)));
                return Ok(1);
            };

            if num > 128 {
                num -= 128;
            }

            let Some(name) = signal::signal_name(num) else {
                error(b"kill", &format!("{}: invalid signal", num));
                return Ok(1);
            };

            out(format!("{}\n", name).as_bytes());
            return Ok(0);
        }

        let mut names = Vec::new();
        for (name, _) in signal::SIGNALS {
            names.push(*name);
        }

        out(format!("{}\n", names.join(" ")).as_bytes());
        return Ok(0);
    }

    // The signal: `-s name`, `-name`, or `-num`.
    if i < argv.len() && argv[i].len() > 1 && argv[i][0] == b'-' {
        let spec = if argv[i] == b"-s" {
            i += 1;
            match argv.get(i) {
                Some(name) => lossy(name),
                None => {
                    error(b"kill", "-s: option requires an argument");
                    return Ok(2);
                }
            }
        } else {
            lossy(&argv[i][1..])
        };

        if spec != "-" {
            match signal::parse(&spec) {
                Some(num) => sig = num,
                None => {
                    error(b"kill", &format!("{}: invalid signal", spec));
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
        error(b"kill", "usage: kill [-s sigspec | -signum] pid...");
        return Ok(2);
    }

    let mut status = 0;
    for target in &argv[i..] {
        let Some(pids) = resolve_pids(shell, target) else {
            error(b"kill", &format!("{}: no such job", lossy(target)));
            status = 1;
            continue;
        };

        for pid in pids {
            if unsafe { libc::kill(pid, sig) } < 0 {
                error(b"kill", &format!("{}: {}", pid, crate::io::strerror_last()));
                status = 1;
            }
        }
    }

    Ok(status)
}

/// Resolves a process ID or a job ID (`%n`).
pub fn resolve_pids(shell: &Shell, target: &[u8]) -> Option<Vec<i32>> {
    let text = lossy(target);
    if let Some(job) = text.strip_prefix('%') {
        let id = match job {
            "" | "%" | "+" => shell.jobs.len(),
            _ => job.parse::<usize>().ok()?,
        };

        for job in &shell.jobs {
            if job.id == id {
                return Some(job.pids.clone());
            }
        }

        return None;
    }

    let pid = text.parse::<i32>().ok()?;
    Some(vec![pid])
}
