//! `wait [-n] [id...]`. `-n` is from Bash.
use std::io::ErrorKind;
use std::str;

use super::error;
use super::invalid_option;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io;
use crate::job::State;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::signal;

/// Waits for a process. A trapped signal interrupts the wait, and then the
/// status is greater than 128 (POSIX 2.11).
fn wait_interruptible(shell: &mut Shell, pid: i32) -> i32 {
    // With job control, do not wait for a stopped job: it would be forever.
    let control = shell.is_job_control_active();
    let flags = if control { libc::WUNTRACED } else { 0 };
    if let Some(state) = shell.process_state(pid)
        && let Some(status) = state.status()
        && (control || state.is_finished())
    {
        return status;
    }

    loop {
        // A signal that arrived before or during the wait stops it if it
        // has a trap, or on Ctrl-C in an interactive shell (SIGINT is
        // caught without a trap only there).
        if let Some(sig) = interrupting_signal(shell) {
            return 128 + sig;
        }

        let mut status = 0;
        let ret = unsafe { libc::waitpid(pid, &mut status, flags) };
        if ret >= 0 {
            let state = State::from_wait(status);
            shell.record_state(pid, state);
            return state.status().unwrap_or(0);
        }

        if io::last_error().kind() != ErrorKind::Interrupted {
            return 127;
        }
    }
}

/// Returns a pending signal which should interrupt `wait`.
fn interrupting_signal(shell: &Shell) -> Option<i32> {
    let sig = signal::first_pending()?;
    if shell.traps.contains_key(&sig) || sig == libc::SIGINT {
        return Some(sig);
    }

    None
}

/// Waits for all jobs, except for stopped ones with job control.
fn wait_all(shell: &mut Shell) -> i32 {
    let mut pids = Vec::new();
    for job in &shell.jobs {
        if shell.is_job_control_active() && job.state().is_stopped() {
            continue;
        }

        for process in &job.processes {
            pids.push(process.pid);
        }
    }

    for pid in pids {
        let status = wait_interruptible(shell, pid);
        if status > 128 && signal::has_pending() {
            return status;
        }
    }

    shell.forget_finished_jobs();
    shell.finished_jobs.clear();
    0
}

/// `wait -n`: waits until one of the jobs of the operands (any job if
/// there are none) finishes, removes it, and returns its status: 127 if
/// there is none.
fn wait_next(shell: &mut Shell, operands: &[Vec<u8>]) -> i32 {
    // The numbers of the jobs to wait for. A finished job no longer in the
    // job list is not waited for.
    let mut ids = Vec::new();
    for arg in operands {
        let Some(pids) = resolve_operand(shell, arg) else {
            continue;
        };

        for job in &shell.jobs {
            for process in &job.processes {
                if pids.contains(&process.pid) && !ids.contains(&job.id) {
                    ids.push(job.id);
                }
            }
        }
    }

    if !operands.is_empty() && ids.is_empty() {
        return 127;
    }

    // With job control, do not wait for a stopped job: it would be forever.
    let control = shell.is_job_control_active();
    let flags = if control { libc::WUNTRACED } else { 0 };
    loop {
        // Look for a finished job, and whether any is left to wait for.
        // Collect all the finished ones first so that the lowest job number
        // wins, not whichever the kernel reports first.
        shell.reap_jobs();
        let mut waiting = false;
        for index in 0..shell.jobs.len() {
            let job = &shell.jobs[index];
            if !ids.is_empty() && !ids.contains(&job.id) {
                continue;
            }

            let state = job.state();
            if state.is_finished() {
                shell.jobs.remove(index);
                return state.status().unwrap_or(0);
            }

            if !(control && state.is_stopped()) {
                waiting = true;
            }
        }

        if !waiting {
            return 127;
        }

        if let Some(sig) = interrupting_signal(shell) {
            return 128 + sig;
        }

        // Wait for any child, and look again.
        let mut status = 0;
        let pid = unsafe { libc::waitpid(-1, &mut status, flags) };
        if pid > 0 {
            shell.record_state(pid, State::from_wait(status));
            continue;
        }

        if io::last_error().kind() != ErrorKind::Interrupted {
            return 127;
        }
    }
}

/// Returns the processes to wait for: a job ID (`%1`) or a process ID.
fn resolve_operand(shell: &Shell, arg: &[u8]) -> Option<Vec<i32>> {
    if arg.first() == Some(&b'%') {
        let index = match shell.find_job(arg) {
            Ok(index) => index,
            Err(err) => {
                error("wait", format_args!("{}: {}", io::Utf8Lossy(arg), err));
                return None;
            }
        };

        let mut pids = Vec::new();
        for process in &shell.jobs[index].processes {
            pids.push(process.pid);
        }

        return Some(pids);
    }

    // It must be a known process ID, not a special value of waitpid.
    if let Ok(text) = str::from_utf8(arg)
        && let Ok(pid) = text.parse::<i32>()
        && (shell.process_state(pid).is_some() || shell.finished_jobs.contains_key(&pid))
    {
        return Some(vec![pid]);
    }

    error(
        "wait",
        format_args!("{}: job not found", io::Utf8Lossy(arg)),
    );
    None
}

pub fn wait(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut next = false;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'n') => next = true,
            _ => return Ok(invalid_option("wait", opt)),
        }
    }

    shell.drop_inherited_jobs();
    let operands = parser.operands();
    if next {
        return Ok(wait_next(shell, operands));
    }

    if operands.is_empty() {
        return Ok(wait_all(shell));
    }

    let mut status = 0;
    let mut waited = Vec::new();
    for arg in operands {
        let Some(pids) = resolve_operand(shell, arg) else {
            status = 127;
            continue;
        };

        for pid in pids {
            // It may have finished and been reported already.
            if shell.process_state(pid).is_none()
                && let Some(finished) = shell.finished_jobs.get(&pid)
            {
                status = *finished;
                waited.push(pid);
                continue;
            }

            status = wait_interruptible(shell, pid);
            if status > 128 && signal::has_pending() {
                return Ok(status);
            }

            waited.push(pid);
        }
    }

    // Forget finished jobs, keeping the statuses not waited for yet.
    shell.forget_finished_jobs();
    for pid in waited {
        shell.finished_jobs.remove(&pid);
    }

    Ok(status)
}
