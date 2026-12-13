//! `wait` and `jobs`.
use super::error;
use super::invalid_option;
use super::lossy;
use super::out;
use super::trap::resolve_pids;
use crate::args::ArgParser;
use crate::io;
use crate::process::decode_status;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::signal;

/// Waits for a process. A trapped signal interrupts the wait, and then the
/// status is greater than 128 (POSIX 2.11).
fn wait_interruptible(shell: &mut Shell, pid: i32) -> i32 {
    if let Some(status) = shell.job_status(pid) {
        return status;
    }

    loop {
        let mut status = 0;
        let ret = unsafe { libc::waitpid(pid, &mut status, 0) };
        if ret >= 0 {
            let status = decode_status(status);
            for job in &mut shell.jobs {
                if job.pids.last() == Some(&pid) {
                    job.status = Some(status);
                }
            }

            return status;
        }

        if io::last_error().kind() != std::io::ErrorKind::Interrupted {
            return 127;
        }

        // Interrupted by a signal: stop waiting if it has a trap.
        if let Some(sig) = signal::first_pending() {
            if shell.traps.contains_key(&sig) {
                return 128 + sig;
            }
        }
    }
}

pub fn wait(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // No options, but `--` is accepted.
    let mut parser = ArgParser::new(argv);
    if let Some(opt) = parser.next() {
        return Ok(invalid_option(b"wait", opt));
    }

    // Without arguments, wait for all jobs.
    let operands = parser.operands();
    if operands.is_empty() {
        let mut pids = Vec::new();
        for job in &shell.jobs {
            pids.extend_from_slice(&job.pids);
        }

        for pid in pids {
            let status = wait_interruptible(shell, pid);
            if status > 128 && signal::has_pending() {
                return Ok(status);
            }
        }

        shell.jobs.clear();
        return Ok(0);
    }

    let mut status = 0;
    for arg in operands {
        let Some(pids) = resolve_pids(shell, arg) else {
            error(b"wait", &format!("{}: no such job", lossy(arg)));
            status = 127;
            continue;
        };

        for pid in pids {
            status = wait_interruptible(shell, pid);
            if status > 128 && signal::has_pending() {
                return Ok(status);
            }
        }
    }

    // Forget finished jobs.
    let mut remaining = Vec::new();
    for job in std::mem::take(&mut shell.jobs) {
        if job.status.is_none() {
            remaining.push(job);
        }
    }

    shell.jobs = remaining;
    Ok(status)
}

pub fn jobs(shell: &mut Shell, _argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    shell.reap_jobs();

    let mut remaining = Vec::new();
    for job in std::mem::take(&mut shell.jobs) {
        let state = match job.status {
            None => "Running".to_string(),
            Some(0) => "Done".to_string(),
            Some(status) => format!("Done({})", status),
        };

        let mut pids = Vec::new();
        for pid in &job.pids {
            pids.push(pid.to_string());
        }

        out(format!("[{}]  {}\t{}\n", job.id, state, pids.join(" ")).as_bytes());
        if job.status.is_none() {
            remaining.push(job);
        }
    }

    shell.jobs = remaining;
    Ok(0)
}
