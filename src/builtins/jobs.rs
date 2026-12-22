//! `jobs`, `fg`, and `bg`.
use super::error;
use super::invalid_option;
use super::write_stdout;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io::Utf8Lossy;
use crate::job::State;
use crate::shell::Shell;
use crate::shell::Unwind;

pub fn jobs(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // `-l` adds process IDs, `-p` prints only process IDs.
    let mut long = false;
    let mut pids_only = false;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'l') => long = true,
            Opt::Minus(b'p') => pids_only = true,
            _ => return Ok(invalid_option("jobs", opt)),
        }
    }

    shell.reap_jobs();

    // Select the jobs to print (all by default).
    let mut status = 0;
    let mut selected = Vec::new();
    for arg in parser.operands() {
        match shell.find_job(arg) {
            Ok(index) => selected.push(index),
            Err(err) => {
                error("jobs", format_args!("{}: {}", Utf8Lossy(arg), err));
                status = 1;
            }
        }
    }

    if parser.operands().is_empty() {
        selected.extend(0..shell.jobs.len());
    }

    for index in &selected {
        let line = if pids_only {
            format!("{}\n", shell.jobs[*index].leader())
        } else {
            shell.describe_job(*index, long)
        };

        if write_stdout(line.as_bytes()).is_err() {
            return Ok(1);
        }

        shell.jobs[*index].reported = shell.jobs[*index].state();
    }

    // Finished jobs are forgotten once reported. Remove from the last one to
    // keep the indexes valid.
    selected.sort();
    selected.dedup();
    for index in selected.into_iter().rev() {
        if shell.jobs[index].state().is_finished() {
            let job = shell.jobs.remove(index);
            shell.remember_job(&job);
        }
    }

    Ok(status)
}

/// Finds a job to continue. Reports an error if it can't be.
fn find_job_to_continue(shell: &Shell, name: &str, arg: &[u8]) -> Option<usize> {
    let index = match shell.find_job(arg) {
        Ok(index) => index,
        Err(err) => {
            error(name, format_args!("{}: {}", Utf8Lossy(arg), err));
            return None;
        }
    };

    let job = &shell.jobs[index];
    if job.state().is_finished() {
        error(name, format_args!("{}: job has finished", Utf8Lossy(arg)));
        return None;
    }

    if job.pgid.is_none() {
        error(
            name,
            format_args!("{}: job started without job control", Utf8Lossy(arg)),
        );
        return None;
    }

    Some(index)
}

pub fn fg(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut parser = ArgParser::new(argv);
    if let Some(opt) = parser.next() {
        return Ok(invalid_option("fg", opt));
    }

    if !shell.is_job_control_active() {
        error("fg", "no job control");
        return Ok(1);
    }

    let arg = match parser.operands() {
        [] => b"%+".as_slice(),
        [arg] => arg,
        _ => {
            error("fg", "too many arguments");
            return Ok(2);
        }
    };

    shell.reap_jobs();
    let Some(index) = find_job_to_continue(shell, "fg", arg) else {
        return Ok(1);
    };

    let _ = write_stdout(format!("{}\n", shell.jobs[index].command).as_bytes());
    shell.continue_in_foreground(index)?;
    Ok(shell.status)
}

pub fn bg(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut parser = ArgParser::new(argv);
    if let Some(opt) = parser.next() {
        return Ok(invalid_option("bg", opt));
    }

    if !shell.is_job_control_active() {
        error("bg", "no job control");
        return Ok(1);
    }

    // Without operands, continue the current job.
    let mut args = parser.operands().to_vec();
    if args.is_empty() {
        args.push(b"%+".to_vec());
    }

    shell.reap_jobs();
    let mut status = 0;
    for arg in &args {
        let Some(index) = find_job_to_continue(shell, "bg", arg) else {
            status = 1;
            continue;
        };

        // It's not an error if the job is already running.
        if shell.jobs[index].state() == State::Running {
            continue;
        }

        let job = &shell.jobs[index];
        let line = format!("[{}] {}\n", job.id, job.command);
        shell.continue_in_background(index);
        let _ = write_stdout(line.as_bytes());
    }

    Ok(status)
}
