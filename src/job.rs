//! Jobs: background commands, and job control (`set -m`).
//!
//! With job control, each job runs in its own process group. The terminal is
//! given to the process group of the foreground job, so that Ctrl-C and
//! Ctrl-Z only affect that job, and taken back once it ends or stops.
use std::fmt;
use std::mem;
use std::str;

use nix::sys::termios::Termios;

use crate::io;
use crate::process;
use crate::process::Fork;
use crate::shell::Res;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::signal;
use crate::tty;

/// The maximum number of finished jobs whose statuses are remembered.
const MAX_FINISHED_JOBS: usize = 1024;

/// How many times to wait for being in the foreground at startup.
const MAX_FOREGROUND_TRIES: usize = 16;

/// The state of a process or a job.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum State {
    Running,
    /// Stopped by a signal.
    Stopped(i32),
    Exited(i32),
    /// Terminated by a signal.
    Killed(i32),
}

impl State {
    /// Converts a wait status.
    pub fn from_wait(status: i32) -> State {
        if libc::WIFEXITED(status) {
            State::Exited(libc::WEXITSTATUS(status))
        } else if libc::WIFSIGNALED(status) {
            State::Killed(libc::WTERMSIG(status))
        } else if libc::WIFSTOPPED(status) {
            State::Stopped(libc::WSTOPSIG(status))
        } else {
            State::Running
        }
    }

    /// Returns the value for `$?`, or None if it's running.
    pub fn status(self) -> Option<i32> {
        match self {
            State::Running => None,
            State::Exited(status) => Some(status),
            State::Stopped(sig) | State::Killed(sig) => Some(128 + sig),
        }
    }

    pub fn is_stopped(self) -> bool {
        matches!(self, State::Stopped(_))
    }

    pub fn is_finished(self) -> bool {
        matches!(self, State::Exited(_) | State::Killed(_))
    }
}

/// Formats the state as in the output of `jobs`.
impl fmt::Display for State {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            State::Running => write!(f, "Running"),
            State::Stopped(libc::SIGTSTP) => write!(f, "Stopped"),
            State::Stopped(sig) => {
                let name = signal::signal_name(*sig).unwrap_or("?");
                write!(f, "Stopped (SIG{})", name)
            }
            State::Exited(0) => write!(f, "Done"),
            State::Exited(status) => write!(f, "Done({})", status),
            State::Killed(sig) => write!(f, "Done({})", 128 + sig),
        }
    }
}

#[derive(Debug)]
pub struct Process {
    pub pid: i32,
    pub state: State,
}

/// A pipeline in the background, or stopped.
#[derive(Debug)]
pub struct Job {
    /// The job number, or 0 if it's not in the job list yet.
    pub id: usize,
    pub processes: Vec<Process>,
    /// The process group if started with job control.
    pub pgid: Option<i32>,
    pub command: String,
    pub pipefail: bool,
    /// The terminal modes when it stopped, restored by `fg`.
    modes: Option<Termios>,
    /// Larger for jobs started or stopped more recently.
    order: usize,
    /// The state the user knows.
    pub reported: State,
}

impl Job {
    pub fn new(pids: &[i32], pgid: Option<i32>, command: String) -> Job {
        let mut processes = Vec::new();
        for pid in pids {
            processes.push(Process {
                pid: *pid,
                state: State::Running,
            });
        }

        Job {
            id: 0,
            processes,
            pgid,
            command,
            pipefail: false,
            modes: None,
            order: 0,
            reported: State::Running,
        }
    }

    /// It's running if any process is running, and then stopped if any is
    /// stopped. Otherwise, the last process determines the state, or the last
    /// one that failed with pipefail.
    pub fn state(&self) -> State {
        let mut stopped = None;
        let mut last = State::Exited(0);
        let mut last_failure = State::Exited(0);
        for process in &self.processes {
            match process.state {
                State::Running => return State::Running,
                State::Stopped(_) => stopped = Some(process.state),
                State::Exited(0) => {}
                _ => last_failure = process.state,
            }

            last = process.state;
        }

        if let Some(stopped) = stopped {
            return stopped;
        }

        if self.pipefail { last_failure } else { last }
    }

    fn last_pid(&self) -> i32 {
        self.processes[self.processes.len() - 1].pid
    }

    /// Returns the process group leader.
    pub fn leader(&self) -> i32 {
        match self.pgid {
            Some(pgid) => pgid,
            None => self.processes[0].pid,
        }
    }

    /// Lets a stopped job run again.
    fn resume(&mut self) {
        for process in &mut self.processes {
            if process.state.is_stopped() {
                process.state = State::Running;
            }
        }

        self.reported = State::Running;
        if let Some(pgid) = self.pgid {
            unsafe {
                libc::kill(-pgid, libc::SIGCONT);
            }
        }
    }
}

/// An error in a job ID like `%1`.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum JobIdError {
    NotFound,
    /// `%name` matches two or more jobs.
    Ambiguous,
}

impl fmt::Display for JobIdError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            JobIdError::NotFound => write!(f, "job not found"),
            JobIdError::Ambiguous => write!(f, "matches more than one job"),
        }
    }
}

impl std::error::Error for JobIdError {}

/// How to start the processes of a job.
pub struct Launch {
    /// Whether to run it in a new process group.
    control: bool,
    /// The terminal modes of the shell, if the job gets the terminal.
    terminal: Option<Termios>,
    /// The process group, once the first process has started.
    pub pgid: Option<i32>,
}

/// A background job watched by the line editor for `set -b`.
pub struct JobWatch {
    pub id: usize,
    pid: i32,
    marker: char,
    command: String,
}

impl JobWatch {
    /// Returns a message if the job has finished. The process is not reaped,
    /// so that the shell can still see it.
    pub fn poll(&self) -> Option<String> {
        let mut info: libc::siginfo_t = unsafe { mem::zeroed() };
        let flags = libc::WEXITED | libc::WNOHANG | libc::WNOWAIT;
        let ret = unsafe { libc::waitid(libc::P_PID, self.pid as libc::id_t, &mut info, flags) };
        if ret < 0 || info.si_signo != libc::SIGCHLD {
            return None;
        }

        let status = unsafe { info.si_status() };
        let state = if info.si_code == libc::CLD_EXITED {
            State::Exited(status)
        } else {
            State::Killed(status)
        };

        Some(format_job(self.id, self.marker, "", state, &self.command))
    }
}

fn format_job(id: usize, marker: char, pid: &str, state: State, command: &str) -> String {
    format!("[{}] {} {}{} {}\n", id, marker, pid, state, command)
}

impl Shell {
    /// Whether commands run as jobs. Everything in a subshell belongs to the
    /// job of the subshell.
    pub fn is_job_control_active(&self) -> bool {
        self.opts.monitor && !self.in_subshell
    }

    /// Takes the terminal for an interactive shell and enables job control.
    /// Returns the process group to give it back to on exit.
    pub fn start_job_control(&mut self) -> Option<i32> {
        // Started in the background: stop until we get in the foreground.
        let mut tries = 0;
        let original = unsafe { libc::getpgrp() };
        while tty::foreground()? != original {
            tries += 1;
            if tries > MAX_FOREGROUND_TRIES {
                return None;
            }

            unsafe {
                libc::kill(0, libc::SIGTTIN);
            }
        }

        self.opts.monitor = true;
        signal::setup_interactive(&self.traps, true);

        // Move to our own process group.
        if original != self.pid {
            unsafe {
                libc::setpgid(0, 0);
            }
            tty::set_foreground(self.pid);
        }

        Some(original)
    }

    /// Prepares to start a job in the foreground or in the background.
    pub fn launch(&self, foreground: bool) -> Launch {
        let control = self.is_job_control_active();

        // Give the terminal only if it's ours to give.
        let mut terminal = None;
        if control && foreground && tty::foreground() == Some(unsafe { libc::getpgrp() }) {
            terminal = tty::modes();
        }

        Launch {
            control,
            terminal,
            pgid: None,
        }
    }

    /// Forks a process of a job.
    pub fn fork_in_job(&mut self, launch: &mut Launch) -> Result<Fork, Unwind> {
        let first = launch.pgid.is_none();
        let fork = process::fork()?;
        if !launch.control {
            return Ok(fork);
        }

        // Both the parent and the child do this, since either may run first.
        let pid = match fork {
            Fork::Child => unsafe { libc::getpid() },
            Fork::Parent(pid) => pid,
        };
        let pgid = launch.pgid.unwrap_or(pid);
        launch.pgid = Some(pgid);
        unsafe {
            libc::setpgid(pid, pgid);
        }

        if first && launch.terminal.is_some() {
            tty::set_foreground(pgid);
        }

        Ok(fork)
    }

    /// Takes the terminal back from a foreground job.
    pub fn end_foreground(&self, launch: &Launch, restore_modes: bool) {
        let Some(modes) = &launch.terminal else {
            return;
        };

        tty::set_foreground(unsafe { libc::getpgrp() });
        if restore_modes {
            tty::set_modes(modes);
        }
    }

    /// Waits until a foreground job ends or stops, and sets `$?`.
    pub fn wait_foreground(&mut self, launch: &Launch, mut job: Job) -> Res {
        for process in &mut job.processes {
            while process.state == State::Running {
                process.state = self.wait_process(process.pid, launch.control);
            }
        }

        let state = job.state();
        self.status = state.status().unwrap_or(0);
        if state.is_stopped() && launch.terminal.is_some() {
            job.modes = tty::modes();
        }

        // A job which didn't end by itself may leave the terminal in a mess.
        self.end_foreground(launch, !matches!(state, State::Exited(_)));

        if state.is_stopped() {
            return self.suspend_job(job);
        }

        // The shell doesn't receive SIGINT by Ctrl-C while the job has the
        // terminal. Behave as if it did.
        if state == State::Killed(libc::SIGINT) && launch.terminal.is_some() {
            self.interrupted_by_job();
        }

        Ok(())
    }

    fn interrupted_by_job(&mut self) {
        if self.interactive_signals || self.traps.contains_key(&libc::SIGINT) {
            signal::set_pending(libc::SIGINT);
            return;
        }

        if !self.ignored_signals.contains(&libc::SIGINT) {
            unsafe {
                libc::raise(libc::SIGINT);
            }
        }
    }

    /// Adds a job that has stopped in the foreground.
    fn suspend_job(&mut self, job: Job) -> Res {
        self.add_job(job);

        // Abandon the rest of the command line, like loops around it.
        if self.interactive_signals {
            return Err(Unwind::Interrupt);
        }

        Ok(())
    }

    /// Waits for a child process to end, or to stop if `untraced`.
    fn wait_process(&mut self, pid: i32, untraced: bool) -> State {
        let flags = if untraced { libc::WUNTRACED } else { 0 };
        loop {
            let mut status = 0;
            let mut usage: libc::rusage = unsafe { mem::zeroed() };
            let ret = unsafe { libc::wait4(pid, &mut status, flags, &mut usage) };
            if ret >= 0 {
                // For `time`.
                let memory = max_rss_bytes(&usage);
                if memory > self.peak_child_memory {
                    self.peak_child_memory = memory;
                }

                let state = State::from_wait(status);
                self.record_state(pid, state);
                return state;
            }

            if io::last_error().kind() == std::io::ErrorKind::Interrupted {
                continue;
            }

            // Already reaped (e.g. by `reap_jobs`).
            return match self.process_state(pid) {
                Some(state) if state != State::Running => state,
                _ => State::Exited(127),
            };
        }
    }

    /// Waits for a child process that isn't a job to end, and returns its
    /// exit status.
    pub fn wait_pid(&mut self, pid: i32) -> i32 {
        self.wait_process(pid, false).status().unwrap_or(0)
    }

    /// Updates the states of background processes without blocking.
    pub fn reap_jobs(&mut self) {
        loop {
            let mut status = 0;
            let flags = libc::WNOHANG | libc::WUNTRACED | libc::WCONTINUED;
            let pid = unsafe { libc::waitpid(-1, &mut status, flags) };
            if pid <= 0 {
                break;
            }

            self.record_state(pid, State::from_wait(status));
        }
    }

    pub fn record_state(&mut self, pid: i32, state: State) {
        for job in &mut self.jobs {
            for process in &mut job.processes {
                if process.pid == pid {
                    process.state = state;
                }
            }
        }
    }

    /// Returns the state of a process in the job list.
    pub fn process_state(&self, pid: i32) -> Option<State> {
        for job in &self.jobs {
            for process in &job.processes {
                if process.pid == pid {
                    return Some(process.state);
                }
            }
        }

        None
    }

    /// Adds a job to the job list as the current job. Returns its number.
    pub fn add_job(&mut self, mut job: Job) -> usize {
        self.drop_inherited_jobs();

        // Use a number above all remaining jobs so that it's unique.
        if job.id == 0 {
            job.id = 1;
            for other in &self.jobs {
                job.id = job.id.max(other.id + 1);
            }
        }

        self.last_job_order += 1;
        job.order = self.last_job_order;

        // The process ID may be reused from a finished job.
        self.finished_jobs.remove(&job.last_pid());

        // Keep the list sorted by number.
        let id = job.id;
        let mut index = self.jobs.len();
        while index > 0 && self.jobs[index - 1].id > id {
            index -= 1;
        }

        self.jobs.insert(index, job);
        id
    }

    /// Forgets the jobs of the parent shell, which a subshell can list but
    /// not wait for.
    pub fn drop_inherited_jobs(&mut self) {
        if self.jobs_inherited {
            self.jobs.clear();
            self.jobs_inherited = false;
        }
    }

    /// Removes finished jobs from the list, remembering their statuses for a
    /// later `wait $pid`.
    pub fn forget_finished_jobs(&mut self) {
        let mut remaining = Vec::new();
        for job in mem::take(&mut self.jobs) {
            if job.state().is_finished() {
                self.remember_job(&job);
            } else {
                remaining.push(job);
            }
        }

        self.jobs = remaining;
    }

    /// Remembers the status of a finished job for a later `wait $pid`.
    pub fn remember_job(&mut self, job: &Job) {
        let Some(status) = job.state().status() else {
            return;
        };

        // Do not grow forever in a long-running shell.
        if self.finished_jobs.len() >= MAX_FINISHED_JOBS {
            self.finished_jobs.pop_first();
        }

        self.finished_jobs.insert(job.last_pid(), status);
    }

    /// Returns the indexes of the current job (`%+`) and the previous job
    /// (`%-`). Stopped jobs come first, and then the most recent ones.
    fn recent_jobs(&self) -> (Option<usize>, Option<usize>) {
        let mut current = None;
        let mut previous = None;
        let mut current_key = (false, 0);
        let mut previous_key = (false, 0);
        for (index, job) in self.jobs.iter().enumerate() {
            let key = (job.state().is_stopped(), job.order);
            if current.is_none() || key > current_key {
                previous = current;
                previous_key = current_key;
                current = Some(index);
                current_key = key;
            } else if previous.is_none() || key > previous_key {
                previous = Some(index);
                previous_key = key;
            }
        }

        (current, previous)
    }

    /// Finds a job by its ID (`%1`, `%+`, `%name`, ...). Returns the index.
    pub fn find_job(&self, id: &[u8]) -> Result<usize, JobIdError> {
        let (current, previous) = self.recent_jobs();
        let name = id.strip_prefix(b"%").unwrap_or(id);
        match name {
            b"" | b"%" | b"+" => return current.ok_or(JobIdError::NotFound),
            // The current job if there is only one.
            b"-" => return previous.or(current).ok_or(JobIdError::NotFound),
            _ => {}
        }

        // `%1`
        if let Ok(text) = str::from_utf8(name)
            && let Ok(number) = text.parse::<usize>()
        {
            for (index, job) in self.jobs.iter().enumerate() {
                if job.id == number {
                    return Ok(index);
                }
            }

            return Err(JobIdError::NotFound);
        }

        // `%?text` is in the command, and `%text` is at the beginning of it.
        let name = String::from_utf8_lossy(name);
        let mut found = None;
        for (index, job) in self.jobs.iter().enumerate() {
            let matched = match name.strip_prefix('?') {
                Some(text) => job.command.contains(text),
                None => job.command.starts_with(&*name),
            };
            if !matched {
                continue;
            }

            if found.is_some() {
                return Err(JobIdError::Ambiguous);
            }

            found = Some(index);
        }

        found.ok_or(JobIdError::NotFound)
    }

    /// `+` marks the current job and `-` the previous one.
    fn job_marker(&self, index: usize) -> char {
        let (current, previous) = self.recent_jobs();
        if current == Some(index) {
            '+'
        } else if previous == Some(index) {
            '-'
        } else {
            ' '
        }
    }

    /// Describes a job as in the output of `jobs`.
    pub fn describe_job(&self, index: usize, long: bool) -> String {
        let job = &self.jobs[index];
        let pid = if long {
            format!("{} ", job.leader())
        } else {
            String::new()
        };

        format_job(
            job.id,
            self.job_marker(index),
            &pid,
            job.state(),
            &job.command,
        )
    }

    /// Prints background jobs that have finished or stopped since the last
    /// time (interactive only).
    pub fn report_jobs(&mut self) {
        self.reap_jobs();
        for index in 0..self.jobs.len() {
            let state = self.jobs[index].state();
            if state != State::Running && state != self.jobs[index].reported {
                io::write_all(2, self.describe_job(index, false).as_bytes());
            }

            self.jobs[index].reported = state;
        }

        self.forget_finished_jobs();
    }

    /// Remembers that the user knows the current state of a job.
    pub fn mark_job_reported(&mut self, id: usize) {
        self.reap_jobs();
        for job in &mut self.jobs {
            if job.id == id {
                job.reported = job.state();
            }
        }
    }

    /// Returns the running jobs for the line editor to watch.
    pub fn watch_jobs(&self) -> Vec<JobWatch> {
        let mut watches = Vec::new();
        for (index, job) in self.jobs.iter().enumerate() {
            if job.state() == State::Running {
                watches.push(JobWatch {
                    id: job.id,
                    pid: job.last_pid(),
                    marker: self.job_marker(index),
                    command: job.command.clone(),
                });
            }
        }

        watches
    }

    /// Warns about stopped jobs before leaving an interactive shell. Returns
    /// true if the shell should not exit, which is only the first time.
    pub fn warn_stopped_jobs(&mut self) -> bool {
        if !self.interactive_signals || self.exit_warned {
            return false;
        }

        self.reap_jobs();
        for job in &self.jobs {
            if job.state().is_stopped() {
                io::write_all(2, b"Some jobs are stopped. Exit again to quit anyway.\n");
                self.exit_warned = true;
                return true;
            }
        }

        false
    }

    /// Continues a job in the foreground (`fg`).
    pub fn continue_in_foreground(&mut self, index: usize) -> Res {
        let mut job = self.jobs.remove(index);
        let mut launch = self.launch(true);
        launch.pgid = job.pgid;

        // Give it the terminal in the modes it was using.
        if launch.terminal.is_some() {
            tty::set_foreground(job.leader());
            if let Some(modes) = job.modes.take() {
                tty::set_modes(&modes);
            }
        }

        job.resume();
        self.wait_foreground(&launch, job)
    }

    /// Continues a job in the background (`bg`).
    pub fn continue_in_background(&mut self, index: usize) {
        self.jobs[index].resume();
        self.last_job_order += 1;
        self.jobs[index].order = self.last_job_order;
        self.last_bg = Some(self.jobs[index].last_pid());
    }
}

/// The peak memory of a process in bytes. `ru_maxrss` is in bytes on macOS
/// but in kilobytes on Linux and the BSDs.
fn max_rss_bytes(usage: &libc::rusage) -> u64 {
    let max_rss = usage.ru_maxrss as u64;
    if cfg!(target_os = "macos") {
        max_rss
    } else {
        max_rss * 1024
    }
}
