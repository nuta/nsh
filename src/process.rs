//! Processes: fork, exec, wait, and pipes.
use std::ffi::CString;
use std::os::unix::ffi::OsStrExt;

use crate::io;
use crate::shell::Shell;
use crate::shell::Unwind;

pub enum Fork {
    Child,
    Parent(i32),
}

pub fn fork() -> Result<Fork, Unwind> {
    let pid = unsafe { libc::fork() };
    if pid < 0 {
        io::error(&format!("fork: {}", io::last_error()));
        return Err(Unwind::Error);
    }

    if pid == 0 {
        Ok(Fork::Child)
    } else {
        Ok(Fork::Parent(pid))
    }
}

/// Returns (read end, write end).
pub fn pipe() -> Result<(i32, i32), Unwind> {
    let mut fds = [0; 2];
    if unsafe { libc::pipe(fds.as_mut_ptr()) } < 0 {
        io::error(&format!("pipe: {}", io::last_error()));
        return Err(Unwind::Error);
    }

    Ok((fds[0], fds[1]))
}

pub fn dup2(from: i32, to: i32) {
    unsafe {
        libc::dup2(from, to);
    }
}

pub fn close(fd: i32) {
    unsafe {
        libc::close(fd);
    }
}

/// Moves `fd` to `to` (if they differ).
pub fn move_fd(fd: i32, to: i32) {
    if fd != to {
        dup2(fd, to);
        close(fd);
    }
}

/// Converts a wait status into an exit status.
pub fn decode_status(status: i32) -> i32 {
    if libc::WIFEXITED(status) {
        libc::WEXITSTATUS(status)
    } else if libc::WIFSIGNALED(status) {
        128 + libc::WTERMSIG(status)
    } else {
        128 + libc::WSTOPSIG(status)
    }
}

/// Reads everything from `fd` until EOF.
pub fn read_all(fd: i32) -> Vec<u8> {
    let mut output = Vec::new();
    let mut buf = [0u8; 4096];
    loop {
        let n = io::read(fd, &mut buf);
        if n == 0 {
            break;
        }

        output.extend_from_slice(&buf[..n]);
    }

    output
}

impl Shell {
    /// Waits for a child process and returns its exit status.
    pub fn wait_pid(&mut self, pid: i32) -> i32 {
        loop {
            let mut status = 0;
            let ret = unsafe { libc::waitpid(pid, &mut status, 0) };
            if ret < 0 {
                if io::last_error().kind() == std::io::ErrorKind::Interrupted {
                    continue;
                }

                // Already reaped (e.g. by `reap_jobs`).
                return self.job_status(pid).unwrap_or(127);
            }

            let status = decode_status(status);
            self.record_job_status(pid, status);
            return status;
        }
    }

    /// Collects terminated background processes without blocking.
    pub fn reap_jobs(&mut self) {
        loop {
            let mut status = 0;
            let pid = unsafe { libc::waitpid(-1, &mut status, libc::WNOHANG) };
            if pid <= 0 {
                break;
            }

            self.record_job_status(pid, decode_status(status));
        }
    }

    fn record_job_status(&mut self, pid: i32, status: i32) {
        for job in &mut self.jobs {
            // A job's status is the status of its last process.
            if job.pids.last() == Some(&pid) {
                job.status = Some(status);
            }
        }
    }

    pub fn job_status(&self, pid: i32) -> Option<i32> {
        for job in &self.jobs {
            if job.pids.contains(&pid) {
                return job.status;
            }
        }

        None
    }

    /// Prepares the state of a forked child process.
    pub fn enter_subshell(&mut self) {
        // Traps are reset in a subshell, except for ignored signals.
        let mut reset = Vec::new();
        for (sig, action) in &self.traps {
            if !action.is_empty() {
                reset.push(*sig);
            }
        }

        for sig in reset {
            self.traps.remove(&sig);
            if sig != 0 {
                crate::signal::set_default(sig);
            }
        }

        if self.interactive {
            crate::signal::reset_interactive();
        }

        self.in_subshell = true;
        self.interactive = false;
        self.jobs.clear();
    }

    /// Exits a forked child process.
    pub fn exit_child(&mut self, _result: Result<(), Unwind>) -> ! {
        self.run_exit_trap();
        unsafe { libc::_exit(self.status & 0xff) }
    }

    /// Replaces the current process with an external command.
    pub fn exec_external(&mut self, argv: &[Vec<u8>]) -> ! {
        let env = self.env();
        let mut args = Vec::new();
        for arg in argv {
            args.push(to_cstring(arg));
        }

        // A name with a slash is a path; otherwise search PATH.
        let name = &argv[0];
        let candidates = if name.contains(&b'/') {
            vec![name.clone()]
        } else {
            self.path_candidates(name)
        };

        let mut error = libc::ENOENT;
        for candidate in &candidates {
            let errno = execve(candidate, &args, &env);

            // Not an executable format: run it as a shell script.
            if errno == libc::ENOEXEC {
                let mut script_args = vec![to_cstring(&self.self_exe), to_cstring(candidate)];
                script_args.extend_from_slice(&args[1..]);
                execve(&self.self_exe, &script_args, &env);
            }

            if errno != libc::ENOENT && errno != libc::ENOTDIR {
                error = errno;
            }
        }

        let name = String::from_utf8_lossy(name);
        if error == libc::ENOENT {
            io::error(&format!("{}: not found", name));
            unsafe { libc::_exit(127) }
        }

        io::error(&format!("{}: {}", name, io::strerror(error)));
        unsafe { libc::_exit(126) }
    }

    /// Finds a command in PATH. Returns its path.
    pub fn find_in_path(&self, name: &[u8]) -> Option<Vec<u8>> {
        for candidate in self.path_candidates(name) {
            if is_executable_file(&candidate) {
                return Some(candidate);
            }
        }

        None
    }

    /// Returns `dir/name` for each directory in PATH.
    fn path_candidates(&self, name: &[u8]) -> Vec<Vec<u8>> {
        let path = self.get_var("PATH").unwrap_or(b"/usr/bin:/bin");
        let mut candidates = Vec::new();
        for dir in io::split(path, b':') {
            // An empty entry means the current directory.
            let mut candidate = dir.to_vec();
            if candidate.is_empty() {
                candidate.push(b'.');
            }

            candidate.push(b'/');
            candidate.extend_from_slice(name);
            candidates.push(candidate);
        }

        candidates
    }
}

/// Calls execve(2). Returns errno on failure.
fn execve(path: &[u8], args: &[CString], env: &[CString]) -> i32 {
    let path = to_cstring(path);
    let mut argv = Vec::new();
    for arg in args {
        argv.push(arg.as_ptr());
    }

    argv.push(std::ptr::null());

    let mut envp = Vec::new();
    for entry in env {
        envp.push(entry.as_ptr());
    }

    envp.push(std::ptr::null());
    unsafe {
        libc::execve(path.as_ptr(), argv.as_ptr(), envp.as_ptr());
    }

    io::last_error().raw_os_error().unwrap_or(libc::ENOENT)
}

pub fn to_cstring(bytes: &[u8]) -> CString {
    // NUL bytes cannot be passed; truncate at the first one.
    let mut end = bytes.len();
    for (i, b) in bytes.iter().enumerate() {
        if *b == 0 {
            end = i;
            break;
        }
    }

    CString::new(&bytes[..end]).unwrap()
}

pub fn is_executable_file(path: &[u8]) -> bool {
    use std::os::unix::fs::PermissionsExt;

    let Ok(meta) = std::fs::metadata(std::ffi::OsStr::from_bytes(path)) else {
        return false;
    };

    meta.is_file() && meta.permissions().mode() & 0o111 != 0
}
