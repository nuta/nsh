//! Processes: fork, exec, wait, and pipes.
use std::ffi::CString;
use std::ffi::OsStr;
use std::fs;
use std::os::unix::ffi::OsStrExt;
use std::ptr;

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
        io::error(format_args!("fork: {}", io::last_error()));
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
        io::error(format_args!("pipe: {}", io::last_error()));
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
    /// Prepares the state of a forked child process.
    pub fn enter_subshell(&mut self) {
        // Remember the parent's traps for `trap` without operands.
        if self.parent_traps.is_none() {
            self.parent_traps = Some(self.traps.clone());
        }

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

        if self.interactive_signals {
            crate::signal::reset_interactive(&self.traps);
        }

        self.interactive_signals = false;
        self.in_subshell = true;
        self.interactive = false;
        // Keep the jobs to list them, as in `kill $(jobs -p)`.
        self.jobs_inherited = true;
        self.finished_jobs.clear();
    }

    /// Exits a forked child process.
    pub fn exit_child(&mut self, _result: Result<(), Unwind>) -> ! {
        self.run_exit_trap();
        unsafe { libc::_exit(self.status & 0xff) }
    }

    /// Replaces the current process with an external command. Returns only
    /// if it failed, with the exit status.
    pub fn exec_external(&mut self, argv: &[Vec<u8>]) -> i32 {
        let env = self.env();
        let mut args = Vec::new();
        for arg in argv {
            args.push(to_cstring(arg));
        }

        // A name with a slash is a path; otherwise search PATH. An empty
        // name is never found.
        let name = &argv[0];
        let candidates = if name.is_empty() {
            Vec::new()
        } else if name.contains(&b'/') {
            vec![name.clone()]
        } else {
            path_candidates(self.search_path(), name)
        };

        let mut error = libc::ENOENT;
        for candidate in &candidates {
            let errno = execve(candidate, &args, &env);

            // Not an executable format: run it as a shell script.
            if errno == libc::ENOEXEC {
                if is_binary_file(candidate) {
                    let name = io::Utf8Lossy(name);
                    io::error(format_args!("{}: cannot execute binary file", name));
                    return 126;
                }

                let mut script_args = vec![to_cstring(&self.self_exe), to_cstring(candidate)];
                script_args.extend_from_slice(&args[1..]);
                execve(&self.self_exe, &script_args, &env);
            }

            if errno != libc::ENOENT && errno != libc::ENOTDIR {
                error = errno;
            }
        }

        let name = io::Utf8Lossy(name);
        if error == libc::ENOENT {
            io::error(format_args!("{}: command not found", name));
            return 127;
        }

        io::error(format_args!("{}: {}", name, io::strerror(error)));
        126
    }

    /// Finds a command in PATH. Returns its path.
    pub fn find_in_path(&self, name: &[u8]) -> Option<Vec<u8>> {
        find_in_path(self.search_path(), name)
    }

    /// Returns the directories to search commands in.
    fn search_path(&self) -> &[u8] {
        match &self.path_override {
            Some(path) => path.as_slice(),
            None => match self.get_var("PATH") {
                Some(path) => path,
                None => crate::shell::DEFAULT_PATH,
            },
        }
    }
}

/// Finds an executable `name` in the directories of `path` (a PATH value).
/// Returns its path.
pub fn find_in_path(path: &[u8], name: &[u8]) -> Option<Vec<u8>> {
    for candidate in path_candidates(path, name) {
        if is_executable_file(&candidate) {
            return Some(candidate);
        }
    }

    None
}

/// Returns `dir/name` for each directory in `path` (a PATH value).
fn path_candidates(path: &[u8], name: &[u8]) -> Vec<Vec<u8>> {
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

/// Calls execve(2). Returns errno on failure.
fn execve(path: &[u8], args: &[CString], env: &[CString]) -> i32 {
    let path = to_cstring(path);
    let mut argv = Vec::new();
    for arg in args {
        argv.push(arg.as_ptr());
    }

    argv.push(ptr::null());

    let mut envp = Vec::new();
    for entry in env {
        envp.push(entry.as_ptr());
    }

    envp.push(ptr::null());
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

/// Returns true if the file does not look like a shell script: it has a NUL
/// byte in its first line (POSIX 2.9.1.6).
fn is_binary_file(path: &[u8]) -> bool {
    use std::io::Read;

    let Ok(mut file) = fs::File::open(OsStr::from_bytes(path)) else {
        return false;
    };

    let mut head = [0u8; 256];
    let Ok(len) = file.read(&mut head) else {
        return false;
    };

    for c in &head[..len] {
        match c {
            0 => return true,
            b'\n' => return false,
            _ => {}
        }
    }

    false
}

/// Returns true if two paths refer to the same directory.
pub fn is_same_dir(a: &[u8], b: &[u8]) -> bool {
    use std::os::unix::fs::MetadataExt;

    let Ok(a) = fs::metadata(OsStr::from_bytes(a)) else {
        return false;
    };

    let Ok(b) = fs::metadata(OsStr::from_bytes(b)) else {
        return false;
    };

    a.dev() == b.dev() && a.ino() == b.ino()
}

pub fn is_executable_file(path: &[u8]) -> bool {
    use std::os::unix::fs::PermissionsExt;

    let Ok(meta) = fs::metadata(OsStr::from_bytes(path)) else {
        return false;
    };

    meta.is_file() && meta.permissions().mode() & 0o111 != 0
}
