//! Redirections (POSIX 2.7).
use std::os::unix::ffi::OsStrExt;

use crate::ast::RedirOp;
use crate::ast::RedirTarget;
use crate::ast::Redirect;
use crate::expand;
use crate::io;
use crate::process;
use crate::process::Fork;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::word::Word;
use crate::word::WordPart;

/// The shell's original file descriptors, kept while redirections are in
/// effect so that they can be put back afterwards.
///
/// A redirection on a builtin, a function, or a compound command changes the
/// shell's own descriptors, since no child process is forked. For example:
///
/// ```sh
/// echo hello > out.txt   # `echo` is a builtin: runs in the shell itself
/// echo world             # must still go to the terminal
/// ```
///
/// To run the first line, the shell:
///
/// 1. Copies fd 1 (the terminal) to a spare fd, say 10, and records `(1, Some(10))`.
/// 2. Opens `out.txt` and moves it onto fd 1.
/// 3. Runs `echo hello`, which writes to fd 1 (`out.txt`).
/// 4. `restore_redirects` moves fd 10 back onto fd 1 (the terminal again).
///
/// If fd was closed before the redirection (e.g. `3> file` with no fd 3),
/// `(3, None)` is recorded and fd 3 is closed again when restoring.
///
/// `exec > file` uses `keep_redirects` instead to make the redirections
/// permanent, which only closes the copies.
pub struct RedirectUndo {
    /// False in a forked child about to `exec`, which never restores.
    enabled: bool,
    /// (redirected fd, its original copied to a spare fd, or `None` if it
    /// was closed), in the order they were saved.
    saved: Vec<(i32, Option<i32>)>,
}

impl RedirectUndo {
    /// Copies `fd` to a spare fd before it gets redirected. Only the first
    /// redirection of `fd` is saved: in `echo > a > b`, the terminal (not `a`)
    /// must come back.
    fn save(&mut self, fd: i32) {
        if !self.enabled {
            return;
        }

        for (saved_fd, _) in &self.saved {
            if *saved_fd == fd {
                return;
            }
        }

        let copy = unsafe { libc::fcntl(fd, libc::F_DUPFD_CLOEXEC, SAVE_FD_BASE) };
        if copy < 0 {
            self.saved.push((fd, None));
        } else {
            self.saved.push((fd, Some(copy)));
        }
    }
}

/// A here-document small enough to be written into a pipe at once.
const PIPE_SIZE: usize = 4096;

/// File descriptors at or above this are used to save the originals.
const SAVE_FD_BASE: i32 = 10;

impl Shell {
    /// Performs redirections. If `save` is set, the original descriptors are
    /// kept to be restored by `restore_redirects`. Prints an error and
    /// returns `Err` on a failure.
    pub fn apply_redirects(
        &mut self,
        redirects: &[Redirect],
        save: bool,
    ) -> Result<RedirectUndo, ()> {
        let mut undo = RedirectUndo {
            enabled: save,
            saved: Vec::new(),
        };

        for redirect in redirects {
            if let Err(message) = self.apply_redirect(redirect, &mut undo) {
                if !message.is_empty() {
                    io::error(&message);
                }

                self.restore_redirects(undo);
                return Err(());
            }
        }

        Ok(undo)
    }

    /// Undoes the redirections by moving the saved originals back, newest
    /// first.
    pub fn restore_redirects(&mut self, undo: RedirectUndo) {
        for (fd, copy) in undo.saved.into_iter().rev() {
            match copy {
                Some(copy) => process::move_fd(copy, fd),
                None => process::close(fd),
            }
        }
    }

    /// Keeps the redirections (`exec` without a command).
    pub fn keep_redirects(&mut self, undo: RedirectUndo) {
        for (_, copy) in undo.saved {
            if let Some(copy) = copy {
                process::close(copy);
            }
        }
    }

    fn apply_redirect(
        &mut self,
        redirect: &Redirect,
        undo: &mut RedirectUndo,
    ) -> Result<(), String> {
        let default_fd = match redirect.op {
            RedirOp::Input | RedirOp::ReadWrite | RedirOp::DupInput | RedirOp::HereDoc => 0,
            _ => 1,
        };

        let fd = redirect.fd.unwrap_or(default_fd);

        // Here-documents.
        if let RedirTarget::HereDoc(body) = &redirect.target {
            let Ok(text) = self.heredoc_text(body.get()) else {
                return Err(String::new());
            };

            let new_fd = heredoc_fd(&text)?;
            undo.save(fd);
            process::move_fd(new_fd, fd);
            return Ok(());
        }

        let RedirTarget::Word(word) = &redirect.target else {
            unreachable!();
        };

        let Ok(target) = expand::expand_word(self, word) else {
            return Err(String::new());
        };

        // `<&n`, `>&n`, and `>&-`.
        if redirect.op == RedirOp::DupInput || redirect.op == RedirOp::DupOutput {
            if target == b"-" {
                undo.save(fd);
                process::close(fd);
                return Ok(());
            }

            let text = String::from_utf8_lossy(&target).into_owned();
            let Ok(source) = text.parse::<i32>() else {
                return Err(format!("{}: ambiguous redirect", text));
            };

            if unsafe { libc::fcntl(source, libc::F_GETFD) } < 0 {
                return Err(format!("{}: bad file descriptor", source));
            }

            undo.save(fd);
            if source != fd {
                process::dup2(source, fd);
            }

            return Ok(());
        }

        let new_fd = self.open_file(redirect.op, &target)?;
        undo.save(fd);
        process::move_fd(new_fd, fd);
        Ok(())
    }

    /// Expands a here-document body unless its delimiter was quoted.
    fn heredoc_text(&mut self, body: Option<&Word>) -> Result<Vec<u8>, Unwind> {
        let Some(word) = body else {
            return Ok(Vec::new());
        };

        if let [WordPart::Quoted(text)] = word.parts.as_slice() {
            return Ok(text.clone());
        }

        expand::expand_quoted(self, word)
    }

    fn open_file(&self, op: RedirOp, path: &[u8]) -> Result<i32, String> {
        let flags = match op {
            RedirOp::Input => libc::O_RDONLY,
            RedirOp::Append => libc::O_WRONLY | libc::O_CREAT | libc::O_APPEND,
            RedirOp::ReadWrite => libc::O_RDWR | libc::O_CREAT,
            _ => libc::O_WRONLY | libc::O_CREAT | libc::O_TRUNC,
        };

        let cpath = process::to_cstring(path);
        let name = String::from_utf8_lossy(path);

        // With `set -C`, `>` must not overwrite an existing regular file.
        if op == RedirOp::Output && self.opts.noclobber {
            let fd = unsafe { libc::open(cpath.as_ptr(), flags | libc::O_EXCL, 0o666) };
            if fd >= 0 {
                return Ok(fd);
            }

            if is_regular_file(path) {
                return Err(format!("{}: cannot overwrite existing file", name));
            }
        }

        let fd = unsafe { libc::open(cpath.as_ptr(), flags, 0o666) };
        if fd < 0 {
            return Err(format!("{}: {}", name, io::strerror_last()));
        }

        Ok(fd)
    }
}

fn is_regular_file(path: &[u8]) -> bool {
    match std::fs::metadata(std::ffi::OsStr::from_bytes(path)) {
        Ok(meta) => meta.is_file(),
        Err(_) => false,
    }
}

/// Returns a file descriptor to read the here-document body from.
fn heredoc_fd(text: &[u8]) -> Result<i32, String> {
    let Ok((read_fd, write_fd)) = process::pipe() else {
        return Err(String::new());
    };

    // A small body fits in the pipe buffer.
    if text.len() <= PIPE_SIZE {
        io::write_all(write_fd, text);
        process::close(write_fd);
        return Ok(read_fd);
    }

    // Otherwise, write it from a child process.
    match process::fork() {
        Ok(Fork::Child) => {
            process::close(read_fd);
            io::write_all(write_fd, text);
            unsafe { libc::_exit(0) }
        }
        Ok(Fork::Parent(_)) => {
            process::close(write_fd);
            Ok(read_fd)
        }
        Err(_) => Err(String::new()),
    }
}
