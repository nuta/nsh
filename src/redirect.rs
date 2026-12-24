//! Redirections (POSIX 2.7).
use std::borrow::Cow;
use std::fmt;
use std::mem;
use std::str;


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
    /// Where its descriptors start in `Shell::saved_fds`. Redirections are
    /// undone in the reverse order, so they are at the end of it.
    start: usize,
}

/// A descriptor to be put back when a redirection is undone.
pub struct SavedFd {
    /// The redirected descriptor.
    fd: i32,
    /// The original copied to a spare fd, or `None` if it was closed.
    copy: Option<i32>,
}

/// A here-document small enough to be written into a pipe at once.
const PIPE_SIZE: usize = 4096;

/// File descriptors at or above this are used to save the originals.
const SAVE_FD_BASE: i32 = 10;

/// An error while applying a redirection.
#[derive(Debug, Clone, PartialEq)]
enum RedirectError {
    /// The error was already reported (e.g. by expansion or `pipe`).
    Reported,
    /// `>&word`: the word isn't a file descriptor number.
    Ambiguous(Vec<u8>),
    /// `>&n`: `n` isn't an open file descriptor.
    BadFd(i32),
    /// Opening the file failed.
    Open(Vec<u8>, io::StrError),
    /// `set -C` would overwrite an existing file.
    Noclobber(Vec<u8>),
}

impl fmt::Display for RedirectError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            RedirectError::Reported => Ok(()),
            RedirectError::Ambiguous(text) => {
                write!(
                    f,
                    "{}: invalid file descriptor (expected a number or -)",
                    io::Utf8Lossy(text)
                )
            }
            RedirectError::BadFd(fd) => write!(f, "{}: file descriptor is not open", fd),
            RedirectError::Open(path, reason) => {
                write!(f, "{}: {}", io::Utf8Lossy(path), reason)
            }
            RedirectError::Noclobber(path) => {
                write!(
                    f,
                    "{}: cannot overwrite existing file (set -C is on)",
                    io::Utf8Lossy(path)
                )
            }
        }
    }
}

impl std::error::Error for RedirectError {}

impl Shell {
    /// Performs redirections. If `save` is set, the original descriptors are
    /// kept to be restored by `restore_redirects`. Prints an error and
    /// returns `Err` on a failure.
    pub fn apply_redirects(
        &mut self,
        redirects: &[Redirect],
        save: bool,
    ) -> Result<RedirectUndo, ()> {
        let undo = RedirectUndo {
            enabled: save,
            start: self.saved_fds.len(),
        };

        for redirect in redirects {
            if let Err(err) = self.apply_redirect(redirect, &undo) {
                match err {
                    RedirectError::Reported => {}
                    err => io::error(err),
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
        for saved in self.saved_fds.drain(undo.start..).rev() {
            match saved.copy {
                Some(copy) => process::move_fd(copy, saved.fd),
                None => process::close(saved.fd),
            }
        }
    }

    /// Keeps the redirections (`exec` without a command).
    pub fn keep_redirects(&mut self, undo: RedirectUndo) {
        for saved in self.saved_fds.drain(undo.start..) {
            if let Some(copy) = saved.copy {
                process::close(copy);
            }
        }
    }

    /// Copies `fd` to a spare fd before it gets redirected. Only the first
    /// redirection of `fd` is saved: in `echo > a > b`, the terminal (not `a`)
    /// must come back.
    fn save_fd(&mut self, fd: i32, undo: &RedirectUndo) {
        self.vacate_fd(fd);
        if !undo.enabled {
            return;
        }

        for saved in &self.saved_fds[undo.start..] {
            if saved.fd == fd {
                return;
            }
        }

        let copy = unsafe { libc::fcntl(fd, libc::F_DUPFD_CLOEXEC, SAVE_FD_BASE) };
        let copy = if copy < 0 { None } else { Some(copy) };
        self.saved_fds.push(SavedFd { fd, copy });
    }

    /// Moves a saved copy out of `fd`, which the script is about to use by
    /// itself like `exec 10>file`.
    fn vacate_fd(&mut self, fd: i32) {
        for saved in &mut self.saved_fds {
            if saved.copy != Some(fd) {
                continue;
            }

            let copy = unsafe { libc::fcntl(fd, libc::F_DUPFD_CLOEXEC, SAVE_FD_BASE) };
            if copy >= 0 {
                process::close(fd);
                saved.copy = Some(copy);
            }
        }
    }

    /// Whether `fd` is a saved copy, which scripts must not see.
    fn is_saved_copy(&self, fd: i32) -> bool {
        for saved in &self.saved_fds {
            if saved.copy == Some(fd) {
                return true;
            }
        }

        false
    }

    fn apply_redirect(
        &mut self,
        redirect: &Redirect,
        undo: &RedirectUndo,
    ) -> Result<(), RedirectError> {
        let default_fd = match redirect.op {
            RedirOp::Input
            | RedirOp::ReadWrite
            | RedirOp::DupInput
            | RedirOp::HereDoc
            | RedirOp::HereString => 0,
            _ => 1,
        };

        let fd = redirect.fd.unwrap_or(default_fd);

        // Here-documents.
        if let RedirTarget::HereDoc(body) = &redirect.target {
            let Ok(text) = self.heredoc_text(body.get()) else {
                return Err(RedirectError::Reported);
            };

            return self.redirect_text(fd, &text, undo);
        }

        let RedirTarget::Word(word) = &redirect.target else {
            unreachable!();
        };

        let Ok(target) = expand::expand_word(self, word) else {
            return Err(RedirectError::Reported);
        };

        // Here-strings: like a here-document with the word and a newline.
        if redirect.op == RedirOp::HereString {
            let mut text = target;
            text.push(b'\n');
            return self.redirect_text(fd, &text, undo);
        }

        // `<&n`, `>&n`, and `>&-`.
        if redirect.op == RedirOp::DupInput || redirect.op == RedirOp::DupOutput {
            if target == b"-" {
                self.save_fd(fd, undo);
                process::close(fd);
                return Ok(());
            }

            let Ok(text) = str::from_utf8(&target) else {
                return Err(RedirectError::Ambiguous(target.to_vec()));
            };

            let Ok(source) = text.parse::<i32>() else {
                return Err(RedirectError::Ambiguous(target.to_vec()));
            };

            let is_open = unsafe { libc::fcntl(source, libc::F_GETFD) } >= 0;
            if !is_open || self.is_saved_copy(source) {
                return Err(RedirectError::BadFd(source));
            }

            self.save_fd(fd, undo);
            if source != fd {
                process::dup2(source, fd);
            }

            return Ok(());
        }

        // Save it before opening: if `fd` is closed, `open` may return the
        // same number, which must not be taken for the original.
        self.save_fd(fd, undo);
        let new_fd = self.open_file(redirect.op, &target)?;
        process::move_fd(new_fd, fd);
        Ok(())
    }

    /// Makes `fd` read `text`, for here-documents and here-strings.
    fn redirect_text(
        &mut self,
        fd: i32,
        text: &[u8],
        undo: &RedirectUndo,
    ) -> Result<(), RedirectError> {
        // Save it before opening, since the new fd may be the same one.
        self.save_fd(fd, undo);
        let new_fd = heredoc_fd(text)?;
        process::move_fd(new_fd, fd);
        Ok(())
    }

    /// Expands a here-document body unless its delimiter was quoted.
    fn heredoc_text<'a>(&mut self, body: Option<&'a Word>) -> Result<Cow<'a, [u8]>, Unwind> {
        let Some(word) = body else {
            return Ok(Cow::Borrowed(b""));
        };

        if let [WordPart::Quoted(text)] = word.parts.as_slice() {
            return Ok(Cow::Borrowed(text));
        }

        Ok(Cow::Owned(expand::expand_quoted(self, word)?))
    }

    fn open_file(&self, op: RedirOp, path: &[u8]) -> Result<i32, RedirectError> {
        let flags = match op {
            RedirOp::Input => libc::O_RDONLY,
            RedirOp::Append => libc::O_WRONLY | libc::O_CREAT | libc::O_APPEND,
            RedirOp::ReadWrite => libc::O_RDWR | libc::O_CREAT,
            _ => libc::O_WRONLY | libc::O_CREAT | libc::O_TRUNC,
        };

        let cpath = process::to_cstring(path);

        // With `set -C`, `>` must not overwrite an existing regular file.
        if op == RedirOp::Output && self.opts.noclobber {
            let fd = unsafe { libc::open(cpath.as_ptr(), flags | libc::O_EXCL, 0o666) };
            if fd >= 0 {
                return Ok(fd);
            }

            // It exists: open it without creating or truncating, and allow
            // only non-regular files like /dev/null. A dangling symlink
            // fails here instead of creating its target.
            let open_flags = flags & !(libc::O_CREAT | libc::O_TRUNC);
            let fd = unsafe { libc::open(cpath.as_ptr(), open_flags) };
            if fd < 0 && io::last_error().raw_os_error() != Some(libc::ENOENT) {
                return Err(RedirectError::Open(path.to_vec(), io::strerror_last()));
            }

            if fd >= 0 && !is_regular_fd(fd) {
                return Ok(fd);
            }

            if fd >= 0 {
                unsafe { libc::close(fd) };
            }

            return Err(RedirectError::Noclobber(path.to_vec()));
        }

        let fd = unsafe { libc::open(cpath.as_ptr(), flags, 0o666) };
        if fd < 0 {
            return Err(RedirectError::Open(path.to_vec(), io::strerror_last()));
        }

        Ok(fd)
    }
}

fn is_regular_fd(fd: i32) -> bool {
    let mut stat: libc::stat = unsafe { mem::zeroed() };
    if unsafe { libc::fstat(fd, &mut stat) } != 0 {
        return false;
    }

    (stat.st_mode & libc::S_IFMT) == libc::S_IFREG
}

/// Returns a file descriptor to read the here-document body from.
fn heredoc_fd(text: &[u8]) -> Result<i32, RedirectError> {
    let Ok((read_fd, write_fd)) = process::pipe() else {
        return Err(RedirectError::Reported);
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
        Err(_) => Err(RedirectError::Reported),
    }
}
