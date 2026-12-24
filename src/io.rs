//! Unbuffered I/O on raw file descriptors.
//!
//! We write directly to file descriptors (instead of Rust's buffered
//! `stdout`) so that output never gets duplicated across `fork`, and so that
//! redirections done with `dup2` are respected.
use std::ffi::CStr;
use std::fmt;
use std::io::ErrorKind;


/// Writes all bytes. Returns false on an error (e.g. a closed pipe).
pub fn write_all(fd: i32, mut bytes: &[u8]) -> bool {
    while !bytes.is_empty() {
        let n = unsafe { libc::write(fd, bytes.as_ptr() as *const libc::c_void, bytes.len()) };
        if n < 0 {
            if last_error().kind() == ErrorKind::Interrupted {
                continue;
            }

            return false;
        }

        bytes = &bytes[n as usize..];
    }

    true
}

/// Reads into `buf`, retrying on EINTR. Returns the number of bytes read,
/// or 0 at EOF or on an error.
pub fn read(fd: i32, buf: &mut [u8]) -> usize {
    loop {
        let n = unsafe { libc::read(fd, buf.as_mut_ptr() as *mut libc::c_void, buf.len()) };
        if n < 0 && last_error().kind() == ErrorKind::Interrupted {
            continue;
        }

        if n < 0 {
            return 0;
        }

        return n as usize;
    }
}

/// Waits until `fd` has input, for at most `timeout_ms` milliseconds.
/// Returns false on a timeout or if a signal interrupted the wait.
pub fn wait_readable(fd: i32, timeout_ms: i32) -> bool {
    let mut pollfd = libc::pollfd {
        fd,
        events: libc::POLLIN,
        revents: 0,
    };

    let n = unsafe { libc::poll(&mut pollfd, 1, timeout_ms) };
    n > 0
}

/// Reads a single byte so that we never consume more input than needed
/// (e.g. beyond the line). Returns None at EOF or on an error.
pub fn read_byte(fd: i32) -> Option<u8> {
    let mut byte = [0u8];
    if read(fd, &mut byte) == 0 {
        return None;
    }

    Some(byte[0])
}

/// Writes formatted text directly to stderr.
struct StderrWriter;

impl fmt::Write for StderrWriter {
    fn write_str(&mut self, text: &str) -> fmt::Result {
        if write_all(2, text.as_bytes()) {
            Ok(())
        } else {
            Err(fmt::Error)
        }
    }
}

/// Writes formatted text directly to stderr.
pub fn write_fmt(args: fmt::Arguments) {
    use std::fmt::Write;
    let mut stderr = StderrWriter;
    let _ = write!(stderr, "{}", args);
}

/// Prints `nsh: <message>` to stderr.
pub fn error(message: impl fmt::Display) {
    write_fmt(format_args!("nsh: {}\n", message));
}

pub fn last_error() -> std::io::Error {
    std::io::Error::last_os_error()
}

/// Displays bytes as UTF-8, replacing invalid sequences.
#[derive(Clone, Copy)]
pub struct Utf8Lossy<'a>(pub &'a [u8]);

impl fmt::Display for Utf8Lossy<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&String::from_utf8_lossy(self.0))
    }
}

/// Displays an errno as its `strerror` message.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct StrError(i32);

impl fmt::Display for StrError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let message = unsafe { CStr::from_ptr(libc::strerror(self.0)) };
        write!(f, "{}", message.to_string_lossy())
    }
}

/// Returns the error message for errno (without Rust's "(os error N)").
pub fn strerror(errno: i32) -> StrError {
    StrError(errno)
}

pub fn strerror_last() -> StrError {
    strerror(last_error().raw_os_error().unwrap_or(0))
}

/// Splits bytes by a separator.
pub fn split(text: &[u8], separator: u8) -> Vec<&[u8]> {
    let mut pieces = Vec::new();
    let mut start = 0;
    for (i, c) in text.iter().enumerate() {
        if *c == separator {
            pieces.push(&text[start..i]);
            start = i + 1;
        }
    }

    pieces.push(&text[start..]);
    pieces
}
