//! Low-level terminal access: raw mode, reading bytes, and window size.
use std::io::ErrorKind;
use std::mem;
use std::os::fd::BorrowedFd;

use nix::sys::termios::InputFlags;
use nix::sys::termios::LocalFlags;
use nix::sys::termios::SetArg;
use nix::sys::termios::SpecialCharacterIndices;
use nix::sys::termios::Termios;
use nix::sys::termios::tcgetattr;
use nix::sys::termios::tcsetattr;

use crate::prompt::OUTPUT_FD;
use crate::signal;

const DEFAULT_COLUMNS: usize = 80;
const DEFAULT_ROWS: usize = 24;

/// Makes the terminal mark pasted text (bracketed paste).
const ENABLE_PASTE: &[u8] = b"\x1b[?2004h";
const DISABLE_PASTE: &[u8] = b"\x1b[?2004l";

/// Puts the terminal in raw mode. The original mode is restored on drop.
pub struct RawMode {
    fd: i32,
    original: Termios,
}

impl RawMode {
    /// Returns None if `fd` is not a terminal.
    pub fn enter(fd: i32) -> Option<RawMode> {
        // SAFETY: the file descriptor outlives this short-lived borrow.
        let borrowed = unsafe { BorrowedFd::borrow_raw(fd) };
        let Ok(original) = tcgetattr(borrowed) else {
            return None;
        };

        // Keep ISIG (so Ctrl-C still raises SIGINT) and OPOST.
        let mut raw = original.clone();
        raw.input_flags
            .remove(InputFlags::ICRNL | InputFlags::INLCR | InputFlags::IGNCR | InputFlags::IXON);
        raw.local_flags
            .remove(LocalFlags::ICANON | LocalFlags::ECHO | LocalFlags::IEXTEN);
        raw.control_chars[SpecialCharacterIndices::VMIN as usize] = 1;
        raw.control_chars[SpecialCharacterIndices::VTIME as usize] = 0;
        if tcsetattr(borrowed, SetArg::TCSADRAIN, &raw).is_err() {
            return None;
        }

        crate::io::write_all(OUTPUT_FD, ENABLE_PASTE);
        Some(RawMode { fd, original })
    }
}

impl Drop for RawMode {
    fn drop(&mut self) {
        crate::io::write_all(OUTPUT_FD, DISABLE_PASTE);

        // SAFETY: the file descriptor outlives this short-lived borrow.
        let borrowed = unsafe { BorrowedFd::borrow_raw(self.fd) };
        let _ = tcsetattr(borrowed, SetArg::TCSADRAIN, &self.original);
    }
}

pub enum Byte {
    Byte(u8),
    Eof,
    /// SIGINT arrived while waiting for input.
    Interrupted,
}

/// Reads one byte, one at a time so that we never consume type-ahead
/// which the commands we run should see.
pub fn read_byte(fd: i32) -> Byte {
    loop {
        let mut byte = [0u8];
        let n = unsafe { libc::read(fd, byte.as_mut_ptr() as *mut libc::c_void, 1) };
        if n == 1 {
            return Byte::Byte(byte[0]);
        }

        if n == 0 {
            return Byte::Eof;
        }

        if crate::io::last_error().kind() != ErrorKind::Interrupted {
            return Byte::Eof;
        }

        // The signal is consumed here: Ctrl-C at the prompt only cancels
        // the line being edited.
        if signal::take(libc::SIGINT) {
            return Byte::Interrupted;
        }
    }
}

/// Waits until `fd` has input, for at most `timeout_ms` milliseconds.
pub fn wait_readable(fd: i32, timeout_ms: i32) -> bool {
    let mut pollfd = libc::pollfd {
        fd,
        events: libc::POLLIN,
        revents: 0,
    };

    let n = unsafe { libc::poll(&mut pollfd, 1, timeout_ms) };
    n > 0
}

/// Which file descriptor `wait_either` found readable.
pub enum Ready {
    Input,
    Other,
    /// Timed out, or interrupted by a signal.
    None,
}

/// Waits until `fd` or `other_fd` is readable, for at most `timeout_ms`
/// milliseconds (forever if negative). `fd` wins if both are. A negative
/// `other_fd` is ignored by poll(2).
pub fn wait_either(fd: i32, other_fd: i32, timeout_ms: i32) -> Ready {
    let mut pollfds = [
        libc::pollfd {
            fd,
            events: libc::POLLIN,
            revents: 0,
        },
        libc::pollfd {
            fd: other_fd,
            events: libc::POLLIN,
            revents: 0,
        },
    ];

    let n = unsafe { libc::poll(pollfds.as_mut_ptr(), 2, timeout_ms) };
    if n <= 0 {
        return Ready::None;
    }

    // Also on POLLHUP or POLLERR: reading tells the end of the input.
    if pollfds[0].revents != 0 {
        return Ready::Input;
    }

    if pollfds[1].revents != 0 {
        return Ready::Other;
    }

    Ready::None
}

/// Returns the number of columns of the terminal on `fd`.
pub fn columns(fd: i32) -> usize {
    let columns = window_size(fd).ws_col as usize;
    if columns == 0 {
        return DEFAULT_COLUMNS;
    }

    columns
}

/// Returns the number of rows of the terminal on `fd`.
pub fn rows(fd: i32) -> usize {
    let rows = window_size(fd).ws_row as usize;
    if rows == 0 {
        return DEFAULT_ROWS;
    }

    rows
}

/// Returns the size of the terminal on `fd`. It is zero if unknown.
fn window_size(fd: i32) -> libc::winsize {
    let mut size: libc::winsize = unsafe { mem::zeroed() };
    let result = unsafe { libc::ioctl(fd, libc::TIOCGWINSZ, &mut size) };
    if result < 0 {
        return unsafe { mem::zeroed() };
    }

    size
}
