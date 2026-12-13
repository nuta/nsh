//! Unbuffered I/O on raw file descriptors.
//!
//! We write directly to file descriptors (instead of Rust's buffered
//! `stdout`) so that output never gets duplicated across `fork`, and so that
//! redirections done with `dup2` are respected.

/// Writes all bytes. Returns false on an error (e.g. a closed pipe).
pub fn write_all(fd: i32, mut bytes: &[u8]) -> bool {
    while !bytes.is_empty() {
        let n = unsafe { libc::write(fd, bytes.as_ptr() as *const libc::c_void, bytes.len()) };
        if n < 0 {
            if last_error().kind() == std::io::ErrorKind::Interrupted {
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
        if n < 0 && last_error().kind() == std::io::ErrorKind::Interrupted {
            continue;
        }

        if n < 0 {
            return 0;
        }

        return n as usize;
    }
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

/// Prints `nsh: <message>` to stderr.
pub fn error(message: &str) {
    let mut line = Vec::new();
    line.extend_from_slice(b"nsh: ");
    line.extend_from_slice(message.as_bytes());
    line.push(b'\n');
    write_all(2, &line);
}

pub fn last_error() -> std::io::Error {
    std::io::Error::last_os_error()
}

/// Returns the error message for errno (without Rust's "(os error N)").
pub fn strerror(errno: i32) -> String {
    let message = unsafe { std::ffi::CStr::from_ptr(libc::strerror(errno)) };
    message.to_string_lossy().into_owned()
}

pub fn strerror_last() -> String {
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
