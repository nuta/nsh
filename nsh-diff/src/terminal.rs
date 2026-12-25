//! The terminal: raw mode, input, window size, and signals.
use std::io;
use std::io::ErrorKind;
use std::mem;
use std::panic;
use std::sync::OnceLock;
use std::sync::atomic::AtomicBool;
use std::sync::atomic::AtomicI32;
use std::sync::atomic::Ordering;

/// Use the alternate screen, hide the cursor, and report the mouse wheel.
const ENTER: &[u8] = b"\x1b[?1049h\x1b[?25l\x1b[?1000h\x1b[?1006h";
const LEAVE: &[u8] = b"\x1b[?2026l\x1b[0m\x1b[r\x1b[?1006l\x1b[?1000l\x1b[?25h\x1b[?1049l";

/// The original terminal mode.
static ORIGINAL: OnceLock<libc::termios> = OnceLock::new();

/// Whether the terminal needs to be restored.
static ACTIVE: AtomicBool = AtomicBool::new(false);

/// Signal handlers write to this pipe to wake up `poll`.
static SIGNAL_PIPE: AtomicI32 = AtomicI32::new(-1);

static RESIZED: AtomicBool = AtomicBool::new(false);

/// The signal which asked us to exit, or 0.
static TERMINATED_BY: AtomicI32 = AtomicI32::new(0);

pub enum Wake {
    Input,
    Signal,
    Timeout,
}

/// Restores the terminal on drop.
pub struct Terminal {
    signal_fd: i32,
}

impl Terminal {
    pub fn open() -> io::Result<Terminal> {
        let mut original: libc::termios = unsafe { mem::zeroed() };
        if unsafe { libc::tcgetattr(0, &mut original) } < 0 {
            return Err(io::Error::last_os_error());
        }

        let _ = ORIGINAL.set(original);

        // Prepare the pipe before the signal handlers which use it.
        let mut fds = [0; 2];
        if unsafe { libc::pipe(fds.as_mut_ptr()) } < 0 {
            return Err(io::Error::last_os_error());
        }

        for fd in fds {
            unsafe {
                libc::fcntl(fd, libc::F_SETFL, libc::O_NONBLOCK);
                libc::fcntl(fd, libc::F_SETFD, libc::FD_CLOEXEC);
            }
        }

        SIGNAL_PIPE.store(fds[1], Ordering::SeqCst);
        for signal in [libc::SIGWINCH, libc::SIGINT, libc::SIGTERM, libc::SIGHUP] {
            unsafe {
                libc::signal(
                    signal,
                    Terminal::on_signal as *const () as libc::sighandler_t,
                );
            }
        }

        // Show the panic message on the normal screen. We cannot rely on drop
        // because release builds abort on panic.
        let default_hook = panic::take_hook();
        panic::set_hook(Box::new(move |info| {
            Terminal::restore();
            default_hook(info);
        }));

        let mut raw = original;
        unsafe { libc::cfmakeraw(&mut raw) };
        ACTIVE.store(true, Ordering::SeqCst);
        if unsafe { libc::tcsetattr(0, libc::TCSAFLUSH, &raw) } < 0 {
            return Err(io::Error::last_os_error());
        }

        Terminal::write(ENTER);
        Ok(Terminal { signal_fd: fds[0] })
    }

    /// Waits for input or a signal, forever if `timeout_ms` is negative.
    pub fn wait(&self, timeout_ms: i32) -> Wake {
        let mut pollfds = [
            libc::pollfd {
                fd: self.signal_fd,
                events: libc::POLLIN,
                revents: 0,
            },
            libc::pollfd {
                fd: 0,
                events: libc::POLLIN,
                revents: 0,
            },
        ];

        // Interrupted by a signal. The next call finds it in the pipe.
        if unsafe { libc::poll(pollfds.as_mut_ptr(), 2, timeout_ms) } < 0 {
            return Wake::Signal;
        }

        if pollfds[0].revents != 0 {
            let mut buf = [0; 64];
            unsafe { libc::read(self.signal_fd, buf.as_mut_ptr().cast(), buf.len()) };
            return Wake::Signal;
        }

        if pollfds[1].revents != 0 {
            return Wake::Input;
        }

        Wake::Timeout
    }

    /// Reads all pending input. Returns None if the terminal is closed.
    pub fn read(&self) -> Option<Vec<u8>> {
        let mut input = Vec::new();
        loop {
            let mut buf = [0; 4096];
            let n = unsafe { libc::read(0, buf.as_mut_ptr().cast(), buf.len()) };
            if n < 0 && io::Error::last_os_error().kind() == ErrorKind::Interrupted {
                continue;
            }

            if n <= 0 {
                return None;
            }

            input.extend_from_slice(&buf[..n as usize]);
            if !matches!(self.wait(0), Wake::Input) {
                return Some(input);
            }
        }
    }

    /// Returns the number of columns and rows.
    pub fn size(&self) -> (usize, usize) {
        let mut size: libc::winsize = unsafe { mem::zeroed() };
        let result = unsafe { libc::ioctl(1, libc::TIOCGWINSZ, &mut size) };
        if result < 0 || size.ws_col == 0 || size.ws_row == 0 {
            return (80, 24);
        }

        (size.ws_col as usize, size.ws_row as usize)
    }

    /// Returns true if the window was resized since the last call.
    pub fn take_resized(&self) -> bool {
        RESIZED.swap(false, Ordering::SeqCst)
    }

    /// Returns the signal which asked us to exit.
    pub fn terminated_by(&self) -> Option<i32> {
        match TERMINATED_BY.load(Ordering::SeqCst) {
            0 => None,
            signal => Some(signal),
        }
    }

    fn restore() {
        if !ACTIVE.swap(false, Ordering::SeqCst) {
            return;
        }

        Terminal::write(LEAVE);
        if let Some(original) = ORIGINAL.get() {
            unsafe { libc::tcsetattr(0, libc::TCSAFLUSH, original) };
        }
    }

    /// Only async-signal-safe functions are allowed here.
    extern "C" fn on_signal(signal: i32) {
        if signal == libc::SIGWINCH {
            RESIZED.store(true, Ordering::SeqCst);
        } else {
            TERMINATED_BY.store(signal, Ordering::SeqCst);
        }

        let fd = SIGNAL_PIPE.load(Ordering::SeqCst);
        unsafe { libc::write(fd, b"!".as_ptr().cast(), 1) };
    }

    /// Writes to the terminal. Errors are ignored: reading fails too if it is
    /// closed.
    pub fn write(mut bytes: &[u8]) {
        while !bytes.is_empty() {
            let n = unsafe { libc::write(1, bytes.as_ptr().cast(), bytes.len()) };
            if n < 0 {
                if io::Error::last_os_error().kind() == ErrorKind::Interrupted {
                    continue;
                }

                return;
            }

            bytes = &bytes[n as usize..];
        }
    }
}

impl Drop for Terminal {
    fn drop(&mut self) {
        Terminal::restore();
    }
}
