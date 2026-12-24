//! `read [-rs] [-d delim] [-n count] [-p prompt] [-t timeout] name...`
//!
//! `-d` is POSIX 2024. `-n`, `-p`, `-s`, and `-t` are from Bash.
use std::os::fd::BorrowedFd;
use std::str;
use std::time::Duration;
use std::time::Instant;

use nix::sys::termios::LocalFlags;
use nix::sys::termios::SetArg;
use nix::sys::termios::SpecialCharacterIndices;
use nix::sys::termios::Termios;
use nix::sys::termios::tcgetattr;
use nix::sys::termios::tcsetattr;

use super::error;
use super::invalid_option;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io;
use crate::pattern;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::shell::VarError;
use crate::word::is_name;

/// A character of the input line (up to 4 bytes of UTF-8). Characters
/// escaped by a backslash are not used as field delimiters.
#[derive(Clone, Copy)]
struct Char {
    bytes: [u8; 4],
    len: usize,
    escaped: bool,
}

impl Char {
    fn as_bytes(&self) -> &[u8] {
        &self.bytes[..self.len]
    }
}

/// Appends a byte, joining UTF-8 continuation bytes to the previous
/// character.
fn push_byte(chars: &mut Vec<Char>, byte: u8, escaped: bool) {
    if (byte & 0xc0) == 0x80
        && let Some(last) = chars.last_mut()
        && last.len < pattern::char_len(&last.bytes)
    {
        last.bytes[last.len] = byte;
        last.len += 1;
        return;
    }

    chars.push(Char {
        bytes: [byte, 0, 0, 0],
        len: 1,
        escaped,
    });
}

/// Returns true if the character is in IFS (as a whole character).
fn is_delim(c: Char, ifs: &[u8]) -> bool {
    if c.escaped {
        return false;
    }

    let mut i = 0;
    while i < ifs.len() {
        let len = pattern::char_len(&ifs[i..]);
        if &ifs[i..i + len] == c.as_bytes() {
            return true;
        }

        i += len;
    }

    false
}

fn is_ws_delim(c: Char, ifs: &[u8]) -> bool {
    is_delim(c, ifs) && c.len == 1 && matches!(c.bytes[0], b' ' | b'\t' | b'\n')
}

fn to_bytes(chars: &[Char]) -> Vec<u8> {
    let mut bytes = Vec::new();
    for c in chars {
        bytes.extend_from_slice(c.as_bytes());
    }

    bytes
}

/// The exit status on a timeout: 128 + SIGALRM, as in Bash.
const TIMEOUT_STATUS: i32 = 142;

struct Options {
    /// `-r`: backslashes are not special.
    raw: bool,
    /// `-d`: the byte that ends the input.
    delimiter: u8,
    /// `-n`: the maximum number of characters to read.
    max_chars: Option<usize>,
    /// `-s`: don't echo the input on a terminal.
    silent: bool,
    /// `-p`: printed to stderr before reading from a terminal.
    prompt: Option<Vec<u8>>,
    /// `-t`: how long to wait for the whole input.
    timeout: Option<Duration>,
}

/// How reading the input ended.
enum End {
    /// The delimiter, or `-n` characters.
    Complete,
    Eof,
    Timeout,
}

/// The result of waiting for a byte.
enum Next {
    Byte(u8),
    Eof,
    Timeout,
}

/// Changes the terminal modes for `-s` and `-n`. They're restored on drop.
struct TerminalModes {
    original: Termios,
}

impl TerminalModes {
    /// Returns None if stdin is not a terminal or nothing needs to change.
    fn set(no_echo: bool, no_canonical: bool) -> Option<TerminalModes> {
        if !no_echo && !no_canonical {
            return None;
        }

        // SAFETY: stdin outlives this short-lived borrow.
        let stdin = unsafe { BorrowedFd::borrow_raw(0) };
        let Ok(original) = tcgetattr(stdin) else {
            return None;
        };

        let mut modes = original.clone();
        if no_echo {
            modes.local_flags.remove(LocalFlags::ECHO);
        }

        // Without ICANON, each byte is available without waiting for Enter.
        if no_canonical {
            modes.local_flags.remove(LocalFlags::ICANON);
            modes.control_chars[SpecialCharacterIndices::VMIN as usize] = 1;
            modes.control_chars[SpecialCharacterIndices::VTIME as usize] = 0;
        }

        if tcsetattr(stdin, SetArg::TCSADRAIN, &modes).is_err() {
            return None;
        }

        Some(TerminalModes { original })
    }
}

impl Drop for TerminalModes {
    fn drop(&mut self) {
        // SAFETY: stdin outlives this short-lived borrow.
        let stdin = unsafe { BorrowedFd::borrow_raw(0) };
        let _ = tcsetattr(stdin, SetArg::TCSADRAIN, &self.original);
    }
}

/// Reads a byte from stdin, waiting until the deadline if there is one.
fn next_byte(deadline: Option<Instant>) -> Next {
    // Wait for input. A signal interrupting the wait is not a timeout, so
    // loop until the deadline.
    if let Some(deadline) = deadline {
        loop {
            let now = Instant::now();
            if now >= deadline {
                return Next::Timeout;
            }

            // Round up so that we don't wake up just before the deadline.
            let remaining = (deadline - now).as_millis() + 1;
            let timeout_ms = remaining.min(i32::MAX as u128) as i32;
            if io::wait_readable(0, timeout_ms) {
                break;
            }
        }
    }

    match io::read_byte(0) {
        Some(byte) => Next::Byte(byte),
        None => Next::Eof,
    }
}

/// Returns true if `chars` has `count` complete characters.
fn has_chars(chars: &[Char], count: usize) -> bool {
    let Some(last) = chars.last() else {
        return count == 0;
    };

    chars.len() >= count && last.len == pattern::char_len(&last.bytes)
}

/// Reads the input up to the delimiter. Without -r, a backslash escapes the
/// next character and a backslash-newline continues the line.
fn read_input(opts: &Options) -> (Vec<Char>, End) {
    let mut deadline = None;
    if let Some(timeout) = opts.timeout {
        deadline = Some(Instant::now() + timeout);
    }

    let mut chars = Vec::new();
    let mut after_backslash = false;
    loop {
        if let Some(count) = opts.max_chars
            && has_chars(&chars, count)
        {
            return (chars, End::Complete);
        }

        let byte = match next_byte(deadline) {
            Next::Byte(byte) => byte,
            Next::Eof => return (chars, End::Eof),
            Next::Timeout => return (chars, End::Timeout),
        };

        // Backslash-newline is a line continuation even with -d.
        if after_backslash {
            after_backslash = false;
            if byte != b'\n' {
                push_byte(&mut chars, byte, true);
            }

            continue;
        }

        if byte == opts.delimiter {
            return (chars, End::Complete);
        }

        if byte == b'\\' && !opts.raw {
            after_backslash = true;
            continue;
        }

        push_byte(&mut chars, byte, false);
    }
}

/// Splits the input into fields: the last variable gets the rest of the
/// line.
fn assign_fields(shell: &mut Shell, names: &[&str], chars: &[Char]) -> Result<(), VarError> {
    let ifs = shell.ifs().to_vec();
    let mut pos = 0;
    while pos < chars.len() && is_ws_delim(chars[pos], &ifs) {
        pos += 1;
    }

    for (index, name) in names.iter().enumerate() {
        let value = if index + 1 == names.len() {
            let mut end = chars.len();
            while end > pos && is_ws_delim(chars[end - 1], &ifs) {
                end -= 1;
            }

            // A lone trailing delimiter after a single field is dropped:
            // `a b ,` with IFS=' ,' reads `b`, but `b,c,` is kept as is.
            let mut field_end = pos;
            while field_end < end && !is_delim(chars[field_end], &ifs) {
                field_end += 1;
            }

            let mut i = field_end;
            while i < end && is_ws_delim(chars[i], &ifs) {
                i += 1;
            }

            if i < end && is_delim(chars[i], &ifs) {
                i += 1;
            }

            if i == end {
                end = field_end;
            }

            to_bytes(&chars[pos..end])
        } else {
            let start = pos;
            while pos < chars.len() && !is_delim(chars[pos], &ifs) {
                pos += 1;
            }

            let value = to_bytes(&chars[start..pos]);

            // Skip the delimiter: IFS whitespace around at most one other
            // IFS character.
            while pos < chars.len() && is_ws_delim(chars[pos], &ifs) {
                pos += 1;
            }

            if pos < chars.len() && is_delim(chars[pos], &ifs) {
                pos += 1;
                while pos < chars.len() && is_ws_delim(chars[pos], &ifs) {
                    pos += 1;
                }
            }

            value
        };

        shell.set_var(name, value)?;
    }

    Ok(())
}

/// Parses a count for `-n`.
fn parse_count(arg: &[u8]) -> Option<usize> {
    let text = str::from_utf8(arg).ok()?;
    text.parse::<usize>().ok()
}

/// Parses a timeout in seconds, possibly with a fraction like `0.5`.
fn parse_timeout(arg: &[u8]) -> Option<Duration> {
    let text = str::from_utf8(arg).ok()?;
    let seconds = text.parse::<f64>().ok()?;
    Duration::try_from_secs_f64(seconds).ok()
}

pub fn read(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // Options.
    let mut opts = Options {
        raw: false,
        delimiter: b'\n',
        max_chars: None,
        silent: false,
        prompt: None,
        timeout: None,
    };

    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        if opt == Opt::Minus(b'r') {
            opts.raw = true;
            continue;
        }

        if opt == Opt::Minus(b's') {
            opts.silent = true;
            continue;
        }

        if !matches!(opt, Opt::Minus(b'd' | b'n' | b'p' | b't')) {
            return Ok(invalid_option("read", opt));
        }

        let Some(arg) = parser.option_argument() else {
            error("read", format_args!("{}: missing option argument", opt));
            return Ok(2);
        };

        match opt {
            // An empty delimiter means the NUL byte.
            Opt::Minus(b'd') => match arg.len() {
                0 => opts.delimiter = 0,
                1 => opts.delimiter = arg[0],
                _ => {
                    error("read", format_args!("{}: invalid delimiter", io::Utf8Lossy(arg)));
                    return Ok(2);
                }
            },
            Opt::Minus(b'n') => {
                let Some(count) = parse_count(arg) else {
                    error("read", format_args!("{}: invalid count", io::Utf8Lossy(arg)));
                    return Ok(2);
                };

                opts.max_chars = Some(count);
            }
            Opt::Minus(b'p') => opts.prompt = Some(arg.to_vec()),
            _ => {
                let Some(timeout) = parse_timeout(arg) else {
                    error("read", format_args!("{}: invalid timeout", io::Utf8Lossy(arg)));
                    return Ok(2);
                };

                opts.timeout = Some(timeout);
            }
        }
    }

    let mut names = Vec::new();
    for name in parser.operands() {
        let Ok(name_str) = str::from_utf8(name) else {
            error(
                "read",
                format_args!("{}: invalid variable name", io::Utf8Lossy(name)),
            );
            return Ok(2);
        };

        if !is_name(name) {
            error("read", format_args!("{}: invalid variable name", name_str));
            return Ok(2);
        }

        names.push(name_str);
    }

    if names.is_empty() {
        error("read", "missing variable name");
        return Ok(2);
    }

    // `-t 0` only checks whether input is available, as in Bash.
    if opts.timeout == Some(Duration::ZERO) {
        return Ok(if io::wait_readable(0, 0) { 0 } else { 1 });
    }

    // Do this before the prompt, so that an answer typed as soon as it appears
    // is not echoed.
    let modes = TerminalModes::set(opts.silent, opts.max_chars.is_some());

    // The prompt is only for a user at a terminal.
    if let Some(prompt) = &opts.prompt
        && unsafe { libc::isatty(0) } == 1
    {
        io::write_all(2, prompt);
    }

    let (chars, end) = read_input(&opts);
    drop(modes);

    // Partial input is assigned even on EOF or a timeout.
    if let Err(err) = assign_fields(shell, &names, &chars) {
        error("read", err);
        return Ok(2);
    }

    let status = match end {
        End::Complete => 0,
        End::Eof => 1,
        End::Timeout => TIMEOUT_STATUS,
    };

    Ok(status)
}
