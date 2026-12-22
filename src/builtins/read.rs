//! `read [-r] [name...]`
use std::str;

use super::error;
use super::invalid_option;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io;
use crate::pattern;
use crate::shell::Shell;
use crate::shell::Unwind;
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

pub fn read(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // Options.
    let mut raw = false;
    let mut delimiter = b'\n';
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'r') => raw = true,
            Opt::Minus(b'd') => {
                let Some(arg) = parser.option_argument() else {
                    error("read", "-d: missing option argument");
                    return Ok(2);
                };

                // An empty delimiter means the NUL byte.
                match arg.len() {
                    0 => delimiter = 0,
                    1 => delimiter = arg[0],
                    _ => {
                        error(
                            "read",
                            format_args!("{}: invalid delimiter", io::Utf8Lossy(arg)),
                        );
                        return Ok(2);
                    }
                }
            }
            _ => return Ok(invalid_option("read", opt)),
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

    // Read a line. Without -r, a backslash escapes the next character and
    // a backslash-newline continues the line.
    let mut chars = Vec::new();
    let mut eof = false;
    loop {
        let Some(byte) = io::read_byte(0) else {
            eof = true;
            break;
        };

        if byte == delimiter {
            break;
        }

        if byte == b'\\' && !raw {
            let Some(next) = io::read_byte(0) else {
                eof = true;
                break;
            };

            // Backslash-newline is a line continuation even with -d.
            if next != b'\n' {
                push_byte(&mut chars, next, true);
            }

            continue;
        }

        push_byte(&mut chars, byte, false);
    }

    // Split into fields: the last variable gets the rest of the line.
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

        if let Err(err) = shell.set_var(name, value) {
            error("read", err);
            return Ok(2);
        }
    }

    Ok(if eof { 1 } else { 0 })
}
