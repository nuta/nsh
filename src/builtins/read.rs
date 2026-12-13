//! `read [-r] [name...]`
use super::error;
use super::invalid_option;
use super::lossy;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io;
use crate::shell::Shell;
use crate::shell::Unwind;

/// A byte of the input line. Bytes escaped by a backslash are not used as
/// field delimiters.
#[derive(Clone, Copy)]
struct Char {
    byte: u8,
    escaped: bool,
}

fn is_delim(c: Char, ifs: &[u8]) -> bool {
    !c.escaped && ifs.contains(&c.byte)
}

fn is_ws_delim(c: Char, ifs: &[u8]) -> bool {
    is_delim(c, ifs) && (c.byte == b' ' || c.byte == b'\t' || c.byte == b'\n')
}

fn to_bytes(chars: &[Char]) -> Vec<u8> {
    let mut bytes = Vec::new();
    for c in chars {
        bytes.push(c.byte);
    }

    bytes
}

pub fn read(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // Options.
    let mut raw = false;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'r') => raw = true,
            _ => return Ok(invalid_option(b"read", opt)),
        }
    }

    let mut names = Vec::new();
    for name in parser.operands() {
        names.push(lossy(name));
    }

    if names.is_empty() {
        names.push("REPLY".to_string());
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

        if byte == b'\n' {
            break;
        }

        if byte == b'\\' && !raw {
            let Some(next) = io::read_byte(0) else {
                eof = true;
                break;
            };

            if next != b'\n' {
                chars.push(Char {
                    byte: next,
                    escaped: true,
                });
            }

            continue;
        }

        chars.push(Char {
            byte,
            escaped: false,
        });
    }

    // Split into fields: the last variable gets the rest of the line.
    let ifs = shell.ifs();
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

        if let Err(message) = shell.set_var(name, value) {
            error(b"read", &message);
            return Ok(2);
        }
    }

    Ok(if eof { 1 } else { 0 })
}
