//! `echo`. Like dash, backslash escapes are always interpreted (XSI), and
//! `-n` omits the trailing newline.
use super::write_stdout;
use crate::shell::Shell;
use crate::shell::Unwind;

/// Processes backslash escapes. Returns false if `\c` stopped the output.
pub fn unescape(text: &[u8], output: &mut Vec<u8>, octal_needs_zero: bool) -> bool {
    let mut i = 0;
    while i < text.len() {
        let c = text[i];
        i += 1;
        if c != b'\\' || i == text.len() {
            output.push(c);
            continue;
        }

        let e = text[i];
        i += 1;
        match e {
            b'a' => output.push(7),
            b'b' => output.push(8),
            b'c' => return false,
            b'e' => output.push(27),
            b'f' => output.push(12),
            b'n' => output.push(b'\n'),
            b'r' => output.push(b'\r'),
            b't' => output.push(b'\t'),
            b'v' => output.push(11),
            b'\\' => output.push(b'\\'),
            b'0'..=b'7' => {
                // `\0nnn` (also `\nnn` like dash) in echo and `%b`, and
                // `\nnn` in printf formats.
                let mut value: u32 = 0;
                let mut digits = 0;
                let max_digits = if octal_needs_zero && e == b'0' { 3 } else { 2 };
                if !(octal_needs_zero && e == b'0') {
                    value = (e - b'0') as u32;
                }

                while digits < max_digits && i < text.len() && (b'0'..=b'7').contains(&text[i]) {
                    value = value * 8 + (text[i] - b'0') as u32;
                    i += 1;
                    digits += 1;
                }

                output.push(value as u8);
            }
            _ => {
                output.push(b'\\');
                output.push(e);
            }
        }
    }

    true
}

pub fn echo(_shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut args = &argv[1..];
    let mut newline = true;
    if !args.is_empty() && args[0] == b"-n" {
        newline = false;
        args = &args[1..];
    }

    let mut output = Vec::new();
    for (i, arg) in args.iter().enumerate() {
        if i > 0 {
            output.push(b' ');
        }

        if !unescape(arg, &mut output, true) {
            newline = false;
            break;
        }
    }

    if newline {
        output.push(b'\n');
    }

    if write_stdout(&output).is_err() {
        return Ok(1);
    }

    Ok(0)
}
