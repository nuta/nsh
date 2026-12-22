//! `umask [-S] [mask]`
use std::str;

use super::error;
use super::invalid_option;
use super::write_stdout;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io::Utf8Lossy;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::word::is_digits;

fn get_umask() -> u32 {
    // There's no way to read the mask without setting it.
    let mask = unsafe { libc::umask(0) };
    unsafe {
        libc::umask(mask);
    }

    mask as u32
}

/// Formats permissions like `u=rwx,g=rx,o=rx`.
fn symbolic(perms: u32) -> String {
    let mut text = String::new();
    for (i, who) in ["u", "g", "o"].iter().enumerate() {
        if i > 0 {
            text.push(',');
        }

        text.push_str(who);
        text.push('=');
        let bits = (perms >> (6 - i * 3)) & 7;
        if bits & 4 != 0 {
            text.push('r');
        }

        if bits & 2 != 0 {
            text.push('w');
        }

        if bits & 1 != 0 {
            text.push('x');
        }
    }

    text
}

/// Applies a symbolic mode like `u+x,go-w` to permissions.
fn apply_symbolic(mode: &str, mut perms: u32) -> Option<u32> {
    // `X` examines the original mode, not permissions changed by earlier clauses.
    let original = perms;
    for clause in mode.split(',') {
        let chars: Vec<char> = clause.chars().collect();
        let mut i = 0;

        // Who: u, g, o, a (default: all).
        let mut who = 0;
        while i < chars.len() && "ugoa".contains(chars[i]) {
            who |= match chars[i] {
                'u' => 0o700,
                'g' => 0o070,
                'o' => 0o007,
                _ => 0o777,
            };
            i += 1;
        }

        if who == 0 {
            who = 0o777;
        }

        // One or more `op perms`.
        if i >= chars.len() {
            return None;
        }

        while i < chars.len() {
            let op = chars[i];
            if !"+-=".contains(op) {
                return None;
            }

            i += 1;
            let mut bits = 0;
            if i < chars.len() && "ugo".contains(chars[i]) {
                // A copy of another class's permissions (e.g. `g=u`).
                let shift = match chars[i] {
                    'u' => 6,
                    'g' => 3,
                    _ => 0,
                };
                bits = ((perms >> shift) & 7) * 0o111;
                i += 1;
            } else {
                while i < chars.len() && "rwxXst".contains(chars[i]) {
                    bits |= match chars[i] {
                        'r' => 0o444,
                        'w' => 0o222,
                        'x' => 0o111,
                        // Execute if anyone can already execute.
                        'X' if original & 0o111 != 0 => 0o111,
                        // Set-ID and sticky bits are not in the mask.
                        _ => 0,
                    };
                    i += 1;
                }
            }

            let bits = bits & who;
            match op {
                '+' => perms |= bits,
                '-' => perms &= !bits,
                _ => perms = (perms & !who) | bits,
            }
        }
    }

    Some(perms)
}

pub fn umask(_shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut symbolic_output = false;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'S') => symbolic_output = true,
            _ => return Ok(invalid_option("umask", opt)),
        }
    }

    let args = parser.operands();

    let mask = get_umask();
    let Some(arg) = args.first() else {
        let text = if symbolic_output {
            format!("{}\n", symbolic(!mask & 0o777))
        } else {
            format!("{:04o}\n", mask)
        };

        let _ = write_stdout(text.as_bytes());
        return Ok(0);
    };

    let Ok(text) = str::from_utf8(arg) else {
        error("umask", format_args!("{}: invalid mask", Utf8Lossy(arg)));
        return Ok(1);
    };

    // An octal number (8 and 9 make it invalid), or a symbolic mode.
    let new_mask = if is_digits(arg) {
        u32::from_str_radix(text, 8).ok()
    } else {
        match apply_symbolic(text, !mask & 0o777) {
            Some(perms) => Some(!perms & 0o777),
            None => None,
        }
    };

    let Some(new_mask) = new_mask else {
        error("umask", format_args!("{}: invalid mask", text));
        return Ok(1);
    };

    unsafe {
        libc::umask(new_mask as libc::mode_t);
    }

    Ok(0)
}
