//! `test` and `[`.
use std::os::unix::ffi::OsStrExt;
use std::os::unix::fs::FileTypeExt;
use std::os::unix::fs::MetadataExt;

use super::error;
use super::lossy;
use crate::process::to_cstring;
use crate::shell::Shell;
use crate::shell::Unwind;

pub fn test(_shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut args: Vec<&[u8]> = Vec::new();
    for arg in &argv[1..] {
        args.push(arg);
    }

    // `[` requires the closing `]`.
    if argv[0] == b"[" {
        if args.last() != Some(&&b"]"[..]) {
            error(b"[", "missing `]'");
            return Ok(2);
        }

        args.pop();
    }

    match evaluate(&args) {
        Ok(true) => Ok(0),
        Ok(false) => Ok(1),
        Err(message) => {
            error(&argv[0], &message);
            Ok(2)
        }
    }
}

/// Evaluates by the number of arguments as POSIX specifies, falling back
/// to a recursive descent parser for longer expressions.
fn evaluate(args: &[&[u8]]) -> Result<bool, String> {
    match args.len() {
        0 => Ok(false),
        1 => Ok(!args[0].is_empty()),
        2 => {
            if args[0] == b"!" {
                return Ok(args[1].is_empty());
            }

            unary(args[0], args[1])
        }
        3 => {
            if is_binary(args[1]) {
                return binary(args[0], args[1], args[2]);
            }

            if args[0] == b"!" {
                return Ok(!evaluate(&args[1..])?);
            }

            if args[0] == b"(" && args[2] == b")" {
                return Ok(!args[1].is_empty());
            }

            parse_all(args)
        }
        4 => {
            if args[0] == b"!" {
                return Ok(!evaluate(&args[1..])?);
            }

            if args[0] == b"(" && args[3] == b")" {
                return evaluate(&args[1..3]);
            }

            parse_all(args)
        }
        _ => parse_all(args),
    }
}

fn parse_all(args: &[&[u8]]) -> Result<bool, String> {
    let mut parser = Parser { args, pos: 0 };
    let value = parser.or()?;
    if parser.pos < args.len() {
        return Err(format!("{}: unexpected operator", lossy(args[parser.pos])));
    }

    Ok(value)
}

/// expr := and ('-o' and)*, and := not ('-a' not)*,
/// not := '!' not | primary
struct Parser<'a> {
    args: &'a [&'a [u8]],
    pos: usize,
}

impl<'a> Parser<'a> {
    fn peek(&self) -> Option<&'a [u8]> {
        if self.pos < self.args.len() {
            Some(self.args[self.pos])
        } else {
            None
        }
    }

    fn next(&mut self) -> Result<&'a [u8], String> {
        let Some(arg) = self.peek() else {
            return Err("argument expected".to_string());
        };

        self.pos += 1;
        Ok(arg)
    }

    fn or(&mut self) -> Result<bool, String> {
        let mut value = self.and()?;
        while self.peek() == Some(b"-o") {
            self.pos += 1;
            let rhs = self.and()?;
            value = value || rhs;
        }

        Ok(value)
    }

    fn and(&mut self) -> Result<bool, String> {
        let mut value = self.not()?;
        while self.peek() == Some(b"-a") {
            self.pos += 1;
            let rhs = self.not()?;
            value = value && rhs;
        }

        Ok(value)
    }

    fn not(&mut self) -> Result<bool, String> {
        if self.peek() == Some(b"!") {
            self.pos += 1;
            return Ok(!self.not()?);
        }

        self.primary()
    }

    fn primary(&mut self) -> Result<bool, String> {
        let arg = self.next()?;

        // `( expr )`
        if arg == b"(" {
            let value = self.or()?;
            if self.next()? != b")" {
                return Err("missing `)'".to_string());
            }

            return Ok(value);
        }

        // `arg op arg`
        if let Some(op) = self.peek() {
            if is_binary(op) && self.pos + 1 < self.args.len() {
                self.pos += 1;
                let rhs = self.next()?;
                return binary(arg, op, rhs);
            }
        }

        // `-op arg`
        if is_unary(arg) && self.pos < self.args.len() {
            let operand = self.next()?;
            return unary(arg, operand);
        }

        Ok(!arg.is_empty())
    }
}

fn is_unary(op: &[u8]) -> bool {
    op.len() == 2 && op[0] == b'-' && b"bcdefghLnprsStuwxz".contains(&op[1])
}

fn is_binary(op: &[u8]) -> bool {
    matches!(
        op,
        b"=" | b"!="
            | b"<"
            | b">"
            | b"-eq"
            | b"-ne"
            | b"-lt"
            | b"-le"
            | b"-gt"
            | b"-ge"
            | b"-nt"
            | b"-ot"
            | b"-ef"
    )
}

fn metadata(path: &[u8], follow: bool) -> Option<std::fs::Metadata> {
    let path = std::ffi::OsStr::from_bytes(path);
    let meta = if follow {
        std::fs::metadata(path)
    } else {
        std::fs::symlink_metadata(path)
    };

    meta.ok()
}

fn access(path: &[u8], mode: i32) -> bool {
    let path = to_cstring(path);
    unsafe { libc::access(path.as_ptr(), mode) == 0 }
}

fn unary(op: &[u8], operand: &[u8]) -> Result<bool, String> {
    if !is_unary(op) {
        return Err(format!("{}: unary operator expected", lossy(op)));
    }

    let value = match op[1] {
        b'n' => !operand.is_empty(),
        b'z' => operand.is_empty(),
        b't' => {
            let Ok(fd) = lossy(operand).parse::<i32>() else {
                return Ok(false);
            };

            unsafe { libc::isatty(fd) == 1 }
        }
        b'r' => access(operand, libc::R_OK),
        b'w' => access(operand, libc::W_OK),
        b'x' => access(operand, libc::X_OK),
        b'h' | b'L' => match metadata(operand, false) {
            Some(meta) => meta.file_type().is_symlink(),
            None => false,
        },
        c => {
            let Some(meta) = metadata(operand, true) else {
                return Ok(false);
            };

            let file_type = meta.file_type();
            match c {
                b'e' => true,
                b'f' => file_type.is_file(),
                b'd' => file_type.is_dir(),
                b'b' => file_type.is_block_device(),
                b'c' => file_type.is_char_device(),
                b'p' => file_type.is_fifo(),
                b'S' => file_type.is_socket(),
                b's' => meta.len() > 0,
                b'u' => meta.mode() & 0o4000 != 0,
                b'g' => meta.mode() & 0o2000 != 0,
                _ => false,
            }
        }
    };

    Ok(value)
}

fn parse_int(text: &[u8]) -> Result<i64, String> {
    let text = lossy(text);
    match text.trim().parse::<i64>() {
        Ok(value) => Ok(value),
        Err(_) => Err(format!("{}: integer expression expected", text)),
    }
}

fn modified(path: &[u8]) -> Option<(i64, i64)> {
    let meta = metadata(path, true)?;
    Some((meta.mtime(), meta.mtime_nsec()))
}

fn binary(lhs: &[u8], op: &[u8], rhs: &[u8]) -> Result<bool, String> {
    let value = match op {
        b"=" => lhs == rhs,
        b"!=" => lhs != rhs,
        b"<" => lhs < rhs,
        b">" => lhs > rhs,
        b"-eq" => parse_int(lhs)? == parse_int(rhs)?,
        b"-ne" => parse_int(lhs)? != parse_int(rhs)?,
        b"-lt" => parse_int(lhs)? < parse_int(rhs)?,
        b"-le" => parse_int(lhs)? <= parse_int(rhs)?,
        b"-gt" => parse_int(lhs)? > parse_int(rhs)?,
        b"-ge" => parse_int(lhs)? >= parse_int(rhs)?,
        b"-nt" => match (modified(lhs), modified(rhs)) {
            (Some(a), Some(b)) => a > b,
            (Some(_), None) => true,
            _ => false,
        },
        b"-ot" => match (modified(lhs), modified(rhs)) {
            (Some(a), Some(b)) => a < b,
            (None, Some(_)) => true,
            _ => false,
        },
        b"-ef" => match (metadata(lhs, true), metadata(rhs, true)) {
            (Some(a), Some(b)) => a.dev() == b.dev() && a.ino() == b.ino(),
            _ => false,
        },
        _ => return Err(format!("{}: binary operator expected", lossy(op))),
    };

    Ok(value)
}
