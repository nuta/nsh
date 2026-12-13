//! `printf format [args...]`
use super::echo::unescape;
use super::error;
use super::lossy;
use super::out;
use crate::shell::Shell;
use crate::shell::Unwind;

/// A conversion specification like `%-10.3s`.
#[derive(Default)]
struct Spec {
    flags: Vec<u8>,
    width: Option<usize>,
    precision: Option<usize>,
    conversion: u8,
}

struct Args<'a> {
    args: &'a [Vec<u8>],
    next: usize,
    failed: bool,
}

impl Args<'_> {
    fn next_arg(&mut self) -> Option<&[u8]> {
        let arg = self.args.get(self.next)?;
        self.next += 1;
        Some(arg)
    }

    fn next_string(&mut self) -> Vec<u8> {
        match self.next_arg() {
            Some(arg) => arg.to_vec(),
            None => Vec::new(),
        }
    }

    /// Parses a numeric argument. `'c` is the character code of `c`.
    fn next_number(&mut self) -> i64 {
        let Some(arg) = self.next_arg() else {
            return 0;
        };

        if arg.len() >= 2 && (arg[0] == b'\'' || arg[0] == b'"') {
            return arg[1] as i64;
        }

        let text = lossy(arg);
        match crate::arith::parse_number(&text) {
            Ok(value) => value,
            Err(_) => {
                error(b"printf", &format!("{}: invalid number", text));
                self.failed = true;
                0
            }
        }
    }

    fn next_float(&mut self) -> f64 {
        let Some(arg) = self.next_arg() else {
            return 0.0;
        };

        let text = lossy(arg);
        match text.trim().parse::<f64>() {
            Ok(value) => value,
            Err(_) => {
                error(b"printf", &format!("{}: invalid number", text));
                self.failed = true;
                0.0
            }
        }
    }
}

pub fn printf(_shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut start = 1;
    if argv.len() > 1 && argv[1] == b"--" {
        start = 2;
    }

    let Some(format) = argv.get(start) else {
        error(b"printf", "usage: printf format [arg...]");
        return Ok(2);
    };

    let mut args = Args {
        args: &argv[start + 1..],
        next: 0,
        failed: false,
    };

    // The format is reused as long as it consumes arguments.
    let mut output = Vec::new();
    loop {
        let before = args.next;
        if !format_once(format, &mut args, &mut output) {
            break;
        }

        if args.next >= args.args.len() || args.next == before {
            break;
        }
    }

    if !out(&output) || args.failed {
        return Ok(1);
    }

    Ok(0)
}

/// Formats once. Returns false if `\c` stopped the output.
fn format_once(format: &[u8], args: &mut Args, output: &mut Vec<u8>) -> bool {
    let mut i = 0;
    while i < format.len() {
        let c = format[i];

        // Backslash escapes in the format.
        if c == b'\\' && i + 1 < format.len() {
            let mut end = i + 2;
            if (b'0'..=b'7').contains(&format[i + 1]) {
                while end < format.len() && end < i + 4 && (b'0'..=b'7').contains(&format[end]) {
                    end += 1;
                }
            }

            unescape(&format[i..end], output, false);
            i = end;
            continue;
        }

        if c != b'%' || i + 1 >= format.len() {
            output.push(c);
            i += 1;
            continue;
        }

        if format[i + 1] == b'%' {
            output.push(b'%');
            i += 2;
            continue;
        }

        // Parse `%[flags][width][.precision]conversion`.
        i += 1;
        let mut spec = Spec::default();
        while i < format.len() && b"-+ #0".contains(&format[i]) {
            spec.flags.push(format[i]);
            i += 1;
        }

        spec.width = parse_field(format, &mut i, args);
        if i < format.len() && format[i] == b'.' {
            i += 1;
            spec.precision = Some(parse_field(format, &mut i, args).unwrap_or(0));
        }

        if i >= format.len() {
            break;
        }

        spec.conversion = format[i];
        i += 1;
        if !spec.convert(args, output) {
            return false;
        }
    }

    true
}

/// Parses a width or precision: digits or `*` (taken from the arguments).
fn parse_field(format: &[u8], i: &mut usize, args: &mut Args) -> Option<usize> {
    if *i < format.len() && format[*i] == b'*' {
        *i += 1;
        return Some(args.next_number().max(0) as usize);
    }

    let start = *i;
    while *i < format.len() && format[*i].is_ascii_digit() {
        *i += 1;
    }

    if *i == start {
        return None;
    }

    lossy(&format[start..*i]).parse().ok()
}

impl Spec {
    /// Formats one conversion. Returns false if `%b` hit `\c`.
    fn convert(&self, args: &mut Args, output: &mut Vec<u8>) -> bool {
        let mut keep_going = true;
        let body: Vec<u8> = match self.conversion {
            b's' => {
                let mut text = args.next_string();
                if let Some(precision) = self.precision {
                    text.truncate(precision);
                }

                text
            }
            b'b' => {
                let arg = args.next_string();
                let mut text = Vec::new();
                keep_going = unescape(&arg, &mut text, true);
                if let Some(precision) = self.precision {
                    text.truncate(precision);
                }

                text
            }
            b'c' => {
                let arg = args.next_string();
                match arg.first() {
                    Some(c) => vec![*c],
                    None => Vec::new(),
                }
            }
            b'd' | b'i' => self.format_signed(args.next_number()).into_bytes(),
            b'u' | b'o' | b'x' | b'X' => self.format_unsigned(args.next_number()).into_bytes(),
            b'f' | b'F' | b'e' | b'E' | b'g' | b'G' => {
                self.format_float(args.next_float()).into_bytes()
            }
            other => {
                error(b"printf", &format!("%{}: invalid directive", other as char));
                args.failed = true;
                return true;
            }
        };

        self.pad(&body, output);
        keep_going
    }

    /// Pads to the field width.
    fn pad(&self, body: &[u8], output: &mut Vec<u8>) {
        let width = self.width.unwrap_or(0);
        let numeric = b"diuoxXfFeEgG".contains(&self.conversion);
        let left = self.flags.contains(&b'-');
        let zero = self.flags.contains(&b'0') && !left && numeric;

        if body.len() >= width {
            output.extend_from_slice(body);
            return;
        }

        let fill = width - body.len();
        if left {
            output.extend_from_slice(body);
            output.resize(output.len() + fill, b' ');
            return;
        }

        if zero {
            // Zeros go after the sign.
            let mut body = body;
            if !body.is_empty() && (body[0] == b'-' || body[0] == b'+' || body[0] == b' ') {
                output.push(body[0]);
                body = &body[1..];
            }

            output.resize(output.len() + fill, b'0');
            output.extend_from_slice(body);
            return;
        }

        output.resize(output.len() + fill, b' ');
        output.extend_from_slice(body);
    }

    fn sign_prefix(&self, negative: bool) -> &'static str {
        if negative {
            "-"
        } else if self.flags.contains(&b'+') {
            "+"
        } else if self.flags.contains(&b' ') {
            " "
        } else {
            ""
        }
    }

    fn format_signed(&self, value: i64) -> String {
        let mut digits = value.unsigned_abs().to_string();
        if let Some(precision) = self.precision {
            while digits.len() < precision {
                digits.insert(0, '0');
            }
        }

        format!("{}{}", self.sign_prefix(value < 0), digits)
    }

    fn format_unsigned(&self, value: i64) -> String {
        let value = value as u64;
        let alternate = self.flags.contains(&b'#');
        let (mut digits, prefix) = match self.conversion {
            b'o' => (format!("{:o}", value), if alternate { "0" } else { "" }),
            b'x' => (
                format!("{:x}", value),
                if alternate && value != 0 { "0x" } else { "" },
            ),
            b'X' => (
                format!("{:X}", value),
                if alternate && value != 0 { "0X" } else { "" },
            ),
            _ => (value.to_string(), ""),
        };

        if let Some(precision) = self.precision {
            while digits.len() < precision {
                digits.insert(0, '0');
            }
        }

        format!("{}{}", prefix, digits)
    }

    fn format_float(&self, value: f64) -> String {
        let precision = self.precision.unwrap_or(6);
        let sign = self.sign_prefix(value.is_sign_negative() && value != 0.0);
        let value = value.abs();
        let body = match self.conversion {
            b'f' | b'F' => format!("{:.*}", precision, value),
            b'e' | b'E' => format_exp(value, precision),
            _ => {
                // %g: use %e if the exponent is small or large, and drop
                // trailing zeros.
                let precision = precision.max(1);
                let exponent = if value == 0.0 {
                    0
                } else {
                    value.log10().floor() as i32
                };
                let text = if exponent < -4 || exponent >= precision as i32 {
                    format_exp(value, precision - 1)
                } else {
                    let decimals = (precision as i32 - 1 - exponent).max(0) as usize;
                    format!("{:.*}", decimals, value)
                };

                trim_zeros(&text)
            }
        };

        let body = if self.conversion.is_ascii_uppercase() {
            body.to_uppercase()
        } else {
            body
        };

        format!("{}{}", sign, body)
    }
}

/// Formats like C's `%e`: `1.500000e+00`.
fn format_exp(value: f64, precision: usize) -> String {
    let text = format!("{:.*e}", precision, value);
    let Some((mantissa, exponent)) = text.split_once('e') else {
        return text;
    };

    let exponent: i32 = exponent.parse().unwrap_or(0);
    let sign = if exponent < 0 { '-' } else { '+' };
    format!("{}e{}{:02}", mantissa, sign, exponent.abs())
}

/// Removes trailing zeros after the decimal point (for `%g`).
fn trim_zeros(text: &str) -> String {
    let (mantissa, exponent) = match text.find('e') {
        Some(pos) => (&text[..pos], &text[pos..]),
        None => (text, ""),
    };

    let mut mantissa = mantissa.to_string();
    if mantissa.contains('.') {
        while mantissa.ends_with('0') {
            mantissa.pop();
        }

        if mantissa.ends_with('.') {
            mantissa.pop();
        }
    }

    format!("{}{}", mantissa, exponent)
}
