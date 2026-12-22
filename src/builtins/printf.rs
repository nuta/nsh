//! `printf format [args...]`
use std::borrow::Cow;
use std::ptr;
use std::str;

use super::echo::unescape;
use super::error;
use super::parse_count;
use super::write_stdout;
use crate::io::Utf8Lossy;
use crate::shell::Shell;
use crate::shell::Unwind;

/// A conversion specification like `%-10.3s`.
#[derive(Default)]
struct Spec {
    flags: Vec<u8>,
    width: Option<usize>,
    precision: Option<usize>,
    conversion: u8,
    /// `%n$`: the 1-based argument operand index.
    arg_index: Option<usize>,
}

struct Args<'a> {
    args: &'a [Vec<u8>],
    next: usize,
    failed: bool,
    /// Argument index where the current format pass starts.
    pass_start: usize,
    /// Highest numbered argument used in the current format pass.
    max_numbered: usize,
    /// The numbered argument for the conversion being formatted.
    positional: Option<usize>,
}

impl<'a> Args<'a> {
    fn next_arg(&mut self) -> Option<&'a [u8]> {
        if let Some(index) = self.positional.take() {
            if index > self.max_numbered {
                self.max_numbered = index;
            }

            let absolute = self.pass_start + index - 1;
            let Some(arg) = self.args.get(absolute) else {
                error("printf", format_args!("argument {} is missing", index));
                self.failed = true;
                return None;
            };

            return Some(arg.as_slice());
        }

        let arg = self.args.get(self.next)?;
        self.next += 1;
        Some(arg)
    }

    fn next_string(&mut self) -> &'a [u8] {
        self.next_arg().unwrap_or_default()
    }

    /// Parses a numeric argument. `'c` is the character code of `c`.
    fn next_number(&mut self) -> i64 {
        let Some(arg) = self.next_arg() else {
            return 0;
        };

        if arg.len() >= 2 && (arg[0] == b'\'' || arg[0] == b'"') {
            return arg[1] as i64;
        }

        // Like strtol: use the valid prefix, but report the rest.
        let (value, used, overflow) = parse_prefix(arg);
        if Self::number_errors(arg, used, overflow) {
            self.failed = true;
        }

        value
    }

    /// Parses an unsigned numeric argument with the full `u64` range.
    fn next_unsigned(&mut self) -> u64 {
        let Some(arg) = self.next_arg() else {
            return 0;
        };

        if arg.len() >= 2 && (arg[0] == b'\'' || arg[0] == b'"') {
            return arg[1] as u64;
        }

        let (value, used, overflow) = parse_unsigned_prefix(arg);
        if Self::number_errors(arg, used, overflow) {
            self.failed = true;
        }

        value
    }

    /// Reports numeric conversion errors shared by signed and unsigned forms.
    fn number_errors(arg: &[u8], used: usize, overflow: bool) -> bool {
        if overflow {
            error(
                "printf",
                format_args!("{}: number out of range", Utf8Lossy(arg)),
            );
            return true;
        }

        if used == 0 && !arg.is_empty() {
            error("printf", format_args!("{}: invalid number", Utf8Lossy(arg)));
            return true;
        }

        if used < arg.len() {
            error("printf", format_args!("{}: invalid number", Utf8Lossy(arg)));
            return true;
        }

        false
    }

    fn next_float(&mut self) -> f64 {
        let Some(arg) = self.next_arg() else {
            return 0.0;
        };

        let cstr = crate::process::to_cstring(arg);
        let mut end: *mut libc::c_char = ptr::null_mut();
        let value = unsafe { libc::strtod(cstr.as_ptr(), &mut end) };
        let used = (end as usize).saturating_sub(cstr.as_ptr() as usize);
        if used == 0 && !arg.is_empty() {
            error("printf", format_args!("{}: invalid number", Utf8Lossy(arg)));
            self.failed = true;
        } else if used < arg.len() {
            error("printf", format_args!("{}: invalid number", Utf8Lossy(arg)));
            self.failed = true;
        }

        value
    }
}

/// Parses the longest numeric prefix of `text` (decimal, octal with `0`,
/// or hex with `0x`). Returns the value clamped to i64, the number of bytes
/// used (0 if there are no digits), and whether it overflowed.
fn parse_prefix(text: &[u8]) -> (i64, usize, bool) {
    // Leading blanks and a sign.
    let mut i = 0;
    while i < text.len() && (text[i] == b' ' || text[i] == b'\t') {
        i += 1;
    }

    let mut negative = false;
    if i < text.len() && (text[i] == b'-' || text[i] == b'+') {
        negative = text[i] == b'-';
        i += 1;
    }

    // The base.
    let mut radix = 10;
    if text[i..].starts_with(b"0x") || text[i..].starts_with(b"0X") {
        if i + 2 < text.len() && text[i + 2].is_ascii_hexdigit() {
            radix = 16;
            i += 2;
        }
    } else if i < text.len() && text[i] == b'0' {
        radix = 8;
    }

    // Digits.
    let start = i;
    let mut value: i128 = 0;
    let mut overflow = false;
    while i < text.len() {
        let Some(digit) = (text[i] as char).to_digit(radix) else {
            break;
        };

        value = value * radix as i128 + digit as i128;
        if value > i64::MAX as i128 + 1 {
            overflow = true;
            value = i64::MAX as i128 + 1;
        }

        i += 1;
    }

    if i == start {
        return (0, 0, false);
    }

    if negative {
        value = -value;
    }

    if value > i64::MAX as i128 {
        overflow = true;
        value = i64::MAX as i128;
    }

    (value as i64, i, overflow)
}

/// Parses the longest numeric prefix for an unsigned conversion.
fn parse_unsigned_prefix(text: &[u8]) -> (u64, usize, bool) {
    // Leading blanks and a sign.
    let mut i = 0;
    while i < text.len() && (text[i] == b' ' || text[i] == b'\t') {
        i += 1;
    }

    let mut negative = false;
    if i < text.len() && (text[i] == b'-' || text[i] == b'+') {
        negative = text[i] == b'-';
        i += 1;
    }

    // The base.
    let mut radix = 10;
    if text[i..].starts_with(b"0x") || text[i..].starts_with(b"0X") {
        if i + 2 < text.len() && text[i + 2].is_ascii_hexdigit() {
            radix = 16;
            i += 2;
        }
    } else if i < text.len() && text[i] == b'0' {
        radix = 8;
    }

    // Accumulate through the full unsigned range, clamping on overflow.
    let start = i;
    let mut value: u128 = 0;
    let mut overflow = false;
    while i < text.len() {
        let Some(digit) = (text[i] as char).to_digit(radix) else {
            break;
        };

        value = value * radix as u128 + digit as u128;
        if value > u64::MAX as u128 {
            overflow = true;
            value = u64::MAX as u128;
        }

        i += 1;
    }

    if i == start {
        return (0, 0, false);
    }

    let value = value as u64;
    let value = if negative {
        value.wrapping_neg()
    } else {
        value
    };

    (value, i, overflow)
}

pub fn printf(_shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut start = 1;
    if argv.len() > 1 && argv[1] == b"--" {
        start = 2;
    }

    let Some(format) = argv.get(start) else {
        error("printf", "usage: printf format [arg...]");
        return Ok(2);
    };

    let mut args = Args {
        args: &argv[start + 1..],
        next: 0,
        failed: false,
        pass_start: 0,
        max_numbered: 0,
        positional: None,
    };

    // The format is reused as long as it consumes arguments.
    let mut output = Vec::new();
    loop {
        args.pass_start = args.next;
        args.max_numbered = 0;
        let before = args.next;
        let keep_going = format_once(format, &mut args, &mut output);
        if args.max_numbered > 0 {
            args.next = args.pass_start + args.max_numbered;
        }

        if !keep_going {
            break;
        }

        if args.next >= args.args.len() || args.next == before {
            break;
        }
    }

    if write_stdout(&output).is_err() || args.failed {
        return Ok(1);
    }

    Ok(0)
}

/// Formats once. Returns false if `\c` or an error stopped the output.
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

        if c != b'%' {
            output.push(c);
            i += 1;
            continue;
        }

        if format.get(i + 1) == Some(&b'%') {
            output.push(b'%');
            i += 2;
            continue;
        }

        // Parse `%[n$][flags][width][.precision]conversion`.
        let spec_start = i;
        i += 1;
        let mut spec = Spec::default();

        // Numbered argument conversions `%n$...`.
        if i < format.len() && format[i].is_ascii_digit() {
            let start = i;
            while i < format.len() && format[i].is_ascii_digit() {
                i += 1;
            }

            if i < format.len() && format[i] == b'$' {
                let number = parse_count(&format[start..i]);
                match number {
                    Some(number) if number > 0 => {
                        spec.arg_index = Some(number);
                        i += 1;
                    }
                    _ => {
                        error("printf", "argument index must be a positive number");
                        args.failed = true;
                        return false;
                    }
                }
            } else {
                i = start;
            }
        }

        while i < format.len() && b"-+ #0".contains(&format[i]) {
            spec.flags.push(format[i]);
            i += 1;
        }

        if let Some(number) = parse_field(format, &mut i, args) {
            if number < 0 {
                // A negative width means left alignment.
                if !spec.flags.contains(&b'-') {
                    spec.flags.push(b'-');
                }

                spec.width = Some(number.unsigned_abs() as usize);
            } else {
                spec.width = Some(number as usize);
            }
        }

        if i < format.len() && format[i] == b'.' {
            i += 1;
            match parse_field(format, &mut i, args) {
                // A negative precision is treated as omitted.
                Some(number) if number < 0 => {}
                Some(number) => spec.precision = Some(number as usize),
                None => spec.precision = Some(0),
            }
        }

        if i >= format.len() {
            error("printf", "format ends with an incomplete % specifier");
            args.failed = true;
            return false;
        }

        // An invalid conversion stops the output.
        spec.conversion = format[i];
        i += 1;
        if !b"sbcdiuoxXfFeEgG".contains(&spec.conversion) {
            error(
                "printf",
                format_args!(
                    "{}: unknown format specifier",
                    Utf8Lossy(&format[spec_start..i])
                ),
            );
            args.failed = true;
            return false;
        }

        if !spec.convert(args, output) {
            return false;
        }
    }

    true
}

/// Parses a width or precision: digits or `*` (taken from the arguments).
fn parse_field(format: &[u8], i: &mut usize, args: &mut Args) -> Option<i64> {
    if *i < format.len() && format[*i] == b'*' {
        *i += 1;
        return Some(args.next_number());
    }

    let start = *i;
    while *i < format.len() && format[*i].is_ascii_digit() {
        *i += 1;
    }

    if *i == start {
        return None;
    }

    let Ok(text) = str::from_utf8(&format[start..*i]) else {
        return None;
    };

    text.parse().ok()
}

impl Spec {
    /// Formats one conversion. Returns false if `%b` hit `\c`.
    fn convert<'a>(&self, args: &mut Args<'a>, output: &mut Vec<u8>) -> bool {
        let mut keep_going = true;
        args.positional = self.arg_index;
        let body: Cow<'a, [u8]> = match self.conversion {
            b's' => {
                let mut text = args.next_string();
                if let Some(precision) = self.precision {
                    text = &text[..precision.min(text.len())];
                }

                Cow::Borrowed(text)
            }
            b'b' => {
                let arg = args.next_string();
                let mut text = Vec::new();
                keep_going = unescape(arg, &mut text, true);
                if let Some(precision) = self.precision {
                    text.truncate(precision);
                }

                Cow::Owned(text)
            }
            b'c' => {
                let arg = args.next_string();
                Cow::Borrowed(&arg[..arg.len().min(1)])
            }
            b'd' | b'i' => Cow::Owned(self.format_signed(args.next_number()).into_bytes()),
            b'u' | b'o' | b'x' | b'X' => {
                Cow::Owned(self.format_unsigned(args.next_unsigned()).into_bytes())
            }
            b'f' | b'F' | b'e' | b'E' | b'g' | b'G' => {
                Cow::Owned(self.format_float(args.next_float()).into_bytes())
            }
            _ => unreachable!(),
        };

        self.pad(&body, output);
        keep_going
    }

    /// Pads to the field width.
    fn pad(&self, body: &[u8], output: &mut Vec<u8>) {
        let width = self.width.unwrap_or(0);
        let numeric = b"diuoxXfFeEgG".contains(&self.conversion);
        let integer = b"diuoxX".contains(&self.conversion);
        let left = self.flags.contains(&b'-');
        // The zero flag is ignored for integer conversions with a precision.
        let zero = self.flags.contains(&b'0')
            && !left
            && numeric
            && !(integer && self.precision.is_some());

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
            // Zeros go after a sign and an alternate hexadecimal prefix.
            let mut body = body;
            if !body.is_empty() && (body[0] == b'-' || body[0] == b'+' || body[0] == b' ') {
                output.push(body[0]);
                body = &body[1..];
            }

            if body.starts_with(b"0x") || body.starts_with(b"0X") {
                output.extend_from_slice(&body[..2]);
                body = &body[2..];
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
        // A zero precision with zero prints no digits.
        let mut digits = value.unsigned_abs().to_string();
        if self.precision == Some(0) && value == 0 {
            digits.clear();
        }

        if let Some(precision) = self.precision {
            while digits.len() < precision {
                digits.insert(0, '0');
            }
        }

        format!("{}{}", self.sign_prefix(value < 0), digits)
    }

    fn format_unsigned(&self, value: u64) -> String {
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

        // A zero precision with zero prints no digits (but `%#o` prints `0`).
        if self.precision == Some(0) && value == 0 {
            digits.clear();
        }

        // `%#o` only makes sure that the number starts with 0.
        let prefix = if prefix == "0" && digits.starts_with('0') {
            ""
        } else {
            prefix
        };

        if let Some(precision) = self.precision {
            while digits.len() < precision {
                digits.insert(0, '0');
            }
        }

        format!("{}{}", prefix, digits)
    }

    fn format_float(&self, value: f64) -> String {
        // C also limits the precision to `int`.
        let precision = self.precision.unwrap_or(6).min(i32::MAX as usize);
        let sign = self.sign_prefix(value.is_sign_negative());
        let value = value.abs();
        let body = match self.conversion {
            b'f' | b'F' => format_fixed(value, precision),
            b'e' | b'E' => format_exp(value, precision),
            _ => {
                // %g: select a style using the exponent after rounding to the
                // requested number of significant digits.
                let precision = precision.max(1);
                let scientific = format_exp(value, precision - 1);
                let exponent = formatted_exponent(&scientific);
                let text = if exponent < -4 || exponent >= precision as i32 {
                    scientific
                } else {
                    let decimals = (precision as i64 - 1 - exponent as i64).max(0) as usize;
                    format_fixed(value, decimals)
                };

                if self.flags.contains(&b'#') {
                    text
                } else {
                    trim_zeros(&text)
                }
            }
        };

        // Alternate floating-point form always includes a radix character.
        let mut body = body;
        if self.flags.contains(&b'#') && value.is_finite() && !body.contains('.') {
            if let Some(index) = body.find('e') {
                body.insert(index, '.');
            } else {
                body.push('.');
            }
        }

        let body = if self.conversion.is_ascii_uppercase() {
            body.to_uppercase()
        } else {
            body
        };

        format!("{}{}", sign, body)
    }
}

/// The most digits passed to Rust's formatter, which panics if the precision
/// doesn't fit in 16 bits. The exact decimal form of any `f64` is shorter than
/// this, so all digits after it are zeros.
const MAX_PRECISION: usize = 1100;

/// Returns the zeros following the digits formatted with `MAX_PRECISION`.
fn extra_zeros(value: f64, precision: usize) -> String {
    if !value.is_finite() {
        return String::new();
    }

    "0".repeat(precision.saturating_sub(MAX_PRECISION))
}

/// Formats like C's `%f`: `1.500000`.
fn format_fixed(value: f64, precision: usize) -> String {
    let mut text = format!("{:.*}", precision.min(MAX_PRECISION), value);
    text.push_str(&extra_zeros(value, precision));
    text
}

/// Formats like C's `%e`: `1.500000e+00`.
fn format_exp(value: f64, precision: usize) -> String {
    let text = format!("{:.*e}", precision.min(MAX_PRECISION), value);
    let Some((mantissa, exponent)) = text.split_once('e') else {
        return text;
    };

    let exponent: i32 = exponent.parse().unwrap_or(0);
    let sign = if exponent < 0 { '-' } else { '+' };
    let zeros = extra_zeros(value, precision);
    format!("{}{}e{}{:02}", mantissa, zeros, sign, exponent.abs())
}

/// Returns the decimal exponent in a string produced by `format_exp`.
fn formatted_exponent(text: &str) -> i32 {
    let Some((_, exponent)) = text.rsplit_once('e') else {
        return 0;
    };

    exponent.parse().unwrap_or(0)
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
