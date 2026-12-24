//! Arithmetic expansion: `$((...))` (POSIX 2.6.4).
//!
//! The expression is evaluated while it's parsed. When a sub-expression
//! must not be evaluated (e.g. the right side of `0 && x++`), `eval` is
//! false and side effects are skipped.
use std::fmt;
use std::str;

use crate::io::Utf8Lossy;
use crate::shell::Shell;
use crate::shell::VarError;

/// An error from parsing or evaluating an arithmetic expression.
#[derive(Debug, Clone, PartialEq)]
pub enum ArithError {
    /// Trailing tokens after a complete expression.
    Syntax(Vec<u8>),
    /// A character that's not part of any token.
    InvalidChar(char),
    /// A number literal that can't be parsed.
    InvalidNumber(Vec<u8>),
    /// An expected operator is missing.
    ExpectedOp(String),
    /// An operator that needs a variable operand.
    NeedsVariable(String),
    /// A token that isn't valid at this position.
    UnexpectedOp(String),
    /// The expression ended too early.
    UnexpectedEnd,
    /// An unmatched `)`.
    UnexpectedRParen,
    /// `set -u` is enabled and the parameter isn't set.
    ParameterNotSet(String),
    /// Division or modulo by zero.
    DivisionByZero,
    /// `x ** y` with a negative `y`.
    NegativeExponent,
    /// Assigning to a read-only variable.
    ReadOnly(String),
    /// An operator that isn't implemented.
    UnknownOperator(String),
}

impl fmt::Display for ArithError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ArithError::Syntax(expr) => {
                write!(f, "syntax error in expression: {}", Utf8Lossy(expr))
            }
            ArithError::InvalidChar(c) => write!(f, "invalid character in expression: {}", c),
            ArithError::InvalidNumber(text) => {
                write!(f, "invalid number: {}", Utf8Lossy(text))
            }
            ArithError::ExpectedOp(op) => write!(f, "missing '{}'", op),
            ArithError::NeedsVariable(op) => write!(f, "`{}' needs a variable", op),
            ArithError::UnexpectedOp(op) => write!(f, "unexpected '{}'", op),
            ArithError::UnexpectedEnd => write!(f, "incomplete expression"),
            ArithError::UnexpectedRParen => write!(f, "unexpected ')'"),
            ArithError::ParameterNotSet(name) => write!(f, "{}: variable is not set", name),
            ArithError::DivisionByZero => write!(f, "division by zero"),
            ArithError::NegativeExponent => write!(f, "exponent less than 0"),
            ArithError::ReadOnly(name) => write!(f, "{}: cannot change read-only variable", name),
            ArithError::UnknownOperator(op) => write!(f, "'{}': unsupported operator", op),
        }
    }
}

impl std::error::Error for ArithError {}

#[derive(Debug, Clone, Copy, PartialEq)]
enum Token<'e> {
    Num(i64),
    Name(&'e str),
    Op(&'static str),
    LParen,
    RParen,
    End,
}

/// Operators sorted so that longer ones are matched first.
const OPS: &[&str] = &[
    "<<=", ">>=", "**", "<<", ">>", "<=", ">=", "==", "!=", "&&", "||", "++", "--", "+=", "-=",
    "*=", "/=", "%=", "&=", "^=", "|=", "+", "-", "*", "/", "%", "<", ">", "&", "^", "|", "!", "~",
    "?", ":", "=",
];

pub fn eval(shell: &mut Shell, expr: &[u8]) -> Result<i64, ArithError> {
    let tokens = tokenize(expr)?;
    let mut parser = Arith {
        shell,
        tokens,
        pos: 0,
    };

    let value = parser.assignment(true)?;
    if parser.peek() != &Token::End {
        return Err(ArithError::Syntax(expr.to_vec()));
    }

    Ok(value)
}

fn tokenize(expr: &[u8]) -> Result<Vec<Token<'_>>, ArithError> {
    let mut tokens = Vec::new();
    let mut i = 0;
    'outer: while i < expr.len() {
        let c = expr[i];
        if c.is_ascii_whitespace() {
            i += 1;
            continue;
        }

        // Numbers: decimal, octal (0...), and hexadecimal (0x...).
        if c.is_ascii_digit() {
            let start = i;
            while i < expr.len() && expr[i].is_ascii_alphanumeric() {
                i += 1;
            }

            let Ok(text) = str::from_utf8(&expr[start..i]) else {
                unreachable!()
            };

            tokens.push(Token::Num(parse_number(text)?));
            continue;
        }

        if c.is_ascii_alphabetic() || c == b'_' {
            let start = i;
            while i < expr.len() && (expr[i].is_ascii_alphanumeric() || expr[i] == b'_') {
                i += 1;
            }

            let Ok(name) = str::from_utf8(&expr[start..i]) else {
                unreachable!()
            };

            tokens.push(Token::Name(name));
            continue;
        }

        if c == b'(' {
            tokens.push(Token::LParen);
            i += 1;
            continue;
        }

        if c == b')' {
            tokens.push(Token::RParen);
            i += 1;
            continue;
        }

        // `--5` and `1--1` are two operators, not a decrement.
        if (expr[i..].starts_with(b"++") || expr[i..].starts_with(b"--"))
            && !is_increment(tokens.last(), &expr[i + 2..])
        {
            let op = if c == b'+' { "+" } else { "-" };
            tokens.push(Token::Op(op));
            tokens.push(Token::Op(op));
            i += 2;
            continue;
        }

        for op in OPS {
            if expr[i..].starts_with(op.as_bytes()) {
                tokens.push(Token::Op(op));
                i += op.len();
                continue 'outer;
            }
        }

        return Err(ArithError::InvalidChar(c as char));
    }

    tokens.push(Token::End);
    Ok(tokens)
}

/// Returns true if `++` or `--` between `prev` and `rest` changes a variable.
fn is_increment(prev: Option<&Token>, rest: &[u8]) -> bool {
    let next = rest.trim_ascii_start().first().copied();
    match prev {
        // `x--`, unless an operand follows like `x--1`.
        Some(Token::Name(_)) => match next {
            Some(c) => !(c.is_ascii_alphanumeric() || c == b'_' || c == b'('),
            None => true,
        },
        // `1--x` and `(x)--1` are subtractions.
        Some(Token::Num(_) | Token::RParen) => false,
        // `--x`
        _ => match next {
            Some(c) => c.is_ascii_alphabetic() || c == b'_',
            None => true,
        },
    }
}

pub fn parse_number(text: &str) -> Result<i64, ArithError> {
    let text = text.trim();
    let (negative, digits) = match text.strip_prefix('-') {
        Some(rest) => (true, rest),
        None => (false, text.strip_prefix('+').unwrap_or(text)),
    };

    // The base: `0x` for hex, a leading `0` for octal.
    let (radix, body) = if let Some(hex) = digits.strip_prefix("0x") {
        (16, hex)
    } else if let Some(hex) = digits.strip_prefix("0X") {
        (16, hex)
    } else if digits.len() > 1 && digits.starts_with('0') {
        (8, &digits[1..])
    } else {
        (10, digits)
    };

    // Accumulate with wrapping so that `-9223372036854775808` works (like
    // bash, out of range values wrap around).
    if body.is_empty() {
        return Err(ArithError::InvalidNumber(text.as_bytes().to_vec()));
    }

    let mut value: u64 = 0;
    for c in body.chars() {
        let Some(digit) = c.to_digit(radix) else {
            return Err(ArithError::InvalidNumber(text.as_bytes().to_vec()));
        };

        value = value.wrapping_mul(radix as u64).wrapping_add(digit as u64);
    }

    let value = value as i64;
    if negative {
        return Ok(value.wrapping_neg());
    }

    Ok(value)
}

/// Binary operators from the lowest precedence to the highest.
const BINARY_LEVELS: &[&[&str]] = &[
    &["||"],
    &["&&"],
    &["|"],
    &["^"],
    &["&"],
    &["==", "!="],
    &["<", "<=", ">", ">="],
    &["<<", ">>"],
    &["+", "-"],
    &["*", "/", "%"],
];

struct Arith<'a, 'e> {
    shell: &'a mut Shell,
    tokens: Vec<Token<'e>>,
    pos: usize,
}

impl<'e> Arith<'_, 'e> {
    fn peek(&self) -> &Token<'e> {
        &self.tokens[self.pos]
    }

    fn peek_op(&self) -> Option<&'static str> {
        match self.peek() {
            Token::Op(op) => Some(op),
            _ => None,
        }
    }

    fn expect_op(&mut self, op: &str) -> Result<(), ArithError> {
        if self.peek_op() != Some(op) {
            return Err(ArithError::ExpectedOp(op.to_string()));
        }

        self.pos += 1;
        Ok(())
    }

    fn assignment(&mut self, eval: bool) -> Result<i64, ArithError> {
        // `name op= expr`
        if let Token::Name(name) = *self.peek() {
            if let Token::Op(op) = &self.tokens[self.pos + 1] {
                let op = *op;
                if op == "=" || (op.len() >= 2 && op.ends_with('=') && !is_comparison(op)) {
                    self.pos += 2;
                    let rhs = self.assignment(eval)?;
                    if !eval {
                        return Ok(0);
                    }

                    let value = if op == "=" {
                        rhs
                    } else {
                        let lhs = self.var(name)?;
                        binary(&op[..op.len() - 1], lhs, rhs)?
                    };

                    self.set_var(name, value)?;
                    return Ok(value);
                }
            }
        }

        self.ternary(eval)
    }

    fn ternary(&mut self, eval: bool) -> Result<i64, ArithError> {
        let cond = self.binary(0, eval)?;
        if self.peek_op() != Some("?") {
            return Ok(cond);
        }

        self.pos += 1;
        let then_value = self.assignment(eval && cond != 0)?;
        self.expect_op(":")?;
        let else_value = self.ternary(eval && cond == 0)?;
        if cond != 0 {
            Ok(then_value)
        } else {
            Ok(else_value)
        }
    }

    fn binary(&mut self, level: usize, eval: bool) -> Result<i64, ArithError> {
        if level == BINARY_LEVELS.len() {
            return self.power(eval);
        }

        let mut lhs = self.binary(level + 1, eval)?;
        loop {
            let Some(op) = self.peek_op() else {
                break;
            };

            if !BINARY_LEVELS[level].contains(&op) {
                break;
            }

            self.pos += 1;

            // Short-circuit evaluation.
            if op == "&&" {
                let rhs = self.binary(level + 1, eval && lhs != 0)?;
                lhs = (lhs != 0 && rhs != 0) as i64;
                continue;
            }

            if op == "||" {
                let rhs = self.binary(level + 1, eval && lhs == 0)?;
                lhs = (lhs != 0 || rhs != 0) as i64;
                continue;
            }

            let rhs = self.binary(level + 1, eval)?;
            if eval {
                lhs = binary(op, lhs, rhs)?;
            }
        }

        Ok(lhs)
    }

    /// `x ** y` (Bash): binds tighter than `*` and looser than unary
    /// operators (`-2 ** 2` is 4), and is right-associative.
    fn power(&mut self, eval: bool) -> Result<i64, ArithError> {
        let base = self.unary(eval)?;
        if self.peek_op() != Some("**") {
            return Ok(base);
        }

        self.pos += 1;
        let exponent = self.power(eval)?;
        if !eval {
            return Ok(0);
        }

        binary("**", base, exponent)
    }

    fn unary(&mut self, eval: bool) -> Result<i64, ArithError> {
        let Some(op) = self.peek_op() else {
            return self.postfix(eval);
        };

        match op {
            "+" | "-" | "!" | "~" => {
                self.pos += 1;
                let value = self.unary(eval)?;
                let result = match op {
                    "+" => value,
                    "-" => value.wrapping_neg(),
                    "!" => (value == 0) as i64,
                    _ => !value,
                };

                Ok(result)
            }
            "++" | "--" => {
                // Prefix increment and decrement.
                self.pos += 1;
                let Token::Name(name) = *self.peek() else {
                    return Err(ArithError::NeedsVariable(op.to_string()));
                };

                self.pos += 1;
                if !eval {
                    return Ok(0);
                }

                let delta = if op == "++" { 1 } else { -1 };
                let value = self.var(name)?.wrapping_add(delta);
                self.set_var(name, value)?;
                Ok(value)
            }
            _ => Err(ArithError::UnexpectedOp(op.to_string())),
        }
    }

    fn postfix(&mut self, eval: bool) -> Result<i64, ArithError> {
        let token = *self.peek();
        self.pos += 1;
        match token {
            Token::Num(n) => Ok(n),
            Token::LParen => {
                let value = self.assignment(eval)?;
                if self.peek() != &Token::RParen {
                    return Err(ArithError::ExpectedOp(")".to_string()));
                }

                self.pos += 1;
                Ok(value)
            }
            Token::Name(name) => {
                // Postfix increment and decrement.
                let op = self.peek_op();
                if op == Some("++") || op == Some("--") {
                    self.pos += 1;
                    if !eval {
                        return Ok(0);
                    }

                    let value = self.var(name)?;
                    let delta = if op == Some("++") { 1 } else { -1 };
                    self.set_var(name, value.wrapping_add(delta))?;
                    return Ok(value);
                }

                if !eval {
                    return Ok(0);
                }

                self.var(name)
            }
            Token::End => Err(ArithError::UnexpectedEnd),
            Token::RParen => Err(ArithError::UnexpectedRParen),
            Token::Op(op) => Err(ArithError::UnexpectedOp(op.to_string())),
        }
    }

    fn var(&mut self, name: &str) -> Result<i64, ArithError> {
        let Some(value) = self.shell.get_param(name) else {
            if self.shell.opts.nounset {
                return Err(ArithError::ParameterNotSet(name.to_string()));
            }

            return Ok(0);
        };

        let Ok(text) = str::from_utf8(&value) else {
            return Err(ArithError::InvalidNumber(value.to_vec()));
        };

        if text.trim().is_empty() {
            return Ok(0);
        }

        parse_number(text)
    }

    fn set_var(&mut self, name: &str, value: i64) -> Result<(), ArithError> {
        if let Err(VarError::ReadOnly(name)) =
            self.shell.set_var(name, value.to_string().into_bytes())
        {
            return Err(ArithError::ReadOnly(name));
        }

        Ok(())
    }
}

fn is_comparison(op: &str) -> bool {
    matches!(op, "==" | "!=" | "<=" | ">=")
}

fn binary(op: &str, lhs: i64, rhs: i64) -> Result<i64, ArithError> {
    let value = match op {
        "+" => lhs.wrapping_add(rhs),
        "-" => lhs.wrapping_sub(rhs),
        "*" => lhs.wrapping_mul(rhs),
        "**" => {
            if rhs < 0 {
                return Err(ArithError::NegativeExponent);
            }

            // Larger exponents overflow anyway (except for 0, 1, and -1).
            let exponent = rhs.min(u32::MAX as i64) as u32;
            lhs.wrapping_pow(exponent)
        }
        "/" | "%" => {
            if rhs == 0 {
                return Err(ArithError::DivisionByZero);
            }

            if op == "/" {
                lhs.wrapping_div(rhs)
            } else {
                lhs.wrapping_rem(rhs)
            }
        }
        "<<" => lhs.wrapping_shl(rhs as u32),
        ">>" => lhs.wrapping_shr(rhs as u32),
        "<" => (lhs < rhs) as i64,
        "<=" => (lhs <= rhs) as i64,
        ">" => (lhs > rhs) as i64,
        ">=" => (lhs >= rhs) as i64,
        "==" => (lhs == rhs) as i64,
        "!=" => (lhs != rhs) as i64,
        "&" => lhs & rhs,
        "^" => lhs ^ rhs,
        "|" => lhs | rhs,
        _ => return Err(ArithError::UnknownOperator(op.to_string())),
    };

    Ok(value)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn calc(expr: &str) -> i64 {
        let mut shell = Shell::new();
        eval(&mut shell, expr.as_bytes()).unwrap()
    }

    #[test]
    fn precedence() {
        assert_eq!(calc("1 + 2 * 3"), 7);
        assert_eq!(calc("(1 + 2) * 3"), 9);
        assert_eq!(calc("10 - 4 - 3"), 3);
        assert_eq!(calc("-3 + 5"), 2);
        assert_eq!(calc("1 << 4 | 1"), 17);
        assert_eq!(calc("0x10 + 010"), 24);
        assert_eq!(calc("3 > 2 && 2 > 1"), 1);
        assert_eq!(calc("1 ? 2 : 3"), 2);
        assert_eq!(calc("!0 + ~0"), 0);
        assert_eq!(calc("2 ** 10"), 1024);
        assert_eq!(calc("2 ** 3 ** 2"), 512);
        assert_eq!(calc("2 * 3 ** 2"), 18);
        assert_eq!(calc("-2 ** 2"), 4);
        assert_eq!(calc("2 ** 0"), 1);
    }

    #[test]
    fn double_signs() {
        assert_eq!(calc("5--1"), 6);
        assert_eq!(calc("5++1"), 6);
        assert_eq!(calc("--1"), 1);
        assert_eq!(calc("(5)--(1)"), 6);

        let mut shell = Shell::new();
        eval(&mut shell, b"x = 5").unwrap();
        assert_eq!(eval(&mut shell, b"x--1").unwrap(), 6);
        assert_eq!(eval(&mut shell, b"1--x").unwrap(), 6);
        assert_eq!(eval(&mut shell, b"x").unwrap(), 5);
        assert_eq!(eval(&mut shell, b"x-- - 1").unwrap(), 4);
        assert_eq!(eval(&mut shell, b"--x").unwrap(), 3);
        assert_eq!(eval(&mut shell, b"- --x").unwrap(), -2);
        assert_eq!(eval(&mut shell, b"x ++ + 1").unwrap(), 3);
        assert_eq!(eval(&mut shell, b"x").unwrap(), 3);
    }

    #[test]
    fn variables() {
        let mut shell = Shell::new();
        eval(&mut shell, b"x = 5").unwrap();
        assert_eq!(eval(&mut shell, b"x += 2").unwrap(), 7);
        assert_eq!(eval(&mut shell, b"x *= 2").unwrap(), 14);
        assert_eq!(eval(&mut shell, b"x++").unwrap(), 14);
        assert_eq!(eval(&mut shell, b"x").unwrap(), 15);
        assert_eq!(eval(&mut shell, b"0 && x++").unwrap(), 0);
        assert_eq!(eval(&mut shell, b"x").unwrap(), 15);
    }
}
