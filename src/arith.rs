//! Arithmetic expansion: `$((...))` (POSIX 2.6.4).
//!
//! The expression is evaluated while it's parsed. When a sub-expression
//! must not be evaluated (e.g. the right side of `0 && x++`), `eval` is
//! false and side effects are skipped.
use crate::shell::Shell;

#[derive(Debug, Clone, PartialEq)]
enum Token {
    Num(i64),
    Name(String),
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

pub fn eval(shell: &mut Shell, expr: &[u8]) -> Result<i64, String> {
    let tokens = tokenize(expr)?;
    let mut parser = Arith {
        shell,
        tokens,
        pos: 0,
    };

    let value = parser.assignment(true)?;
    if parser.peek() != &Token::End {
        return Err(format!(
            "syntax error in expression: {}",
            String::from_utf8_lossy(expr)
        ));
    }

    Ok(value)
}

fn tokenize(expr: &[u8]) -> Result<Vec<Token>, String> {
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

            let text = String::from_utf8_lossy(&expr[start..i]).into_owned();
            tokens.push(Token::Num(parse_number(&text)?));
            continue;
        }

        if c.is_ascii_alphabetic() || c == b'_' {
            let start = i;
            while i < expr.len() && (expr[i].is_ascii_alphanumeric() || expr[i] == b'_') {
                i += 1;
            }

            let name = String::from_utf8_lossy(&expr[start..i]).into_owned();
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

        for op in OPS {
            if expr[i..].starts_with(op.as_bytes()) {
                tokens.push(Token::Op(op));
                i += op.len();
                continue 'outer;
            }
        }

        return Err(format!("invalid character in expression: {}", c as char));
    }

    tokens.push(Token::End);
    Ok(tokens)
}

pub fn parse_number(text: &str) -> Result<i64, String> {
    let text = text.trim();
    let (negative, digits) = match text.strip_prefix('-') {
        Some(rest) => (true, rest),
        None => (false, text.strip_prefix('+').unwrap_or(text)),
    };

    let result = if let Some(hex) = digits.strip_prefix("0x").or(digits.strip_prefix("0X")) {
        i64::from_str_radix(hex, 16)
    } else if digits.len() > 1 && digits.starts_with('0') {
        i64::from_str_radix(&digits[1..], 8)
    } else {
        digits.parse::<i64>()
    };

    match result {
        Ok(value) if negative => Ok(value.wrapping_neg()),
        Ok(value) => Ok(value),
        Err(_) => Err(format!("invalid number: {}", text)),
    }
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

struct Arith<'a> {
    shell: &'a mut Shell,
    tokens: Vec<Token>,
    pos: usize,
}

impl Arith<'_> {
    fn peek(&self) -> &Token {
        &self.tokens[self.pos]
    }

    fn peek_op(&self) -> Option<&'static str> {
        match self.peek() {
            Token::Op(op) => Some(op),
            _ => None,
        }
    }

    fn expect_op(&mut self, op: &str) -> Result<(), String> {
        if self.peek_op() != Some(op) {
            return Err(format!("expected `{}'", op));
        }

        self.pos += 1;
        Ok(())
    }

    fn assignment(&mut self, eval: bool) -> Result<i64, String> {
        // `name op= expr`
        if let Token::Name(name) = self.peek() {
            if let Token::Op(op) = &self.tokens[self.pos + 1] {
                let op = *op;
                if op == "=" || (op.len() >= 2 && op.ends_with('=') && !is_comparison(op)) {
                    let name = name.clone();
                    self.pos += 2;
                    let rhs = self.assignment(eval)?;
                    if !eval {
                        return Ok(0);
                    }

                    let value = if op == "=" {
                        rhs
                    } else {
                        let lhs = self.var(&name)?;
                        binary(&op[..op.len() - 1], lhs, rhs)?
                    };

                    self.set_var(&name, value)?;
                    return Ok(value);
                }
            }
        }

        self.ternary(eval)
    }

    fn ternary(&mut self, eval: bool) -> Result<i64, String> {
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

    fn binary(&mut self, level: usize, eval: bool) -> Result<i64, String> {
        if level == BINARY_LEVELS.len() {
            return self.unary(eval);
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

    fn unary(&mut self, eval: bool) -> Result<i64, String> {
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
                let Token::Name(name) = self.peek().clone() else {
                    return Err(format!("`{}' needs a variable", op));
                };

                self.pos += 1;
                if !eval {
                    return Ok(0);
                }

                let delta = if op == "++" { 1 } else { -1 };
                let value = self.var(&name)?.wrapping_add(delta);
                self.set_var(&name, value)?;
                Ok(value)
            }
            _ => Err(format!("unexpected `{}'", op)),
        }
    }

    fn postfix(&mut self, eval: bool) -> Result<i64, String> {
        let token = self.peek().clone();
        self.pos += 1;
        match token {
            Token::Num(n) => Ok(n),
            Token::LParen => {
                let value = self.assignment(eval)?;
                if self.peek() != &Token::RParen {
                    return Err("expected `)'".to_string());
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

                    let value = self.var(&name)?;
                    let delta = if op == Some("++") { 1 } else { -1 };
                    self.set_var(&name, value.wrapping_add(delta))?;
                    return Ok(value);
                }

                if !eval {
                    return Ok(0);
                }

                self.var(&name)
            }
            Token::End => Err("unexpected end of expression".to_string()),
            Token::RParen => Err("unexpected `)'".to_string()),
            Token::Op(op) => Err(format!("unexpected `{}'", op)),
        }
    }

    fn var(&mut self, name: &str) -> Result<i64, String> {
        let Some(value) = self.shell.get_var(name) else {
            if self.shell.opts.nounset {
                return Err(format!("{}: parameter not set", name));
            }

            return Ok(0);
        };

        let text = String::from_utf8_lossy(value).into_owned();
        if text.trim().is_empty() {
            return Ok(0);
        }

        parse_number(&text)
    }

    fn set_var(&mut self, name: &str, value: i64) -> Result<(), String> {
        self.shell.set_var(name, value.to_string().into_bytes())
    }
}

fn is_comparison(op: &str) -> bool {
    matches!(op, "==" | "!=" | "<=" | ">=")
}

fn binary(op: &str, lhs: i64, rhs: i64) -> Result<i64, String> {
    let value = match op {
        "+" => lhs.wrapping_add(rhs),
        "-" => lhs.wrapping_sub(rhs),
        "*" => lhs.wrapping_mul(rhs),
        "/" | "%" => {
            if rhs == 0 {
                return Err("division by zero".to_string());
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
        _ => return Err(format!("unknown operator `{}'", op)),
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
