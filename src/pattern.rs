//! Pattern matching notation (POSIX 2.14): `*`, `?`, and `[...]`.
//!
//! Patterns are byte strings where a backslash makes the next byte literal.
//! Quoted characters are escaped this way when building patterns from words.

#[derive(Debug, PartialEq)]
enum Token {
    Byte(u8),
    /// `?`
    Any,
    /// `*`
    Star,
    /// `[...]`
    Bracket(Bracket),
}

#[derive(Debug, PartialEq)]
struct Bracket {
    negated: bool,
    items: Vec<BracketItem>,
}

impl Bracket {
    /// Returns true if the byte matches the bracket expression.
    fn matches(&self, c: u8) -> bool {
        let mut matched = false;
        for item in &self.items {
            let hit = match item {
                BracketItem::Byte(b) => *b == c,
                BracketItem::Range(start, end) => *start <= c && c <= *end,
                BracketItem::Class(name) => class_matches(name, c),
            };

            if hit {
                matched = true;
                break;
            }
        }

        matched != self.negated
    }
}

#[derive(Debug, PartialEq)]
enum BracketItem {
    Byte(u8),
    Range(u8, u8),
    Class(Vec<u8>),
}

/// Returns true if the pattern contains `*`, `?`, or `[`.
pub fn has_meta(pattern: &[u8]) -> bool {
    let mut i = 0;
    while i < pattern.len() {
        match pattern[i] {
            b'\\' => i += 1,
            b'*' | b'?' | b'[' => return true,
            _ => {}
        }

        i += 1;
    }

    false
}

/// Removes backslash escapes.
pub fn unescape(pattern: &[u8]) -> Vec<u8> {
    let mut text = Vec::new();
    let mut i = 0;
    while i < pattern.len() {
        if pattern[i] == b'\\' && i + 1 < pattern.len() {
            i += 1;
        }

        text.push(pattern[i]);
        i += 1;
    }

    text
}

/// Returns true if `text` matches the whole pattern.
pub fn matches(pattern: &[u8], text: &[u8]) -> bool {
    let tokens = compile(pattern);
    match_tokens(&tokens, text)
}

/// Returns the length of the shortest or longest prefix matching the pattern.
pub fn match_prefix(pattern: &[u8], text: &[u8], longest: bool) -> Option<usize> {
    let tokens = compile(pattern);
    for i in 0..=text.len() {
        let len = if longest { text.len() - i } else { i };
        if match_tokens(&tokens, &text[..len]) {
            return Some(len);
        }
    }

    None
}

/// Returns the start of the shortest or longest suffix matching the pattern.
pub fn match_suffix(pattern: &[u8], text: &[u8], longest: bool) -> Option<usize> {
    let tokens = compile(pattern);
    for i in 0..=text.len() {
        let start = if longest { i } else { text.len() - i };
        if match_tokens(&tokens, &text[start..]) {
            return Some(start);
        }
    }

    None
}

fn compile(pattern: &[u8]) -> Vec<Token> {
    let mut tokens = Vec::new();
    let mut i = 0;
    while i < pattern.len() {
        let c = pattern[i];
        match c {
            b'\\' if i + 1 < pattern.len() => {
                tokens.push(Token::Byte(pattern[i + 1]));
                i += 2;
            }
            b'*' => {
                tokens.push(Token::Star);
                i += 1;
            }
            b'?' => {
                tokens.push(Token::Any);
                i += 1;
            }
            b'[' => match compile_bracket(pattern, i + 1) {
                Some((bracket, next)) => {
                    tokens.push(Token::Bracket(bracket));
                    i = next;
                }
                // An unclosed `[` is an ordinary character.
                None => {
                    tokens.push(Token::Byte(b'['));
                    i += 1;
                }
            },
            _ => {
                tokens.push(Token::Byte(c));
                i += 1;
            }
        }
    }

    tokens
}

/// Parses a bracket expression starting after `[`. Returns the expression
/// and the index after `]`.
fn compile_bracket(pattern: &[u8], mut i: usize) -> Option<(Bracket, usize)> {
    let mut bracket = Bracket {
        negated: false,
        items: Vec::new(),
    };

    if i < pattern.len() && (pattern[i] == b'!' || pattern[i] == b'^') {
        bracket.negated = true;
        i += 1;
    }

    let mut first = true;
    loop {
        if i >= pattern.len() {
            return None;
        }

        let mut c = pattern[i];

        // `]` closes the expression unless it's the first character.
        if c == b']' && !first {
            return Some((bracket, i + 1));
        }

        first = false;

        // A character class like `[:alpha:]`.
        if c == b'[' && i + 1 < pattern.len() && pattern[i + 1] == b':' {
            let start = i + 2;
            let mut end = start;
            while end + 1 < pattern.len() && !(pattern[end] == b':' && pattern[end + 1] == b']') {
                end += 1;
            }

            if end + 1 < pattern.len() {
                bracket
                    .items
                    .push(BracketItem::Class(pattern[start..end].to_vec()));
                i = end + 2;
                continue;
            }
        }

        if c == b'\\' && i + 1 < pattern.len() {
            i += 1;
            c = pattern[i];
        }

        i += 1;

        // A range like `a-z`.
        if i + 1 < pattern.len() && pattern[i] == b'-' && pattern[i + 1] != b']' {
            let mut end = pattern[i + 1];
            i += 2;
            if end == b'\\' && i < pattern.len() {
                end = pattern[i];
                i += 1;
            }

            bracket.items.push(BracketItem::Range(c, end));
            continue;
        }

        bracket.items.push(BracketItem::Byte(c));
    }
}

fn class_matches(name: &[u8], c: u8) -> bool {
    match name {
        b"alpha" => c.is_ascii_alphabetic(),
        b"digit" => c.is_ascii_digit(),
        b"alnum" => c.is_ascii_alphanumeric(),
        b"upper" => c.is_ascii_uppercase(),
        b"lower" => c.is_ascii_lowercase(),
        b"space" => matches!(c, b' ' | b'\t' | b'\n' | b'\r' | 11 | 12),
        b"blank" => c == b' ' || c == b'\t',
        b"punct" => c.is_ascii_punctuation(),
        b"print" => (32..127).contains(&c),
        b"graph" => c.is_ascii_graphic(),
        b"cntrl" => c.is_ascii_control(),
        b"xdigit" => c.is_ascii_hexdigit(),
        _ => false,
    }
}

/// The length of the UTF-8 character starting at `text[0]`.
fn char_len(text: &[u8]) -> usize {
    let len = match text[0] {
        0xc0..=0xdf => 2,
        0xe0..=0xef => 3,
        0xf0..=0xf7 => 4,
        _ => 1,
    };

    len.min(text.len())
}

/// Matches with backtracking on the last `*`.
fn match_tokens(tokens: &[Token], text: &[u8]) -> bool {
    let mut p = 0;
    let mut t = 0;
    // The positions to retry from when a match fails after a `*`.
    let mut star: Option<(usize, usize)> = None;

    while t < text.len() {
        if p < tokens.len() {
            match &tokens[p] {
                Token::Star => {
                    star = Some((p, t));
                    p += 1;
                    continue;
                }
                Token::Any => {
                    p += 1;
                    t += char_len(&text[t..]);
                    continue;
                }
                Token::Byte(b) if *b == text[t] => {
                    p += 1;
                    t += 1;
                    continue;
                }
                Token::Bracket(bracket) if bracket.matches(text[t]) => {
                    p += 1;
                    t += char_len(&text[t..]);
                    continue;
                }
                _ => {}
            }
        }

        // Let the last `*` consume one more byte and retry.
        let Some((star_p, star_t)) = star else {
            return false;
        };

        p = star_p + 1;
        t = star_t + 1;
        star = Some((star_p, star_t + 1));
    }

    while p < tokens.len() && tokens[p] == Token::Star {
        p += 1;
    }

    p == tokens.len()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn basic() {
        assert!(matches(b"*.rs", b"main.rs"));
        assert!(!matches(b"*.rs", b"main.c"));
        assert!(matches(b"a?c", b"abc"));
        assert!(matches(b"*", b""));
        assert!(matches(b"a*b*c", b"axxbyyc"));
        assert!(!matches(b"a*b*c", b"axxbyy"));
        assert!(matches(b"\\*", b"*"));
        assert!(!matches(b"\\*", b"a"));
    }

    #[test]
    fn brackets() {
        assert!(matches(b"[abc]", b"b"));
        assert!(!matches(b"[!abc]", b"b"));
        assert!(matches(b"[a-z]x", b"qx"));
        assert!(matches(b"[[:digit:]]", b"7"));
        assert!(matches(b"[]]", b"]"));
        assert!(matches(b"[", b"["));
    }

    #[test]
    fn prefix_and_suffix() {
        assert_eq!(match_suffix(b".*", b"a.tar.gz", false), Some(5));
        assert_eq!(match_suffix(b".*", b"a.tar.gz", true), Some(1));
        assert_eq!(match_prefix(b"*/", b"/usr/bin", false), Some(1));
        assert_eq!(match_prefix(b"*/", b"/usr/bin", true), Some(5));
    }
}
