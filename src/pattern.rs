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
    /// Returns true if the character matches the bracket expression.
    fn matches(&self, c: &[u8]) -> bool {
        let mut matched = false;
        for item in &self.items {
            let hit = match item {
                BracketItem::Char(item) => item == c,
                BracketItem::Range(start, end) => start.as_slice() <= c && c <= end.as_slice(),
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
    Char(Vec<u8>),
    Range(Vec<u8>, Vec<u8>),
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
        if !is_char_boundary(text, len) {
            continue;
        }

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
        if !is_char_boundary(text, start) {
            continue;
        }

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

        let byte = pattern[i];

        // `]` closes the expression unless it's the first character.
        if byte == b']' && !first {
            return Some((bracket, i + 1));
        }

        first = false;

        // A character class like `[:alpha:]`.
        if byte == b'[' && i + 1 < pattern.len() && pattern[i + 1] == b':' {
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

        // Read one complete character, accounting for quoting and collating symbols.
        let mut c = char_at(pattern, i).to_vec();
        let mut next = i + c.len();
        let delim = pattern[i..].get(1).copied();
        if byte == b'['
            && (delim == Some(b'.') || delim == Some(b'='))
            && i + 4 < pattern.len()
            && pattern[i + 3] == pattern[i + 1]
            && pattern[i + 4] == b']'
        {
            c = vec![pattern[i + 2]];
            next = i + 5;
        } else if byte == b'\\' && i + 1 < pattern.len() {
            c = char_at(pattern, i + 1).to_vec();
            next = i + 1 + c.len();
        }

        i = next;

        // A range like `a-z`.
        if i + 1 < pattern.len() && pattern[i] == b'-' && pattern[i + 1] != b']' {
            let mut end = char_at(pattern, i + 1).to_vec();
            i += 1 + end.len();
            if end == b"["
                && i + 3 < pattern.len()
                && pattern[i] == b'.'
                && pattern[i + 2] == b'.'
                && pattern[i + 3] == b']'
            {
                // A collating symbol like `[.z.]`.
                end = vec![pattern[i + 1]];
                i += 4;
            } else if end == b"\\" && i < pattern.len() {
                end = char_at(pattern, i).to_vec();
                i += end.len();
            }

            bracket.items.push(BracketItem::Range(c, end));
            continue;
        }

        bracket.items.push(BracketItem::Char(c));
    }
}

fn class_matches(name: &[u8], c: &[u8]) -> bool {
    if c.len() != 1 {
        return false;
    }

    let c = c[0];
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

/// Returns true if `i` is not in the middle of a UTF-8 character.
fn is_char_boundary(text: &[u8], i: usize) -> bool {
    i == text.len() || (text[i] & 0xc0) != 0x80
}

/// Returns the complete UTF-8 character at `start`.
fn char_at(text: &[u8], start: usize) -> &[u8] {
    let len = char_len(&text[start..]);
    &text[start..start + len]
}

/// Returns the length of the UTF-8 character starting at `text[0]`.
pub fn char_len(text: &[u8]) -> usize {
    let len = match text[0] {
        0xc0..=0xdf => 2,
        0xe0..=0xef => 3,
        0xf0..=0xf7 => 4,
        _ => 1,
    };

    len.min(text.len())
}

/// Matches with backtracking on the last `*`.
///
/// See Russ Cox, "Glob Matching Can Be Simple And Fast Too":
/// <https://research.swtch.com/glob>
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
                Token::Bracket(bracket) => {
                    let c = char_at(text, t);
                    if bracket.matches(c) {
                        p += 1;
                        t += c.len();
                        continue;
                    }
                }
                _ => {}
            }
        }

        // Let the last `*` consume one more character and retry.
        let Some((star_p, star_t)) = star else {
            return false;
        };

        let next = star_t + char_len(&text[star_t..]);
        p = star_p + 1;
        t = next;
        star = Some((star_p, next));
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
    fn multibyte_brackets() {
        assert!(matches("[é]".as_bytes(), "é".as_bytes()));
        assert!(!matches("[é]".as_bytes(), "à".as_bytes()));
        assert!(!matches("[À]".as_bytes(), "é".as_bytes()));
        assert!(matches("[!à]".as_bytes(), "é".as_bytes()));
        assert!(matches("[é-ë]".as_bytes(), "ê".as_bytes()));
    }

    #[test]
    fn collating_symbols_and_equivalence_classes() {
        assert!(matches(b"[[.a.]]", b"a"));
        assert!(!matches(b"[[.a.]]", b"b"));
        assert!(matches(b"[[=a=]x]", b"x"));
        assert!(matches(b"[[.a.]-[.c.]]", b"b"));
        assert!(matches(b"[[.]", b"."));
    }

    #[test]
    fn prefix_and_suffix() {
        assert_eq!(match_suffix(b".*", b"a.tar.gz", false), Some(5));
        assert_eq!(match_suffix(b".*", b"a.tar.gz", true), Some(1));
        assert_eq!(match_prefix(b"*/", b"/usr/bin", false), Some(1));
        assert_eq!(match_prefix(b"*/", b"/usr/bin", true), Some(5));
    }
}
