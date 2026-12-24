use std::str;

use crate::ast::List;

/// A word as written in the source, before expansion.
#[derive(Debug, Clone, Default)]
pub struct Word {
    pub parts: Vec<WordPart>,
    /// The exact source bytes of the word (used for here-document delimiters).
    pub raw: Vec<u8>,
}

impl PartialEq for Word {
    fn eq(&self, other: &Word) -> bool {
        self.parts == other.parts
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum WordPart {
    /// Unquoted text.
    Literal(Vec<u8>),
    /// Text quoted by single quotes, `$'...'`, or a backslash.
    Quoted(Vec<u8>),
    /// `"..."`.
    DoubleQuoted(Vec<WordPart>),
    /// `$name` or `${...}`.
    Param(Param),
    /// `$(...)` or `` `...` ``.
    CommandSubst(List),
    /// `$((...))`.
    Arith(Word),
}

#[derive(Debug, Clone, PartialEq)]
pub struct Param {
    pub name: String,
    pub op: ParamOp,
    /// `:` in `${x:-word}`: treat an empty value as unset.
    pub colon: bool,
    pub word: Word,
    /// The length in `${x:offset:length}`, or the replacement in
    /// `${x/pattern/replacement}`.
    pub second: Option<Word>,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum ParamOp {
    /// `$x` or `${x}`
    Plain,
    /// `${#x}`
    Length,
    /// `${x-word}`
    Default,
    /// `${x=word}`
    Assign,
    /// `${x?word}`
    Error,
    /// `${x+word}`
    Alternative,
    /// `${x%word}`
    RemoveSmallestSuffix,
    /// `${x%%word}`
    RemoveLargestSuffix,
    /// `${x#word}`
    RemoveSmallestPrefix,
    /// `${x##word}`
    RemoveLargestPrefix,
    /// `${x:offset}` and `${x:offset:length}` (Bash). `word` is the offset.
    Substring,
    /// `${x/pattern/replacement}` (Bash): the first match.
    Replace,
    /// `${x//pattern/replacement}`: all matches.
    ReplaceAll,
    /// `${x/#pattern/replacement}`: a match at the start.
    ReplacePrefix,
    /// `${x/%pattern/replacement}`: a match at the end.
    ReplaceSuffix,
}

impl Word {
    /// A plain unquoted word, like the `1` of the `2>&1` added by `|&`.
    pub fn from_literal(text: &[u8]) -> Word {
        Word {
            parts: vec![WordPart::Literal(text.to_vec())],
            raw: text.to_vec(),
        }
    }

    /// Returns the text if the word is a plain unquoted literal.
    pub fn literal(&self) -> Option<&[u8]> {
        if self.parts.len() != 1 {
            return None;
        }

        match &self.parts[0] {
            WordPart::Literal(text) => Some(text),
            _ => None,
        }
    }

    /// Splits `name=value` into the name and the value word.
    pub fn assignment(&self) -> Option<(String, Word)> {
        let Some(WordPart::Literal(first)) = self.parts.first() else {
            return None;
        };

        let Some(eq) = find_byte(first, b'=') else {
            return None;
        };

        if !is_name(&first[..eq]) {
            return None;
        }

        // The value is the rest of the first part followed by the other parts.
        let mut parts = Vec::new();
        if eq + 1 < first.len() {
            parts.push(WordPart::Literal(first[eq + 1..].to_vec()));
        }

        for part in &self.parts[1..] {
            parts.push(part.clone());
        }

        let Ok(name) = str::from_utf8(&first[..eq]) else {
            return None;
        };

        // The source of the value also follows the first `=`.
        let raw = match find_byte(&self.raw, b'=') {
            Some(eq) => self.raw[eq + 1..].to_vec(),
            None => Vec::new(),
        };

        Some((name.to_string(), Word { parts, raw }))
    }

    /// Returns the here-document delimiter after quote removal, and whether
    /// any part of it was quoted.
    pub fn heredoc_delimiter(&self) -> (Vec<u8>, bool) {
        if !self.raw.is_empty() {
            // Quotes nested in substitutions still quote part of the word,
            // but line continuations were removed before token recognition.
            let mut quoted = false;
            let mut i = 0;
            while i < self.raw.len() {
                if self.raw[i] == b'\\' && self.raw.get(i + 1) == Some(&b'\n') {
                    i += 2;
                    continue;
                }

                if matches!(self.raw[i], b'\'' | b'"' | b'\\') {
                    quoted = true;
                }

                i += 1;
            }

            return (quote_remove(&self.raw), quoted);
        }

        // Fallback for programmatically constructed words.
        let mut quoted = false;
        let mut text = Vec::new();
        for part in &self.parts {
            if matches!(part, WordPart::Quoted(_) | WordPart::DoubleQuoted(_)) {
                quoted = true;
            }

            part.unquote_into(&mut text);
        }

        (text, quoted)
    }
}

/// Removes quotes from a raw word without performing expansions.
fn quote_remove(raw: &[u8]) -> Vec<u8> {
    let mut output = Vec::new();
    let mut i = 0;
    while i < raw.len() {
        match raw[i] {
            b'\'' => {
                // Single quotes: copy literally until the closing quote.
                i += 1;
                while i < raw.len() && raw[i] != b'\'' {
                    output.push(raw[i]);
                    i += 1;
                }

                if i < raw.len() {
                    i += 1;
                }
            }
            b'"' => {
                // Double quotes: remove quotes and escapes of special chars.
                i += 1;
                while i < raw.len() && raw[i] != b'"' {
                    if raw[i] == b'\\'
                        && i + 1 < raw.len()
                        && matches!(raw[i + 1], b'$' | b'`' | b'"' | b'\\' | b'\n')
                    {
                        if raw[i + 1] != b'\n' {
                            output.push(raw[i + 1]);
                        }

                        i += 2;
                        continue;
                    }

                    output.push(raw[i]);
                    i += 1;
                }

                if i < raw.len() {
                    i += 1;
                }
            }
            b'\\' => {
                // Outside quotes, a backslash quotes the next character.
                if i + 1 < raw.len() {
                    if raw[i + 1] != b'\n' {
                        output.push(raw[i + 1]);
                    }

                    i += 2;
                } else {
                    output.push(b'\\');
                    i += 1;
                }
            }
            b'$' if i + 1 < raw.len() && raw[i + 1] == b'\'' => {
                // Dollar-single-quotes: process escapes and drop the quotes.
                let start = i;
                i += 2;
                while i < raw.len() {
                    if raw[i] == b'\\' {
                        i += 2;
                        continue;
                    }

                    if raw[i] == b'\'' {
                        i += 1;
                        break;
                    }

                    i += 1;
                }

                let end = i.min(raw.len());
                output.extend_from_slice(&crate::lexer::decode_dollar_single_quoted(
                    &raw[start..end],
                ));
            }
            c => {
                output.push(c);
                i += 1;
            }
        }
    }

    output
}

impl WordPart {
    /// Appends the source-like text of the part with quotes removed.
    fn unquote_into(&self, out: &mut Vec<u8>) {
        match self {
            WordPart::Literal(text) | WordPart::Quoted(text) => out.extend_from_slice(text),
            WordPart::DoubleQuoted(parts) => {
                for part in parts {
                    part.unquote_into(out);
                }
            }
            WordPart::Param(param) => {
                out.push(b'$');
                out.extend_from_slice(param.name.as_bytes());
            }
            WordPart::CommandSubst(_) | WordPart::Arith(_) => {}
        }
    }
}

pub fn find_byte(text: &[u8], needle: u8) -> Option<usize> {
    for (i, b) in text.iter().enumerate() {
        if *b == needle {
            return Some(i);
        }
    }

    None
}

/// Returns true if `text` is a non-empty string of ASCII digits.
pub fn is_digits(text: &[u8]) -> bool {
    if text.is_empty() {
        return false;
    }

    for c in text {
        if !c.is_ascii_digit() {
            return false;
        }
    }

    true
}

/// Returns true if `text` is a valid variable name.
pub fn is_name(text: &[u8]) -> bool {
    if text.is_empty() || text[0].is_ascii_digit() {
        return false;
    }

    for b in text {
        if !(b.is_ascii_alphanumeric() || *b == b'_') {
            return false;
        }
    }

    true
}
