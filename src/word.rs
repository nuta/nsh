use crate::ast::List;

/// A word as written in the source, before expansion.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct Word {
    pub parts: Vec<WordPart>,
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
}

impl Word {
    #[cfg(test)]
    pub fn from_literal(text: &[u8]) -> Word {
        Word {
            parts: vec![WordPart::Literal(text.to_vec())],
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

        let name = String::from_utf8_lossy(&first[..eq]).into_owned();
        Some((name, Word { parts }))
    }

    /// Returns the here-document delimiter after quote removal, and whether
    /// any part of it was quoted.
    pub fn heredoc_delimiter(&self) -> (Vec<u8>, bool) {
        let mut text = Vec::new();
        let mut quoted = false;
        for part in &self.parts {
            if !matches!(part, WordPart::Literal(_)) {
                quoted = true;
            }

            part.unquote_into(&mut text);
        }

        (text, quoted)
    }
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
