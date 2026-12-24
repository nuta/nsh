//! The command line being edited, understood well enough for completion
//! and syntax highlighting.
//!
//! This is not the shell's `crate::lexer` and `crate::parser`, and builds
//! no AST. It parses the half-typed text in the line editor: it never fails
//! (an open quote is just an open quote), keeps the position of everything,
//! and does not expand aliases or read input.
//!
//! `TokenVec::parse` splits a line into `Token`s: words, operators, spaces, comments.
//! A word knows what it is in its command (the command name, an argument, ...;
//! see `Word`), and is split further into `Segment`s (quoted text, escapes,
//! `$name`).
//!
//! Positions are indices into the `&[char]` of the line.
mod parse;

use std::ops::Range;

use parse::Parser;

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Quote {
    None,
    Single,
    Double,
}

impl Quote {
    /// Escapes `text` so that it stays literal in this quote state.
    pub fn escape(self, text: &str) -> String {
        let mut out = String::new();
        for (i, c) in text.chars().enumerate() {
            let special = match self {
                Quote::None => match c {
                    ' ' | '\t' | '\\' | '\'' | '"' | '`' | '$' | '&' | '|' | ';' | '<' | '>' | '('
                    | ')' | '*' | '?' | '[' | ']' | '{' | '}' | '!' => true,
                    '~' | '#' => i == 0,
                    _ => false,
                },
                Quote::Double => matches!(c, '"' | '\\' | '$' | '`'),
                // Close the quote, add an apostrophe, and open it again.
                Quote::Single if c == '\'' => {
                    out.push_str("'\\''");
                    continue;
                }
                Quote::Single => false,
            };

            if special {
                out.push('\\');
            }

            out.push(c);
        }

        out
    }
}

/// What a word is in its command.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Word {
    /// The command name.
    Command,
    /// A word before the command name: a reserved word (`if`, `then`, `!`,
    /// ...) or an assignment (`NAME=value`).
    Prefix,
    Argument,
    /// The word after a redirection operator.
    RedirectTarget,
    /// The `2` of `2>file`.
    Fd,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum TokenKind {
    Word(Word),
    /// Blanks between words.
    Space,
    /// Ends a command: `;`, `|`, `&`, `&&`, `||`, `(`, `)` or a newline.
    Separator,
    /// A redirection operator like `>`, `>>` or `2>&` (without the `2`).
    Redirect,
    /// `#` and the rest of the line.
    Comment,
}

/// The tokens of a line. They cover the whole line.
#[derive(Debug, Clone, PartialEq)]
pub struct TokenVec(Vec<Token>);

impl TokenVec {
    pub fn parse(line: &[char]) -> TokenVec {
        Parser::new(line).parse()
    }

    pub fn tokens(&self) -> &[Token] {
        &self.0
    }

    pub fn last(&self) -> Option<&Token> {
        self.0.last()
    }

    /// Returns what a word typed after the last token would be: `Command`,
    /// `Argument` or `RedirectTarget`.
    pub fn next_word(&self) -> Word {
        // Look back at what the command has so far.
        let mut has_target = false;
        for token in self.0.iter().rev() {
            match token.kind {
                TokenKind::Separator => break,
                TokenKind::Word(Word::Command | Word::Argument) => return Word::Argument,
                TokenKind::Word(Word::RedirectTarget) => has_target = true,
                TokenKind::Redirect if !has_target => return Word::RedirectTarget,
                _ => {}
            }
        }

        Word::Command
    }

    /// Returns the command name of the last command, if it has one.
    pub fn command_name(&self) -> Option<&Token> {
        for token in self.0.iter().rev() {
            match token.kind {
                TokenKind::Separator => return None,
                TokenKind::Word(Word::Command) => return Some(token),
                _ => {}
            }
        }

        None
    }

    /// Returns the command name and the arguments of the last command,
    /// unquoted. A word at the end of `line` is left out, as it may still be
    /// being typed.
    pub fn finished_words(&self, line: &[char]) -> Vec<String> {
        let mut words = Vec::new();
        for token in &self.0 {
            match token.kind {
                TokenKind::Separator => words.clear(),
                TokenKind::Word(Word::Command | Word::Argument) if token.range.end < line.len() => {
                    words.push(token.content(line));
                }
                _ => {}
            }
        }

        words
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct Token {
    pub range: Range<usize>,
    pub kind: TokenKind,
    /// The parts of a word. They cover it without gaps. Empty for the
    /// other kinds.
    pub segments: Vec<Segment>,
}

impl Token {
    /// Returns the text of a word with quotes and backslashes removed.
    /// `$name` stays as typed.
    pub fn content(&self, line: &[char]) -> String {
        let mut text = String::new();
        for segment in &self.segments {
            match segment.kind {
                SegmentKind::QuoteOpen | SegmentKind::QuoteClose => {}
                SegmentKind::Escape => {
                    // A lone backslash at the end escapes nothing yet, and
                    // a line continuation is not part of the word.
                    let last = line[segment.range.end - 1];
                    if segment.range.len() > 1 && last != '\n' {
                        text.push(last);
                    }
                }
                SegmentKind::Text | SegmentKind::Parameter { .. } => {
                    for c in &line[segment.range.clone()] {
                        text.push(*c);
                    }
                }
            }
        }

        text
    }

    /// Returns true if the word starts with an unquoted `~/`.
    pub fn starts_with_tilde(&self, line: &[char]) -> bool {
        let Some(first) = self.segments.first() else {
            return false;
        };

        first.kind == SegmentKind::Text && line[first.range.clone()].starts_with(&['~', '/'])
    }
}

/// A part of a word.
#[derive(Debug, Clone, PartialEq)]
pub struct Segment {
    pub range: Range<usize>,
    pub kind: SegmentKind,
    /// The quote state after this segment: for a quote mark, the state it
    /// opens or closes into.
    pub quote: Quote,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum SegmentKind {
    /// Literal characters.
    Text,
    /// A `'` or `"` which starts a quoted string.
    QuoteOpen,
    /// A `'` or `"` which ends a quoted string.
    QuoteClose,
    /// A backslash and the character it escapes. In single quotes, `'\''`,
    /// which stands for an apostrophe. The character is the last one.
    Escape,
    /// `$name`, `${name}`, or a special parameter like `$?`.
    Parameter {
        braced: bool,
        /// Nothing can be added to it: `${name}` or `$?`. Otherwise it is
        /// still being typed.
        closed: bool,
        /// Where the name starts (after `$` or `${`).
        name_start: usize,
    },
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn quoting() {
        assert_eq!(Quote::None.escape("my file"), "my\\ file");
        assert_eq!(Quote::None.escape("a&b;c$d"), "a\\&b\\;c\\$d");
        assert_eq!(Quote::None.escape("~x"), "\\~x");
        assert_eq!(Quote::None.escape("a~x"), "a~x");
        assert_eq!(Quote::None.escape("#x"), "\\#x");
        assert_eq!(Quote::None.escape("plain-1.txt"), "plain-1.txt");

        assert_eq!(Quote::Double.escape("my $file\""), "my \\$file\\\"");
        assert_eq!(Quote::Single.escape("it's"), "it'\\''s");
        assert_eq!(Quote::Single.escape("a b"), "a b");
    }
}
