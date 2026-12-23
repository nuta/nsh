//! Syntax highlighting of the line being edited.
//!
//! The line is split by `crate::cmdline`, the same scanner Tab completion
//! uses, and each character gets a `Style`. A command name is looked up as
//! the shell would run it, so that a typo shows up before Enter.
use std::collections::HashMap;
use std::collections::HashSet;
use std::ops::Range;

use crate::cmdline::Quote;
use crate::cmdline::SegmentKind;
use crate::cmdline::Token;
use crate::cmdline::TokenKind;
use crate::cmdline::TokenVec;
use crate::cmdline::Word;
use crate::complete::Env;
use crate::process;

/// How a character of the line is drawn.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Style {
    Plain,
    /// A command name which exists.
    Command,
    /// A command name which was not found.
    Missing,
    /// A reserved word like `if` or `done`.
    Keyword,
    /// Quoted text, with its quotes.
    String,
    /// `$name` and backslash escapes.
    Special,
    /// Separators and redirection operators.
    Operator,
    Comment,
}

impl Style {
    /// Returns the escape sequence which starts drawing in this style.
    pub fn sgr(self) -> &'static [u8] {
        match self {
            Style::Plain => b"\x1b[0m",
            Style::Command => b"\x1b[0;32m",
            Style::Missing => b"\x1b[0;31m",
            Style::Keyword => b"\x1b[0;34m",
            Style::String => b"\x1b[0;33m",
            Style::Special => b"\x1b[0;36m",
            Style::Operator => b"\x1b[0;35m",
            Style::Comment => b"\x1b[0;90m",
        }
    }
}

/// Every reserved word, wherever it appears as a command name.
const RESERVED_WORDS: &[&str] = &[
    "!", "{", "}", "case", "do", "done", "elif", "else", "esac", "fi", "for", "if", "in", "then", "until", "while",
];

pub struct Highlighter {
    /// Builtins, functions and aliases.
    names: HashSet<String>,
    path: Vec<u8>,
    home: Option<Vec<u8>>,
    /// Whether a name was found in PATH, to look it up once per prompt.
    found: HashMap<String, bool>,
}

impl Highlighter {
    pub fn new(env: &Env) -> Highlighter {
        // Collect the names which need no lookup in PATH.
        let mut names = HashSet::new();
        for list in [&env.builtins, &env.functions, &env.aliases] {
            for name in list {
                names.insert(name.clone());
            }
        }

        Highlighter {
            names,
            path: env.path.clone(),
            home: env.home.clone(),
            found: HashMap::new(),
        }
    }

    /// Returns the style of each character of `text` from `start` on. The
    /// text before `start` (the earlier lines of the command) is scanned
    /// too, as a quote may be open since then.
    pub fn styles(&mut self, text: &[char], start: usize) -> Vec<Style> {
        let mut styles = vec![Style::Plain; text.len()];
        let tokens = TokenVec::parse(text);
        for token in tokens.tokens() {
            // Tokens which end before the line are already drawn.
            if token.range.end <= start {
                continue;
            }

            match token.kind {
                TokenKind::Space => {}
                TokenKind::Separator | TokenKind::Redirect | TokenKind::Word(Word::Fd) => {
                    fill(&mut styles, token.range.clone(), Style::Operator);
                }
                TokenKind::Comment => fill(&mut styles, token.range.clone(), Style::Comment),
                TokenKind::Word(Word::Command) => self.command_word(&mut styles, token, text),
                TokenKind::Word(Word::Prefix) => {
                    // A reserved word, or an assignment.
                    if is_reserved(&token.content(text)) {
                        fill(&mut styles, token.range.clone(), Style::Keyword);
                    } else {
                        segment_styles(&mut styles, token);
                    }
                }
                TokenKind::Word(_) => segment_styles(&mut styles, token),
            }
        }

        styles.split_off(start)
    }

    /// Styles the command name by whether it exists.
    fn command_word(&mut self, styles: &mut [Style], token: &Token, text: &[char]) {
        // A name made by an expansion cannot be known before running it.
        for segment in &token.segments {
            if matches!(segment.kind, SegmentKind::Parameter { .. }) {
                segment_styles(styles, token);
                return;
            }
        }

        let name = token.content(text);
        let style = if is_reserved(&name) {
            Style::Keyword
        } else if self.exists(token, &name, text) {
            Style::Command
        } else {
            Style::Missing
        };

        fill(styles, token.range.clone(), style);
    }

    /// Returns true if `name` can be run as a command.
    fn exists(&mut self, token: &Token, name: &str, text: &[char]) -> bool {
        if name.is_empty() {
            return false;
        }

        if self.names.contains(name) {
            return true;
        }

        // A name with a slash is a path, perhaps starting with `~/`.
        if name.contains('/') {
            let mut path = name.as_bytes().to_vec();
            if token.starts_with_tilde(text)
                && let Some(home) = &self.home
            {
                path.splice(..1, home.iter().copied());
            }

            return process::is_executable_file(&path);
        }

        if let Some(found) = self.found.get(name) {
            return *found;
        }

        let found = process::find_in_path(&self.path, name.as_bytes()).is_some();
        self.found.insert(name.to_string(), found);
        found
    }
}

/// Styles the quotes, parameters and escapes in a word.
fn segment_styles(styles: &mut [Style], token: &Token) {
    for segment in &token.segments {
        let style = match segment.kind {
            SegmentKind::QuoteOpen | SegmentKind::QuoteClose => Style::String,
            SegmentKind::Parameter { .. } => Style::Special,
            // `'\''` in single quotes is part of the string.
            SegmentKind::Escape if segment.quote == Quote::Single => Style::String,
            SegmentKind::Escape => Style::Special,
            SegmentKind::Text if segment.quote != Quote::None => Style::String,
            SegmentKind::Text => Style::Plain,
        };

        fill(styles, segment.range.clone(), style);
    }
}

fn fill(styles: &mut [Style], range: Range<usize>, style: Style) {
    for i in range {
        styles[i] = style;
    }
}

fn is_reserved(name: &str) -> bool {
    RESERVED_WORDS.contains(&name)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn highlighter() -> Highlighter {
        let env = Env {
            path: b"/bin:/usr/bin".to_vec(),
            builtins: vec!["echo".to_string(), "cd".to_string()],
            functions: vec!["myfunc".to_string()],
            ..Env::default()
        };
        Highlighter::new(&env)
    }

    /// Returns the style of each character of `text`, as one letter each.
    fn letters(text: &str) -> String {
        let line: Vec<char> = text.chars().collect();
        let mut out = String::new();
        for style in highlighter().styles(&line, 0) {
            out.push(match style {
                Style::Plain => '.',
                Style::Command => 'c',
                Style::Missing => 'm',
                Style::Keyword => 'k',
                Style::String => 's',
                Style::Special => '$',
                Style::Operator => 'o',
                Style::Comment => '#',
            });
        }

        out
    }

    #[test]
    fn commands_and_arguments() {
        assert_eq!(letters("echo hi"), "cccc...");
        assert_eq!(letters("myfunc"), "cccccc");
        assert_eq!(letters("sh -c"), "cc...");
        assert_eq!(letters("no-such-cmd-x a"), "mmmmmmmmmmmmm..");
        assert_eq!(letters("/bin/sh"), "ccccccc");
        assert_eq!(letters("/no/such"), "mmmmmmmm");
    }

    #[test]
    fn quotes_and_parameters() {
        assert_eq!(letters("echo 'a b' \"$x\""), "cccc.sssss.s$$s");
        assert_eq!(letters("echo a\\ b"), "cccc..$$.");
        assert_eq!(letters("echo \"abc"), "cccc.ssss");
    }

    #[test]
    fn a_command_from_an_expansion_is_unknown() {
        assert_eq!(letters("$cmd a"), "$$$$..");
    }

    #[test]
    fn keywords_and_operators() {
        assert_eq!(letters("if true; then echo; fi"), "kk.cccco.kkkk.cccco.kk");
        assert_eq!(letters("echo a 2>f | cat"), "cccc...oo..o.ccc");
        assert_eq!(letters("A=1 echo"), "....cccc");
    }

    #[test]
    fn comments() {
        assert_eq!(letters("echo # x"), "cccc.###");
    }

    #[test]
    fn continues_from_earlier_lines() {
        let line: Vec<char> = "echo 'a\nb' c".chars().collect();
        let styles = highlighter().styles(&line, 8);
        assert_eq!(styles, [Style::String, Style::String, Style::Plain, Style::Plain]);
    }

}
