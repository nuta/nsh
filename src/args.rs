//! A small command-line option parser for the shell itself and builtins.
//!
//! It follows the POSIX Utility Syntax Guidelines: options can be grouped
//! (`-LP`), `--` ends the options, and a lone `-` is an operand. The caller
//! decides which options are valid by matching on what `next` returns.
use std::fmt;


/// An option character with its prefix.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Opt {
    /// `-x`
    Minus(u8),
    /// `+x` (only with `ArgParser::with_plus`)
    Plus(u8),
}

/// Formats the option as typed, like `-x`.
impl fmt::Display for Opt {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Opt::Minus(c) => write!(f, "-{}", *c as char),
            Opt::Plus(c) => write!(f, "+{}", *c as char),
        }
    }
}

pub struct ArgParser<'a> {
    argv: &'a [Vec<u8>],
    allow_plus: bool,
    /// The word being parsed.
    index: usize,
    /// The position inside a grouped option like `-LP` (0 if not in one).
    pos: usize,
    /// Words taken by `next_word` while in the middle of a group. They are
    /// skipped when the group ends.
    taken: usize,
    /// Whether the options ended with `--`.
    double_dash: bool,
}

impl<'a> ArgParser<'a> {
    /// Creates a parser over `argv`, skipping `argv[0]` (the command name).
    pub fn new(argv: &'a [Vec<u8>]) -> ArgParser<'a> {
        ArgParser {
            argv,
            allow_plus: false,
            index: 1,
            pos: 0,
            taken: 0,
            double_dash: false,
        }
    }

    /// Like `new`, but also accepts `+x` options (`set` and the shell itself).
    pub fn with_plus(argv: &'a [Vec<u8>]) -> ArgParser<'a> {
        let mut parser = ArgParser::new(argv);
        parser.allow_plus = true;
        parser
    }

    /// Returns the next option, or None at the first operand, `--`, or `-`.
    pub fn next(&mut self) -> Option<Opt> {
        // Start a new word.
        if self.pos == 0 {
            let word = self.argv.get(self.index)?;
            if word == b"--" {
                self.index += 1;
                self.double_dash = true;
                return None;
            }

            let prefixed =
                word.first() == Some(&b'-') || (self.allow_plus && word.first() == Some(&b'+'));
            if word.len() < 2 || !prefixed {
                return None;
            }

            self.pos = 1;
        }

        // Take the next character in the word.
        let word = &self.argv[self.index];
        let c = word[self.pos];
        self.pos += 1;
        if self.pos >= word.len() {
            self.index += 1 + self.taken;
            self.pos = 0;
            self.taken = 0;
        }

        if word[0] == b'+' {
            Some(Opt::Plus(c))
        } else {
            Some(Opt::Minus(c))
        }
    }

    /// Takes the next word as an option argument, like `set -o name`.
    /// Options grouped after it (`-ox name`) are still parsed.
    pub fn next_word(&mut self) -> Option<&'a [u8]> {
        // The group has ended: take the word right after it.
        if self.pos == 0 {
            let word = self.argv.get(self.index)?;
            self.index += 1;
            return Some(word);
        }

        // In the middle of a group: take a word after it, and skip it later.
        let word = self.argv.get(self.index + 1 + self.taken)?;
        self.taken += 1;
        Some(word)
    }

    /// Takes the option-argument of an option. It is either the rest of the
    /// same word (e.g. `-d:` or `-rd:`) or the next word.
    pub fn option_argument(&mut self) -> Option<&'a [u8]> {
        if self.pos == 0 {
            return self.next_word();
        }

        let word = self.argv.get(self.index)?;
        let argument = &word[self.pos..];
        self.index += 1 + self.taken;
        self.pos = 0;
        self.taken = 0;
        Some(argument)
    }

    /// The remaining operands.
    pub fn operands(&self) -> &'a [Vec<u8>] {
        &self.argv[self.index..]
    }

    /// Whether the options ended with `--`.
    pub fn saw_double_dash(&self) -> bool {
        self.double_dash
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn words(words: &[&str]) -> Vec<Vec<u8>> {
        let mut argv = Vec::new();
        for word in words {
            argv.push(word.as_bytes().to_vec());
        }

        argv
    }

    #[test]
    fn grouped_options() {
        let argv = words(&["cmd", "-ab", "-c", "x", "-d"]);
        let mut parser = ArgParser::new(&argv);
        assert_eq!(parser.next(), Some(Opt::Minus(b'a')));
        assert_eq!(parser.next(), Some(Opt::Minus(b'b')));
        assert_eq!(parser.next(), Some(Opt::Minus(b'c')));
        assert_eq!(parser.next(), None);
        assert_eq!(parser.operands(), &argv[3..]);
    }

    #[test]
    fn double_dash_and_lone_dash() {
        let argv = words(&["cmd", "-a", "--", "-b"]);
        let mut parser = ArgParser::new(&argv);
        assert_eq!(parser.next(), Some(Opt::Minus(b'a')));
        assert_eq!(parser.next(), None);
        assert!(parser.saw_double_dash());
        assert_eq!(parser.operands(), &argv[3..]);

        let argv = words(&["cd", "-"]);
        let mut parser = ArgParser::new(&argv);
        assert_eq!(parser.next(), None);
        assert!(!parser.saw_double_dash());
        assert_eq!(parser.operands(), &argv[1..]);
    }

    #[test]
    fn plus() {
        let argv = words(&["set", "+x", "-e"]);
        let mut parser = ArgParser::new(&argv);
        assert_eq!(parser.next(), None);

        let mut parser = ArgParser::with_plus(&argv);
        assert_eq!(parser.next(), Some(Opt::Plus(b'x')));
        assert_eq!(parser.next(), Some(Opt::Minus(b'e')));
        assert_eq!(parser.next(), None);
    }

    #[test]
    fn next_word() {
        // `-o name` and `-oxo b c`: the word is taken after the group.
        let argv = words(&["set", "-o", "a", "-oxo", "b", "c", "rest"]);
        let mut parser = ArgParser::new(&argv);
        assert_eq!(parser.next(), Some(Opt::Minus(b'o')));
        assert_eq!(parser.next_word(), Some(&b"a"[..]));
        assert_eq!(parser.next(), Some(Opt::Minus(b'o')));
        assert_eq!(parser.next_word(), Some(&b"b"[..]));
        assert_eq!(parser.next(), Some(Opt::Minus(b'x')));
        assert_eq!(parser.next(), Some(Opt::Minus(b'o')));
        assert_eq!(parser.next_word(), Some(&b"c"[..]));
        assert_eq!(parser.next(), None);
        assert_eq!(parser.operands(), &argv[6..]);

        // A missing word.
        let argv = words(&["set", "-o"]);
        let mut parser = ArgParser::new(&argv);
        assert_eq!(parser.next(), Some(Opt::Minus(b'o')));
        assert_eq!(parser.next_word(), None);
    }
}
