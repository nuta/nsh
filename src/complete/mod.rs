//! Tab completion.
//!
//! Completion is a pipeline of pure steps, so that each can be tested (and
//! replaced) on its own, and none of them knows about the terminal:
//!
//! - `context`: scans the line up to the cursor into a `Context`: what kind
//!   of word is being typed, and which part of it to replace.
//! - `source`: picks the `Source` to complete a `Context` from, and collects
//!   its `Candidate`s from the shell state (`Env`) and the file system.
//! - `Outcome::new`: decides what Tab does with the candidates (insert, or
//!   list). `Candidate::insert_text` quotes the inserted text.
//!
//! The menu which shows the list is `crate::prompt::menu`.
//!
//! The shell state is copied into an `Env` before each prompt, as the
//! line editor has no access to the `Shell`.
mod context;
mod source;

use crate::cmdline::Quote;
use crate::lexer::Aliases;
use crate::prompt::menu::MenuItem;
use context::Context;
use source::Source;

/// The shell state candidates are made from.
#[derive(Default)]
pub struct Env {
    pub home: Option<Vec<u8>>,
    pub path: Vec<u8>,
    pub builtins: Vec<String>,
    pub functions: Vec<String>,
    pub aliases: Aliases,
    pub vars: Vec<String>,
}

impl Env {
    /// Returns the command names which need no lookup in PATH: builtins,
    /// functions and aliases.
    pub fn command_names(&self) -> Vec<String> {
        let mut names = self.builtins.clone();
        names.extend_from_slice(&self.functions);
        for name in self.aliases.keys() {
            names.push(name.clone());
        }

        names
    }
}

/// What to add after a completed name.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Suffix {
    None,
    /// A space, to start the next word.
    Space,
    /// A slash after a directory, to go on with the path.
    Slash,
    /// A closing brace, for `${name`.
    Brace,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Candidate {
    /// The name as is, without quoting.
    pub value: String,
    pub suffix: Suffix,
}

impl Candidate {
    /// Returns the name to show in the menu. Directories have a slash.
    fn label(&self) -> String {
        let mut label = self.value.clone();
        if self.suffix == Suffix::Slash {
            label.push('/');
        }

        label
    }

    /// Returns the text to put in the line: the name, closing quote or
    /// brace, and what follows it.
    fn insert_text(&self, ctx: &Context) -> String {
        let mut text = ctx.quote.escape(&self.value);
        let closer = match (self.suffix, ctx.quote) {
            (Suffix::Brace, _) => Some('}'),
            (Suffix::Space, Quote::Single) => Some('\''),
            (Suffix::Space, Quote::Double) => Some('"'),
            _ => None,
        };

        if let Some(closer) = closer {
            // The word is already closed after the cursor.
            if ctx.next == Some(closer) {
                return text;
            }

            text.push(closer);
        }

        match self.suffix {
            Suffix::Space => text.push(' '),
            Suffix::Slash => text.push('/'),
            Suffix::None | Suffix::Brace => {}
        }

        text
    }
}

/// What the line editor should do.
#[derive(Debug, PartialEq)]
pub enum Outcome {
    /// Nothing to complete.
    None,
    /// Replace the text from `Completion::start` to the cursor with this.
    Insert(String),
    /// Let the user pick what to replace the text with.
    List(Vec<MenuItem>),
}

impl Outcome {
    /// Returns what to do with `candidates` (sorted, without duplicates).
    pub fn new(ctx: &Context, candidates: &[Candidate]) -> Outcome {
        if candidates.is_empty() {
            return Outcome::None;
        }

        // A single candidate is completed, and the word is finished.
        if candidates.len() == 1 {
            return Outcome::Insert(candidates[0].insert_text(ctx));
        }

        // Find the longest prefix shared by all the candidates.
        let mut common = candidates[0].value.clone();
        for candidate in candidates {
            while !candidate.value.starts_with(&common) {
                common.pop();
            }
        }

        // Complete as far as the candidates agree, or else list them.
        if common.len() > ctx.prefix.len() {
            return Outcome::Insert(ctx.quote.escape(&common));
        }

        let mut items = Vec::new();
        for candidate in candidates {
            items.push(MenuItem {
                label: candidate.label(),
                insert: candidate.insert_text(ctx),
            });
        }

        Outcome::List(items)
    }
}

pub struct Completion {
    /// The index in the line where the text to replace starts.
    pub start: usize,
    pub outcome: Outcome,
}

impl Completion {
    /// Completes the word before `cursor` in `line`.
    pub fn new(line: &[char], cursor: usize, env: &Env) -> Completion {
        let ctx = Context::new(line, cursor, &env.aliases);

        let mut candidates = Vec::new();
        if let Some(source) = Source::new(&ctx) {
            candidates = source.candidates(&ctx, env);
        }

        candidates.sort_by(|a, b| a.value.cmp(&b.value));
        candidates.dedup_by(|a, b| a.value == b.value);

        Completion {
            start: ctx.replace_start,
            outcome: Outcome::new(&ctx, &candidates),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::complete::context::Position;

    fn env() -> Env {
        Env {
            builtins: vec!["echo".to_string(), "exit".to_string(), "export".to_string()],
            path: b"/nonexistent".to_vec(),
            vars: vec!["HOME".to_string(), "HOSTNAME".to_string()],
            ..Env::default()
        }
    }

    fn run(text: &str) -> Completion {
        let line: Vec<char> = text.chars().collect();
        Completion::new(&line, line.len(), &env())
    }

    /// Returns the text to insert for each listed item.
    fn listed(text: &str) -> Vec<String> {
        let Outcome::List(items) = run(text).outcome else {
            panic!("not a list: {}", text);
        };

        let mut inserts = Vec::new();
        for item in items {
            inserts.push(item.insert);
        }

        inserts
    }

    #[test]
    fn completes_a_command() {
        let result = run("ech");
        assert_eq!(result.start, 0);
        assert_eq!(result.outcome, Outcome::Insert("echo ".to_string()));
    }

    #[test]
    fn completes_up_to_the_common_prefix() {
        let result = run("expo");
        assert_eq!(result.outcome, Outcome::Insert("export ".to_string()));

        let result = run("ec");
        assert_eq!(result.outcome, Outcome::Insert("echo ".to_string()));
    }

    #[test]
    fn lists_when_ambiguous() {
        // `echo`, `exit` and `export` share only `e`.
        assert_eq!(listed("e"), ["echo ", "exit ", "export "]);

        // `exit` and `export` share only `ex`.
        assert_eq!(listed("ex"), ["exit ", "export "]);
    }

    #[test]
    fn completes_variables() {
        let result = run("echo $HOM");
        assert_eq!(result.start, 6);
        assert_eq!(result.outcome, Outcome::Insert("HOME".to_string()));

        assert_eq!(listed("echo $HO"), ["HOME", "HOSTNAME"]);
    }

    #[test]
    fn nothing_matches() {
        assert_eq!(run("zzz").outcome, Outcome::None);
        assert_eq!(run("echo $ZZ").outcome, Outcome::None);
    }

    fn ctx(prefix: &str, quote: Quote) -> Context {
        Context {
            position: Position::Argument,
            words: vec!["ls".to_string()],
            replace_start: 0,
            quote,
            dir: String::new(),
            tilde: false,
            prefix: prefix.to_string(),
            next: None,
        }
    }

    fn file(name: &str) -> Candidate {
        Candidate {
            value: name.to_string(),
            suffix: Suffix::Space,
        }
    }

    fn dir(name: &str) -> Candidate {
        Candidate {
            value: name.to_string(),
            suffix: Suffix::Slash,
        }
    }

    #[test]
    fn no_candidates() {
        assert_eq!(Outcome::new(&ctx("x", Quote::None), &[]), Outcome::None);
    }

    #[test]
    fn single_candidate_finishes_the_word() {
        let out = Outcome::new(&ctx("fo", Quote::None), &[file("foo")]);
        assert_eq!(out, Outcome::Insert("foo ".to_string()));

        let out = Outcome::new(&ctx("sr", Quote::None), &[dir("src")]);
        assert_eq!(out, Outcome::Insert("src/".to_string()));
    }

    #[test]
    fn single_candidate_closes_the_quote() {
        let out = Outcome::new(&ctx("my", Quote::Double), &[file("my file")]);
        assert_eq!(out, Outcome::Insert("my file\" ".to_string()));

        let out = Outcome::new(&ctx("my", Quote::Single), &[file("my file")]);
        assert_eq!(out, Outcome::Insert("my file' ".to_string()));

        // A directory keeps the quote open to go on typing the path.
        let out = Outcome::new(&ctx("my", Quote::Double), &[dir("my dir")]);
        assert_eq!(out, Outcome::Insert("my dir/".to_string()));
    }

    #[test]
    fn existing_closer_is_not_added_again() {
        let mut quoted = ctx("my", Quote::Double);
        quoted.next = Some('"');
        assert_eq!(Outcome::new(&quoted, &[file("my file")]), Outcome::Insert("my file".to_string()));

        let mut braced = ctx("HO", Quote::None);
        braced.next = Some('}');
        let candidate = Candidate {
            value: "HOME".to_string(),
            suffix: Suffix::Brace,
        };
        assert_eq!(Outcome::new(&braced, &[candidate]), Outcome::Insert("HOME".to_string()));
    }

    #[test]
    fn variables_do_not_add_a_space() {
        let candidate = Candidate {
            value: "HOME".to_string(),
            suffix: Suffix::None,
        };
        let out = Outcome::new(&ctx("HO", Quote::None), &[candidate]);
        assert_eq!(out, Outcome::Insert("HOME".to_string()));
    }

    #[test]
    fn several_candidates_complete_the_common_prefix() {
        let out = Outcome::new(&ctx("f", Quote::None), &[file("foo1"), file("foo2")]);
        assert_eq!(out, Outcome::Insert("foo".to_string()));
    }

    #[test]
    fn several_candidates_without_progress_are_listed() {
        let out = Outcome::new(&ctx("foo", Quote::None), &[file("foo1"), file("foo2")]);
        assert!(matches!(out, Outcome::List(_)));

        // A candidate equal to the prefix leaves nothing to add.
        let out = Outcome::new(&ctx("ls", Quote::None), &[file("ls"), file("lsof")]);
        assert!(matches!(out, Outcome::List(_)));
    }

    #[test]
    fn listed_directories_show_a_slash() {
        let out = Outcome::new(&ctx("s", Quote::None), &[dir("s a"), file("sb")]);
        let Outcome::List(items) = out else {
            panic!("not a list: {:?}", out);
        };

        assert_eq!(items[0].label, "s a/");
        assert_eq!(items[0].insert, "s\\ a/");
        assert_eq!(items[1].label, "sb");
        assert_eq!(items[1].insert, "sb ");
    }

    #[test]
    fn common_prefix_is_by_character() {
        let out = Outcome::new(&ctx("", Quote::None), &[file("あいう"), file("あいえ")]);
        assert_eq!(out, Outcome::Insert("あい".to_string()));
    }
}
