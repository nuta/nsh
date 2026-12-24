//! Finds out what is being completed from the line up to the cursor.
//!
//! The line is parsed by `crate::cmdline`; this module only picks out the
//! word at the cursor and which part of it to replace. Indices are
//! positions in the `&[char]` of the line.
use crate::cmdline::Quote;
use crate::cmdline::SegmentKind;
use crate::cmdline::Token;
use crate::cmdline::TokenKind;
use crate::cmdline::TokenVec;
use crate::cmdline::Word;
use crate::lexer::Aliases;

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Position {
    /// The first word of a simple command.
    Command,
    /// A later word of a simple command.
    Argument,
    /// A parameter name after `$` or `${`.
    Variable { braced: bool },
    /// The word after a redirection operator.
    RedirectTarget,
    /// Something we cannot complete (e.g. the middle of a quoted word).
    Unsupported,
}

impl Position {
    fn new(word: Word) -> Position {
        match word {
            Word::Command | Word::Prefix => Position::Command,
            Word::Argument | Word::Fd => Position::Argument,
            Word::RedirectTarget => Position::RedirectTarget,
        }
    }
}

#[derive(Debug)]
pub struct Context {
    pub position: Position,
    /// The finished words of the simple command being typed, unquoted: the
    /// command name and its arguments. An alias is replaced with its value.
    pub words: Vec<String>,
    /// Where the text to replace starts. It ends at the cursor.
    pub replace_start: usize,
    /// The quote state at `replace_start`.
    pub quote: Quote,
    /// The directory part of the word, up to and including the last `/`.
    pub dir: String,
    /// `dir` starts with an unquoted `~/`, which the shell expands.
    pub tilde: bool,
    /// The text to complete (from `replace_start` to the cursor), unquoted.
    pub prefix: String,
    /// The character after the cursor.
    pub next: Option<char>,
}

impl Context {
    /// Analyzes `line` up to `cursor`.
    pub fn new(line: &[char], cursor: usize, aliases: &Aliases) -> Context {
        let end = cursor.min(line.len());
        let next = line.get(end).copied();
        let line = &line[..end];
        let tokens = TokenVec::parse(line);

        // Assume nothing is typed yet: a new word starts at the cursor.
        let mut ctx = Context {
            position: Position::new(tokens.next_word()),
            words: Context::finished_words(line, aliases),
            replace_start: end,
            quote: Quote::None,
            dir: String::new(),
            tilde: false,
            prefix: String::new(),
            next,
        };

        // The last token ends at the cursor.
        if let Some(token) = tokens.last() {
            match token.kind {
                TokenKind::Word(word) => {
                    ctx.position = Position::new(word);
                    ctx.set_word(line, token);
                }
                TokenKind::Comment => ctx.position = Position::Unsupported,
                _ => {}
            }
        }

        ctx
    }

    /// Returns the finished words of the last command in `line`, after
    /// replacing its name with the alias value as the shell would.
    fn finished_words(line: &[char], aliases: &Aliases) -> Vec<String> {
        let mut line = line.to_vec();
        let mut tokens = TokenVec::parse(&line);
        let mut used = Vec::new();
        while let Some(token) = tokens.command_name() {
            // Look up the name as typed: a quoted name like `\ls` is not an alias.
            let range = token.range.clone();
            let name = String::from_iter(&line[range.clone()]);
            let Some(value) = aliases.get(&name) else {
                break;
            };

            // The name is still being typed, or the alias refers to itself.
            if range.end == line.len() || used.contains(&name) {
                break;
            }

            // The value may start with another alias: look again.
            line.splice(range, String::from_utf8_lossy(value).chars());
            tokens = TokenVec::parse(&line);
            used.push(name);
        }

        tokens.finished_words(&line)
    }

    /// Returns true if the word being typed is the directory `cd` takes: its
    /// first argument, not counting options like `-P`.
    pub fn is_cd_operand(&self) -> bool {
        let Some((name, args)) = self.words.split_first() else {
            return false;
        };

        for arg in args {
            if !arg.starts_with('-') {
                return false;
            }
        }

        name == "cd"
    }

    /// Sets the part to replace in `token`, the word being typed.
    fn set_word(&mut self, line: &[char], token: &Token) {
        // `$name` or `${name` at the end: complete the name.
        if let Some(segment) = token.segments.last()
            && let SegmentKind::Parameter {
                braced,
                closed: false,
                name_start,
            } = segment.kind
        {
            self.position = Position::Variable { braced };
            self.replace_start = name_start;
            self.prefix = line[name_start..].iter().collect();
            return;
        }

        self.tilde = token.starts_with_tilde(line);
        self.split_word(line, token);
    }

    /// Splits the word `token` after its last `/`: we replace what follows.
    fn split_word(&mut self, line: &[char], token: &Token) {
        self.replace_start = token.range.start;

        // A quote starts or ends in the middle of `prefix`, so that it cannot
        // be replaced cleanly.
        let mut broken = false;
        for segment in &token.segments {
            let end = segment.range.end;
            let chars = match segment.kind {
                SegmentKind::QuoteOpen | SegmentKind::QuoteClose => {
                    if self.prefix.is_empty() {
                        // The quote is at the start of the part we replace: keep it.
                        self.replace_start = end;
                        self.quote = segment.quote;
                    } else {
                        broken = true;
                    }

                    continue;
                }
                // A lone backslash at the end escapes nothing yet.
                SegmentKind::Escape if segment.range.len() == 1 => continue,
                // A line continuation is not part of the word.
                SegmentKind::Escape if line[end - 1] == '\n' => {
                    if self.prefix.is_empty() {
                        self.replace_start = end;
                    }

                    continue;
                }
                SegmentKind::Escape => end - 1..end,
                SegmentKind::Text | SegmentKind::Parameter { .. } => segment.range.clone(),
            };

            for index in chars {
                self.prefix.push(line[index]);

                // A slash starts a new component.
                if line[index] == '/' {
                    self.dir.push_str(&self.prefix);
                    self.prefix.clear();
                    self.replace_start = index + 1;
                    self.quote = segment.quote;
                    broken = false;
                }
            }
        }

        if broken {
            self.position = Position::Unsupported;
        }
    }
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeMap;
    use std::rc::Rc;

    use super::*;

    fn at_end(text: &str) -> Context {
        with_aliases(text, &[])
    }

    fn with_aliases(text: &str, aliases: &[(&str, &str)]) -> Context {
        let mut map = BTreeMap::new();
        for (name, value) in aliases {
            map.insert(name.to_string(), value.as_bytes().to_vec());
        }

        let line: Vec<char> = text.chars().collect();
        Context::new(&line, line.len(), &Rc::new(map))
    }

    #[test]
    fn command_position() {
        let ctx = at_end("ec");
        assert_eq!(ctx.position, Position::Command);
        assert_eq!(ctx.prefix, "ec");
        assert_eq!(ctx.replace_start, 0);

        assert_eq!(at_end("").position, Position::Command);
        assert_eq!(at_end("echo hi | ").position, Position::Command);
        assert_eq!(at_end("a; b && ").position, Position::Command);
        assert_eq!(at_end("(ec").position, Position::Command);
    }

    #[test]
    fn command_after_assignments_and_reserved_words() {
        assert_eq!(at_end("FOO=1 BAR=2 ec").position, Position::Command);
        assert_eq!(at_end("if ec").position, Position::Command);
        assert_eq!(at_end("if true; then ec").position, Position::Command);
        assert_eq!(at_end("! ec").position, Position::Command);
        assert_eq!(at_end("time ec").position, Position::Command);
        assert_eq!(at_end("FOO=1 echo ").position, Position::Argument);
    }

    #[test]
    fn argument_position() {
        let ctx = at_end("echo fo");
        assert_eq!(ctx.position, Position::Argument);
        assert_eq!(ctx.prefix, "fo");
        assert_eq!(ctx.replace_start, 5);
        assert_eq!(ctx.words, ["echo"]);

        let ctx = at_end("echo ");
        assert_eq!(ctx.position, Position::Argument);
        assert_eq!(ctx.prefix, "");
        assert_eq!(ctx.replace_start, 5);
    }

    #[test]
    fn words_skip_prefixes() {
        let ctx = at_end("A=1 cd src ");
        assert_eq!(ctx.words, ["cd", "src"]);
    }

    #[test]
    fn words_have_aliases_replaced() {
        let ctx = with_aliases("a sr", &[("a", "cd")]);
        assert_eq!(ctx.words, ["cd"]);
        // What to replace is still a position in the typed line.
        assert_eq!(ctx.replace_start, 2);
        assert_eq!(ctx.prefix, "sr");

        assert_eq!(with_aliases("ls; X=1 a ", &[("a", "cd")]).words, ["cd"]);
        assert_eq!(with_aliases("g x ", &[("g", "git log")]).words, ["git", "log", "x"]);
        assert_eq!(with_aliases("a ", &[("a", "X=1 cd")]).words, ["cd"]);
        assert_eq!(with_aliases("a ", &[("a", "ls; cd")]).words, ["cd"]);

        // An alias of an alias.
        assert_eq!(with_aliases("a ", &[("a", "b"), ("b", "cd")]).words, ["cd"]);
    }

    #[test]
    fn aliases_which_are_not_replaced() {
        // Aliases which refer to themselves or each other.
        assert_eq!(with_aliases("ls ", &[("ls", "ls -G")]).words, ["ls", "-G"]);
        assert_eq!(with_aliases("a ", &[("a", "b"), ("b", "a")]).words, ["a"]);

        // Quoted names and arguments.
        assert_eq!(with_aliases("\\a ", &[("a", "cd")]).words, ["a"]);
        assert_eq!(with_aliases("'a' ", &[("a", "cd")]).words, ["a"]);
        assert_eq!(with_aliases("echo a ", &[("a", "cd")]).words, ["echo", "a"]);

        // The name is still being typed.
        let ctx = with_aliases("a", &[("a", "cd x")]);
        assert_eq!(ctx.position, Position::Command);
        assert!(ctx.words.is_empty());
    }

    #[test]
    fn path_components() {
        let ctx = at_end("ls src/ma");
        assert_eq!(ctx.dir, "src/");
        assert_eq!(ctx.prefix, "ma");
        assert_eq!(ctx.replace_start, 7);

        let ctx = at_end("ls /");
        assert_eq!(ctx.dir, "/");
        assert_eq!(ctx.prefix, "");
        assert_eq!(ctx.replace_start, 4);
    }

    #[test]
    fn variables() {
        let ctx = at_end("echo $HO");
        assert_eq!(ctx.position, Position::Variable { braced: false });
        assert_eq!(ctx.prefix, "HO");
        assert_eq!(ctx.replace_start, 6);

        let ctx = at_end("echo \"x ${HO");
        assert_eq!(ctx.position, Position::Variable { braced: true });
        assert_eq!(ctx.prefix, "HO");
        assert_eq!(ctx.replace_start, 10);

        assert_eq!(at_end("echo $").position, Position::Variable { braced: false });

        // Command substitution starts a new command.
        assert_eq!(at_end("echo $(ec").position, Position::Command);
        assert_eq!(at_end("echo $HOME/").position, Position::Argument);
    }

    #[test]
    fn dollar_in_single_quotes_is_literal() {
        let ctx = at_end("echo '$HO");
        assert_eq!(ctx.position, Position::Argument);
        assert_eq!(ctx.quote, Quote::Single);
        assert_eq!(ctx.prefix, "$HO");
        assert_eq!(ctx.replace_start, 6);

        let ctx = at_end("echo \\$HO");
        assert_eq!(ctx.position, Position::Argument);
    }

    #[test]
    fn quotes_and_escapes() {
        let ctx = at_end("ls \"my di");
        assert_eq!(ctx.quote, Quote::Double);
        assert_eq!(ctx.prefix, "my di");
        assert_eq!(ctx.replace_start, 4);

        let ctx = at_end("ls 'my di");
        assert_eq!(ctx.quote, Quote::Single);
        assert_eq!(ctx.prefix, "my di");

        let ctx = at_end("ls my\\ di");
        assert_eq!(ctx.quote, Quote::None);
        assert_eq!(ctx.prefix, "my di");
        assert_eq!(ctx.replace_start, 3);

        let ctx = at_end("ls \"my dir\"/fo");
        assert_eq!(ctx.quote, Quote::None);
        assert_eq!(ctx.dir, "my dir/");
        assert_eq!(ctx.prefix, "fo");
        assert_eq!(ctx.replace_start, 12);

        let ctx = at_end("ls \"my dir/fo");
        assert_eq!(ctx.quote, Quote::Double);
        assert_eq!(ctx.dir, "my dir/");
        assert_eq!(ctx.prefix, "fo");
    }

    #[test]
    fn quote_in_the_middle_of_the_component_is_unsupported() {
        assert_eq!(at_end("ls \"a\"b").position, Position::Unsupported);
        assert_eq!(at_end("ls \"my dir\"").position, Position::Unsupported);
        assert_eq!(at_end("ls fo\"o").position, Position::Unsupported);
    }

    #[test]
    fn apostrophe_in_single_quotes() {
        let ctx = at_end("ls 'it'\\''s-");
        assert_eq!(ctx.position, Position::Argument);
        assert_eq!(ctx.quote, Quote::Single);
        assert_eq!(ctx.prefix, "it's-");
        assert_eq!(ctx.replace_start, 4);

        // Also at the start of the name.
        let ctx = at_end("ls ''\\''a");
        assert_eq!(ctx.quote, Quote::Single);
        assert_eq!(ctx.prefix, "'a");
        assert_eq!(ctx.replace_start, 4);
    }

    #[test]
    fn only_an_unquoted_tilde_is_expanded() {
        assert!(at_end("ls ~/a").tilde);
        assert!(!at_end("ls \"~/a").tilde);
        assert!(!at_end("ls \\~/a").tilde);
        assert!(!at_end("ls ./~/a").tilde);
    }

    #[test]
    fn earlier_lines() {
        let ctx = at_end("cat \\\n  READ");
        assert_eq!(ctx.position, Position::Argument);
        assert_eq!(ctx.prefix, "READ");
        assert_eq!(at_end("a && \\\n  b").position, Position::Command);
        assert_eq!(at_end("a |\nb").position, Position::Command);

        let ctx = at_end("cat src/\\\nma");
        assert_eq!(ctx.dir, "src/");
        assert_eq!(ctx.prefix, "ma");
        assert_eq!(ctx.replace_start, 10);
    }

    #[test]
    fn redirections() {
        let ctx = at_end("cat > fi");
        assert_eq!(ctx.position, Position::RedirectTarget);
        assert_eq!(ctx.prefix, "fi");

        assert_eq!(at_end("cat 2>fi").position, Position::RedirectTarget);
        assert_eq!(at_end("cat >>fi").position, Position::RedirectTarget);
        assert_eq!(at_end("cat <").position, Position::RedirectTarget);
        assert_eq!(at_end("ls 2>&1 fi").position, Position::Argument);

        // The target is not an argument.
        let ctx = at_end("cat > out fi");
        assert_eq!(ctx.words, ["cat"]);
    }

    #[test]
    fn nothing_is_completed_in_a_comment() {
        assert_eq!(at_end("echo hi #fo").position, Position::Unsupported);
        assert_eq!(at_end("echo hi # ").position, Position::Unsupported);

        // A comment ends at the newline, and `#` inside a word is text.
        assert_eq!(at_end("# x\nec").position, Position::Command);
        assert_eq!(at_end("echo a#b").position, Position::Argument);
    }

    #[test]
    fn only_the_text_before_the_cursor_counts() {
        let line: Vec<char> = "echo abc def".chars().collect();
        let ctx = Context::new(&line, 6, &Aliases::default());
        assert_eq!(ctx.prefix, "a");
        assert_eq!(ctx.replace_start, 5);

        // The cursor beyond the end is clamped.
        let ctx = Context::new(&line, 100, &Aliases::default());
        assert_eq!(ctx.prefix, "def");
    }
}
