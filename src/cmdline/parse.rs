//! Parses a line into tokens.
use crate::cmdline::Quote;
use crate::cmdline::Segment;
use crate::cmdline::SegmentKind;
use crate::cmdline::Token;
use crate::cmdline::TokenKind;
use crate::cmdline::TokenVec;
use crate::cmdline::Word;
use crate::word;

pub struct Parser<'a> {
    line: &'a [char],
    /// The index of the next character.
    pos: usize,
    tokens: TokenVec,
}

impl<'a> Parser<'a> {
    pub fn new(line: &'a [char]) -> Parser<'a> {
        Parser {
            line,
            pos: 0,
            tokens: TokenVec(Vec::new()),
        }
    }

    pub fn parse(mut self) -> TokenVec {
        while let Some(c) = self.peek() {
            self.token(c);
        }

        self.tokens
    }

    fn peek(&self) -> Option<char> {
        self.peek_at(0)
    }

    fn peek_at(&self, offset: usize) -> Option<char> {
        self.line.get(self.pos + offset).copied()
    }

    /// Skips the next character if it is `c`.
    fn skip(&mut self, c: char) -> bool {
        let found = self.peek() == Some(c);
        if found {
            self.pos += 1;
        }

        found
    }

    /// Parses the token which starts with `c`, the next character.
    fn token(&mut self, c: char) {
        let start = self.pos;
        let kind = match c {
            ' ' | '\t' => {
                while matches!(self.peek(), Some(' ' | '\t')) {
                    self.pos += 1;
                }

                TokenKind::Space
            }
            // A line continuation between words.
            '\\' if self.peek_at(1) == Some('\n') => {
                self.pos += 2;
                TokenKind::Space
            }
            '\n' | '(' | ')' => {
                self.pos += 1;
                TokenKind::Separator
            }
            // Also `;;`, `||` and `&&`.
            ';' | '|' | '&' => {
                self.pos += 1;
                self.skip(c);
                TokenKind::Separator
            }
            // Also `>>`, `>&`, `>|`, `<<` and `<>`.
            '<' | '>' => {
                while matches!(self.peek(), Some('<' | '>' | '&' | '|')) {
                    self.pos += 1;
                }

                TokenKind::Redirect
            }
            '#' => {
                while !matches!(self.peek(), None | Some('\n')) {
                    self.pos += 1;
                }

                TokenKind::Comment
            }
            _ => {
                self.word();
                return;
            }
        };

        self.tokens.0.push(Token {
            range: start..self.pos,
            kind,
            segments: Vec::new(),
        });
    }

    fn word(&mut self) {
        let start = self.pos;
        let segments = self.segments();
        let mut word = self.tokens.next_word();
        let mut token = Token {
            range: start..self.pos,
            kind: TokenKind::Word(word),
            segments,
        };

        let text = token.content(self.line);
        if matches!(self.peek(), Some('<' | '>')) && word::is_digits(text.as_bytes()) {
            // A number right before a redirection operator, as in `2>file`.
            word = Word::Fd;
        } else if word == Word::Command && (is_reserved(&text) || is_assignment(&text)) {
            word = Word::Prefix;
        }

        token.kind = TokenKind::Word(word);
        self.tokens.0.push(token);
    }

    /// Parses the segments of a word, up to its end.
    fn segments(&mut self) -> Vec<Segment> {
        let mut segments = Vec::new();
        let mut quote = Quote::None;
        while let Some(c) = self.peek() {
            if quote == Quote::None && ends_word(c) {
                break;
            }

            let start = self.pos;
            let kind = match (quote, c) {
                (Quote::None, '\'') => {
                    self.pos += 1;
                    quote = Quote::Single;
                    SegmentKind::QuoteOpen
                }
                (Quote::None, '"') => {
                    self.pos += 1;
                    quote = Quote::Double;
                    SegmentKind::QuoteOpen
                }
                // An apostrophe in a single quoted string.
                (Quote::Single, '\'') if self.line[start..].starts_with(&['\'', '\\', '\'', '\'']) => {
                    self.pos += 4;
                    SegmentKind::Escape
                }
                (Quote::Single, '\'') | (Quote::Double, '"') => {
                    self.pos += 1;
                    quote = Quote::None;
                    SegmentKind::QuoteClose
                }
                (Quote::None | Quote::Double, '\\') => {
                    // The line may end with the backslash.
                    self.pos = (self.pos + 2).min(self.line.len());
                    SegmentKind::Escape
                }
                (Quote::None | Quote::Double, '$') => self.parameter(),
                _ => {
                    self.text(quote);
                    SegmentKind::Text
                }
            };

            segments.push(Segment {
                range: start..self.pos,
                kind,
                quote,
            });
        }

        segments
    }

    /// Parses plain text up to the next special character.
    fn text(&mut self, quote: Quote) {
        while let Some(c) = self.peek() {
            if quote.is_special(c) {
                break;
            }

            self.pos += 1;
        }
    }

    /// Parses `$name`, `${name}` or `$?`.
    fn parameter(&mut self) -> SegmentKind {
        self.pos += 1;
        let braced = self.skip('{');
        let name_start = self.pos;
        while let Some(c) = self.peek() {
            if !is_name_char(c) {
                break;
            }

            self.pos += 1;
        }

        let mut closed = false;
        if braced {
            closed = self.skip('}');
        } else if self.pos == name_start && matches!(self.peek(), Some('?' | '$' | '@' | '#' | '!' | '*' | '-')) {
            // A special parameter is a single character.
            closed = true;
            self.pos += 1;
        }

        SegmentKind::Parameter {
            braced,
            closed,
            name_start,
        }
    }
}

fn is_reserved(text: &str) -> bool {
    matches!(text, "!" | "{" | "if" | "then" | "else" | "elif" | "do" | "while" | "until" | "time")
}

/// Returns true for `NAME=value`.
fn is_assignment(text: &str) -> bool {
    let Some(eq) = text.find('=') else {
        return false;
    };

    word::is_name(&text.as_bytes()[..eq])
}

/// Returns true if `c` ends an unquoted word.
fn ends_word(c: char) -> bool {
    matches!(c, ' ' | '\t' | '\n' | ';' | '|' | '&' | '(' | ')' | '<' | '>')
}

impl Quote {
    /// Returns true if `c` is not plain text in this quote state.
    fn is_special(self, c: char) -> bool {
        match self {
            Quote::None => ends_word(c) || matches!(c, '\\' | '\'' | '"' | '$'),
            Quote::Double => matches!(c, '"' | '\\' | '$'),
            Quote::Single => c == '\'',
        }
    }
}

fn is_name_char(c: char) -> bool {
    c.is_ascii_alphanumeric() || c == '_'
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tokens(text: &str) -> Vec<Token> {
        let line: Vec<char> = text.chars().collect();
        TokenVec::parse(&line).0
    }

    /// Returns the kind and source text of each token.
    fn pieces(text: &str) -> Vec<(TokenKind, String)> {
        let line: Vec<char> = text.chars().collect();
        let mut out = Vec::new();
        for token in TokenVec::parse(&line).0 {
            let source: String = line[token.range.clone()].iter().collect();
            out.push((token.kind, source));
        }

        out
    }

    fn word(kind: Word, text: &str) -> (TokenKind, String) {
        (TokenKind::Word(kind), text.to_string())
    }

    fn space(text: &str) -> (TokenKind, String) {
        (TokenKind::Space, text.to_string())
    }

    #[test]
    fn words_and_spaces() {
        assert_eq!(pieces("echo  hi"), [word(Word::Command, "echo"), space("  "), word(Word::Argument, "hi")]);
        assert_eq!(pieces(""), []);
        assert_eq!(pieces(" "), [space(" ")]);
    }

    #[test]
    fn separators() {
        let list = pieces("a&&b|c;d");
        assert_eq!(list[1], (TokenKind::Separator, "&&".to_string()));
        assert_eq!(list[3], (TokenKind::Separator, "|".to_string()));
        assert_eq!(list[5], (TokenKind::Separator, ";".to_string()));
        assert_eq!(pieces("(a)").len(), 3);
    }

    #[test]
    fn redirections() {
        let list = pieces("a 2>&1 >>f <x");
        assert_eq!(list[3], (TokenKind::Redirect, ">&".to_string()));
        assert_eq!(list[4], word(Word::RedirectTarget, "1"));
        assert_eq!(list[6], (TokenKind::Redirect, ">>".to_string()));
        assert_eq!(list[9], (TokenKind::Redirect, "<".to_string()));
    }

    #[test]
    fn comments_start_at_a_word() {
        let list = pieces("echo a#b #c d");
        assert_eq!(list[2], word(Word::Argument, "a#b"));
        assert_eq!(list[4], (TokenKind::Comment, "#c d".to_string()));
        assert_eq!(pieces("# x\necho").len(), 3);
    }

    #[test]
    fn tokens_cover_the_line() {
        let text = "FOO=1 echo \"a b\" 'c' \\$d ${e} $(f) > g # h";
        let mut end = 0;
        for token in tokens(text) {
            assert_eq!(token.range.start, end);
            end = token.range.end;
        }

        assert_eq!(end, text.chars().count());
    }

    #[test]
    fn quoted_words_stay_whole() {
        let list = pieces("echo \"a b\" 'c;d' e\\ f");
        assert_eq!(list[2], word(Word::Argument, "\"a b\""));
        assert_eq!(list[4], word(Word::Argument, "'c;d'"));
        assert_eq!(list[6], word(Word::Argument, "e\\ f"));
    }

    #[test]
    fn unterminated_quote_takes_the_rest() {
        let list = pieces("echo \"a b; c");
        assert_eq!(list.len(), 3);
        assert_eq!(list[2], word(Word::Argument, "\"a b; c"));
    }

    fn kinds(text: &str) -> Vec<(SegmentKind, Quote, String)> {
        let line: Vec<char> = text.chars().collect();
        let token = TokenVec::parse(&line).0.remove(0);
        let mut out = Vec::new();
        for segment in token.segments {
            let source: String = line[segment.range.clone()].iter().collect();
            out.push((segment.kind, segment.quote, source));
        }

        out
    }

    #[test]
    fn segments_of_a_word() {
        let list = kinds("a\"b c\"\\ d");
        assert_eq!(list.len(), 6);
        assert_eq!(list[0], (SegmentKind::Text, Quote::None, "a".to_string()));
        assert_eq!(list[1], (SegmentKind::QuoteOpen, Quote::Double, "\"".to_string()));
        assert_eq!(list[2], (SegmentKind::Text, Quote::Double, "b c".to_string()));
        assert_eq!(list[3], (SegmentKind::QuoteClose, Quote::None, "\"".to_string()));
        assert_eq!(list[4], (SegmentKind::Escape, Quote::None, "\\ ".to_string()));
        assert_eq!(list[5], (SegmentKind::Text, Quote::None, "d".to_string()));
    }

    #[test]
    fn single_quotes_keep_everything() {
        let list = kinds("'a$b\\c'");
        assert_eq!(list.len(), 3);
        assert_eq!(list[1], (SegmentKind::Text, Quote::Single, "a$b\\c".to_string()));
    }

    #[test]
    fn parameters() {
        let list = kinds("$HO");
        assert_eq!(
            list[0].0,
            SegmentKind::Parameter {
                braced: false,
                closed: false,
                name_start: 1
            }
        );

        let list = kinds("${HO");
        assert_eq!(
            list[0].0,
            SegmentKind::Parameter {
                braced: true,
                closed: false,
                name_start: 2
            }
        );

        let list = kinds("${HO}x");
        assert_eq!(list.len(), 2);
        assert_eq!(
            list[0].0,
            SegmentKind::Parameter {
                braced: true,
                closed: true,
                name_start: 2
            }
        );

        // Special parameters are complete as they are.
        let list = kinds("$?x");
        assert_eq!(list.len(), 2);
        assert_eq!(
            list[0].0,
            SegmentKind::Parameter {
                braced: false,
                closed: true,
                name_start: 1
            }
        );
    }

    #[test]
    fn parameters_inside_double_quotes() {
        let list = kinds("\"a $b c\"");
        assert_eq!(list.len(), 5);
        assert_eq!(list[2].1, Quote::Double);
        assert_eq!(list[2].2, "$b");
    }

    #[test]
    fn line_continuations() {
        assert_eq!(pieces("a \\\nb"), [
            word(Word::Command, "a"),
            space(" "),
            space("\\\n"),
            word(Word::Argument, "b"),
        ]);

        let line: Vec<char> = "a\\\nb".chars().collect();
        assert_eq!(TokenVec::parse(&line).0[0].content(&line), "ab");
    }

    #[test]
    fn a_trailing_backslash() {
        let list = kinds("ab\\");
        assert_eq!(list[1], (SegmentKind::Escape, Quote::None, "\\".to_string()));
    }

    #[test]
    fn content_removes_quotes_and_backslashes() {
        let line: Vec<char> = "a\"b c\"\\ 'd'$e\\".chars().collect();
        let token = TokenVec::parse(&line).0.remove(0);
        assert_eq!(token.content(&line), "ab c d$e");
    }

    /// Returns what each word in `text` is, and what the next one would be.
    fn words(text: &str) -> (Vec<Word>, Word) {
        let line: Vec<char> = text.chars().collect();
        let tokens = TokenVec::parse(&line);
        let mut out = Vec::new();
        for token in &tokens.0 {
            if let TokenKind::Word(word) = token.kind {
                out.push(word);
            }
        }

        (out, tokens.next_word())
    }

    #[test]
    fn command_and_arguments() {
        assert_eq!(words("echo a b"), (vec![Word::Command, Word::Argument, Word::Argument], Word::Argument));
        assert_eq!(words(""), (vec![], Word::Command));
        assert_eq!(words("echo | "), (vec![Word::Command], Word::Command));
        assert_eq!(words("echo a\n# b\n"), (vec![Word::Command, Word::Argument], Word::Command));
    }

    #[test]
    fn prefixes_come_before_the_command() {
        assert_eq!(
            words("A=1 if ! ls"),
            (vec![Word::Prefix, Word::Prefix, Word::Prefix, Word::Command], Word::Argument)
        );
        assert_eq!(words("A=1 "), (vec![Word::Prefix], Word::Command));

        // After the command, they are arguments.
        assert_eq!(words("echo A=1 if"), (vec![Word::Command, Word::Argument, Word::Argument], Word::Argument));
    }

    #[test]
    fn redirection_targets() {
        assert_eq!(words("a > f b"), (vec![Word::Command, Word::RedirectTarget, Word::Argument], Word::Argument));
        assert_eq!(words("a >"), (vec![Word::Command], Word::RedirectTarget));
        assert_eq!(words("a >; "), (vec![Word::Command], Word::Command));
        assert_eq!(words("> f a"), (vec![Word::RedirectTarget, Word::Command], Word::Argument));
        assert_eq!(words("> f < g "), (vec![Word::RedirectTarget, Word::RedirectTarget], Word::Command));
    }

    #[test]
    fn file_descriptors() {
        assert_eq!(words("a 2>f"), (vec![Word::Command, Word::Fd, Word::RedirectTarget], Word::Argument));

        // The number is an argument if it is not next to the operator.
        assert_eq!(words("a 2 >f"), (vec![Word::Command, Word::Argument, Word::RedirectTarget], Word::Argument));

        // It does not take the place of the command.
        assert_eq!(words("2>f ls"), (vec![Word::Fd, Word::RedirectTarget, Word::Command], Word::Argument));
    }
}
