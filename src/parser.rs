//! A recursive descent parser for the POSIX shell grammar (POSIX 2.10).
//!
//! The parser decides what a word means from where it appears: a reserved
//! word, an assignment, an alias to substitute, or an ordinary word.
use std::rc::Rc;

use crate::ast::AndOr;
use crate::ast::Assign;
use crate::ast::CaseItem;
use crate::ast::Command;
use crate::ast::Compound;
use crate::ast::Connector;
use crate::ast::Item;
use crate::ast::List;
use crate::ast::Pipeline;
use crate::ast::RedirOp;
use crate::ast::RedirTarget;
use crate::ast::Redirect;
use crate::ast::SimpleCommand;
use crate::lexer::Aliases;
use crate::lexer::Lexer;
use crate::lexer::Op;
use crate::lexer::ParseError;
use crate::lexer::Token;
use crate::word::Word;
use crate::word::find_byte;

#[derive(Debug, Clone, Copy, PartialEq)]
enum Keyword {
    If,
    Then,
    Else,
    Elif,
    Fi,
    Do,
    Done,
    Case,
    Esac,
    While,
    Until,
    For,
    In,
    LBrace,
    RBrace,
    Bang,
}

fn keyword(word: &Word) -> Option<Keyword> {
    let keyword = match word.literal()? {
        b"if" => Keyword::If,
        b"then" => Keyword::Then,
        b"else" => Keyword::Else,
        b"elif" => Keyword::Elif,
        b"fi" => Keyword::Fi,
        b"do" => Keyword::Do,
        b"done" => Keyword::Done,
        b"case" => Keyword::Case,
        b"esac" => Keyword::Esac,
        b"while" => Keyword::While,
        b"until" => Keyword::Until,
        b"for" => Keyword::For,
        b"in" => Keyword::In,
        b"{" => Keyword::LBrace,
        b"}" => Keyword::RBrace,
        b"!" => Keyword::Bang,
        _ => return None,
    };

    Some(keyword)
}

/// Parses a whole string, e.g. the contents of `` `...` ``.
pub fn parse_program(text: Vec<u8>, aliases: Aliases) -> Result<List, ParseError> {
    let mut lexer = Lexer::from_bytes(text);
    lexer.aliases = aliases;

    let mut list = Vec::new();
    loop {
        match Parser::new(&mut lexer).complete_command() {
            Ok(Some(items)) => list.extend(items),
            Ok(None) => break,
            Err(ParseError::Incomplete) => {
                return Err(lexer.syntax_error("unexpected end of file"));
            }
            Err(err) => return Err(err),
        }
    }

    Ok(list)
}

pub struct Parser<'a> {
    lexer: &'a mut Lexer,
    /// Check the next word for an alias even if it's an argument: it's the
    /// first word of an alias value substituted for an argument.
    recheck_alias: bool,
}

impl<'a> Parser<'a> {
    pub fn new(lexer: &'a mut Lexer) -> Parser<'a> {
        Parser {
            lexer,
            recheck_alias: false,
        }
    }

    /// Parses the next complete command: a list terminated by a newline.
    /// Returns `None` at the end of input.
    ///
    /// This does not read beyond the newline so that aliases defined by
    /// this command take effect in the next one.
    pub fn complete_command(&mut self) -> Result<Option<List>, ParseError> {
        self.skip_newlines()?;
        if *self.peek()? == Token::Eof {
            return Ok(None);
        }

        let mut items = Vec::new();
        loop {
            let and_or = self.and_or()?;
            let (background, separated) = self.separator()?;
            items.push(Item { and_or, background });

            match self.peek()? {
                Token::Newline => {
                    self.next()?;
                    break;
                }
                Token::Eof => break,
                _ if separated => continue,
                _ => return Err(self.unexpected()),
            }
        }

        Ok(Some(items))
    }

    /// Parses the body of `$(...)` including the closing `)`.
    pub fn subst_body(&mut self) -> Result<List, ParseError> {
        let list = self.compound_list()?;
        self.expect_op(Op::RParen)?;
        Ok(list)
    }

    /// Consumes `;` or `&` if any. Returns (background, separated).
    fn separator(&mut self) -> Result<(bool, bool), ParseError> {
        match self.peek_op()? {
            Some(Op::Amp) => {
                self.next()?;
                Ok((true, true))
            }
            Some(Op::Semi) => {
                self.next()?;
                Ok((false, true))
            }
            _ => Ok((false, false)),
        }
    }

    /// Parses commands until a closing reserved word, `)`, `;;`, or the end.
    fn compound_list(&mut self) -> Result<List, ParseError> {
        let mut items = Vec::new();
        loop {
            self.skip_newlines()?;
            if self.at_list_end()? {
                break;
            }

            let and_or = self.and_or()?;
            let (background, separated) = self.separator()?;
            items.push(Item { and_or, background });

            // Commands must be separated by `;`, `&`, or a newline.
            let newline = *self.peek()? == Token::Newline;
            if !separated && !newline && !self.at_list_end()? {
                return Err(self.unexpected());
            }
        }

        Ok(items)
    }

    fn nonempty_list(&mut self) -> Result<List, ParseError> {
        let list = self.compound_list()?;
        if list.is_empty() {
            return Err(self.unexpected());
        }

        Ok(list)
    }

    fn at_list_end(&mut self) -> Result<bool, ParseError> {
        let end = match self.peek()? {
            Token::Eof => true,
            Token::Op(Op::RParen | Op::DSemi) => true,
            Token::Word(word, _) => matches!(
                keyword(word),
                Some(
                    Keyword::Then
                        | Keyword::Else
                        | Keyword::Elif
                        | Keyword::Fi
                        | Keyword::Do
                        | Keyword::Done
                        | Keyword::Esac
                        | Keyword::RBrace
                )
            ),
            _ => false,
        };

        Ok(end)
    }

    fn and_or(&mut self) -> Result<AndOr, ParseError> {
        let first = self.pipeline()?;
        let mut rest = Vec::new();
        loop {
            let connector = match self.peek_op()? {
                Some(Op::AndIf) => Connector::And,
                Some(Op::OrIf) => Connector::Or,
                _ => break,
            };

            self.next()?;
            self.skip_newlines()?;
            rest.push((connector, self.pipeline()?));
        }

        Ok(AndOr { first, rest })
    }

    fn pipeline(&mut self) -> Result<Pipeline, ParseError> {
        let mut bang = false;
        if self.peek_keyword()? == Some(Keyword::Bang) {
            self.next()?;
            bang = true;
        }

        let mut commands = vec![self.command()?];
        while self.peek_op()? == Some(Op::Pipe) {
            self.next()?;
            self.skip_newlines()?;
            commands.push(self.command()?);
        }

        Ok(Pipeline { bang, commands })
    }

    fn command(&mut self) -> Result<Command, ParseError> {
        // The command name position is eligible for alias substitution.
        while self.try_alias(false)? {}

        let compound = match self.peek()? {
            Token::Op(Op::LParen) => {
                self.next()?;
                let list = self.nonempty_list()?;
                self.expect_op(Op::RParen)?;
                Compound::Subshell(list)
            }
            Token::Word(word, _) => match keyword(word) {
                Some(Keyword::If) => self.if_clause()?,
                Some(Keyword::While) => self.while_clause(false)?,
                Some(Keyword::Until) => self.while_clause(true)?,
                Some(Keyword::For) => self.for_clause()?,
                Some(Keyword::Case) => self.case_clause()?,
                Some(Keyword::LBrace) => self.brace_group()?,
                Some(Keyword::In) | None => return self.simple_command(),
                Some(_) => return Err(self.unexpected()),
            },
            _ => return self.simple_command(),
        };

        let redirects = self.redirect_list()?;
        Ok(Command::Compound(compound, redirects))
    }

    /// Substitutes the next word if it's an alias. If `only_after_alias` is
    /// set, only a word following an alias ending with a blank is eligible.
    /// Returns true if substituted.
    fn try_alias(&mut self, only_after_alias: bool) -> Result<bool, ParseError> {
        let (name, after_alias) = match self.peek()? {
            Token::Word(word, after_alias) => match word.literal() {
                Some(text) => (String::from_utf8_lossy(text).into_owned(), *after_alias),
                None => return Ok(false),
            },
            _ => return Ok(false),
        };

        let recheck = std::mem::take(&mut self.recheck_alias);
        if only_after_alias && !after_alias && !recheck {
            return Ok(false);
        }

        // An alias is not substituted again while its value is being read.
        let Some(value) = self.lexer.aliases.get(&name) else {
            return Ok(false);
        };

        if self.lexer.is_alias_active(&name) {
            return Ok(false);
        }

        let value = value.clone();
        self.next()?;
        self.lexer.push_alias(name, value);
        self.recheck_alias = only_after_alias;
        Ok(true)
    }

    fn simple_command(&mut self) -> Result<Command, ParseError> {
        let mut cmd = SimpleCommand::default();
        loop {
            match self.peek()? {
                Token::IoNumber(_) => cmd.redirects.push(self.redirect()?),
                Token::Op(op) if op.redir_op().is_some() => cmd.redirects.push(self.redirect()?),
                Token::Word(..) => {
                    let only_after_alias = !cmd.words.is_empty();
                    if self.try_alias(only_after_alias)? {
                        continue;
                    }

                    let word = self.next_word()?;
                    if cmd.words.is_empty() {
                        // Assignments before the command name.
                        if let Some((name, value)) = word.assignment() {
                            cmd.assigns.push(Assign { name, value });
                            continue;
                        }

                        // `name()` starts a function definition.
                        let bare = cmd.assigns.is_empty() && cmd.redirects.is_empty();
                        if bare && self.peek_op()? == Some(Op::LParen) {
                            return self.function_def(word);
                        }
                    }

                    cmd.words.push(word);
                }
                _ => break,
            }
        }

        if cmd.assigns.is_empty() && cmd.words.is_empty() && cmd.redirects.is_empty() {
            return Err(self.unexpected());
        }

        Ok(Command::Simple(cmd))
    }

    fn function_def(&mut self, name: Word) -> Result<Command, ParseError> {
        let name = match name.literal() {
            Some(text) if find_byte(text, b'/').is_none() && find_byte(text, b'=').is_none() => {
                String::from_utf8_lossy(text).into_owned()
            }
            _ => return Err(self.lexer.syntax_error("bad function name")),
        };

        self.next()?;
        self.expect_op(Op::RParen)?;
        self.skip_newlines()?;

        let body = self.command()?;
        if !matches!(body, Command::Compound(..)) {
            return Err(self
                .lexer
                .syntax_error("function body must be a compound command"));
        }

        Ok(Command::FuncDef(name, Rc::new(body)))
    }

    fn redirect_list(&mut self) -> Result<Vec<Redirect>, ParseError> {
        let mut redirects = Vec::new();
        loop {
            match self.peek()? {
                Token::IoNumber(_) => redirects.push(self.redirect()?),
                Token::Op(op) if op.redir_op().is_some() => redirects.push(self.redirect()?),
                _ => break,
            }
        }

        Ok(redirects)
    }

    fn redirect(&mut self) -> Result<Redirect, ParseError> {
        let mut fd = None;
        if let Token::IoNumber(n) = self.peek()? {
            fd = Some(*n);
            self.next()?;
        }

        let Some(token_op) = self.peek_op()? else {
            return Err(self.unexpected());
        };

        let Some(op) = token_op.redir_op() else {
            return Err(self.unexpected());
        };

        self.next()?;
        let word = self.next_word()?;

        // A here-document body will be read after the next newline.
        let target = if op == RedirOp::HereDoc {
            let (delimiter, quoted) = word.heredoc_delimiter();
            let strip_tabs = token_op == Op::DLessDash;
            RedirTarget::HereDoc(self.lexer.add_heredoc(delimiter, strip_tabs, quoted))
        } else {
            RedirTarget::Word(word)
        };

        Ok(Redirect { fd, op, target })
    }

    fn if_clause(&mut self) -> Result<Compound, ParseError> {
        self.next()?;
        let mut branches = Vec::new();
        let mut else_body = None;
        loop {
            let cond = self.nonempty_list()?;
            self.expect_keyword(Keyword::Then)?;
            let body = self.nonempty_list()?;
            branches.push((cond, body));

            match self.peek_keyword()? {
                Some(Keyword::Elif) => {
                    self.next()?;
                }
                Some(Keyword::Else) => {
                    self.next()?;
                    else_body = Some(self.nonempty_list()?);
                    self.expect_keyword(Keyword::Fi)?;
                    break;
                }
                _ => {
                    self.expect_keyword(Keyword::Fi)?;
                    break;
                }
            }
        }

        Ok(Compound::If {
            branches,
            else_body,
        })
    }

    fn while_clause(&mut self, until: bool) -> Result<Compound, ParseError> {
        self.next()?;
        let cond = self.nonempty_list()?;
        let body = self.do_group()?;
        Ok(Compound::While { cond, body, until })
    }

    fn do_group(&mut self) -> Result<List, ParseError> {
        self.expect_keyword(Keyword::Do)?;
        let body = self.nonempty_list()?;
        self.expect_keyword(Keyword::Done)?;
        Ok(body)
    }

    fn for_clause(&mut self) -> Result<Compound, ParseError> {
        self.next()?;
        let name = self.next_word()?;
        let var = match name.literal() {
            Some(text) if crate::word::is_name(text) => String::from_utf8_lossy(text).into_owned(),
            _ => return Err(self.lexer.syntax_error("bad for loop variable")),
        };

        // `for name; do`, `for name do`, or `for name in words; do`.
        let mut words = None;
        if self.peek_op()? == Some(Op::Semi) {
            self.next()?;
        } else {
            self.skip_newlines()?;
            if self.peek_keyword()? == Some(Keyword::In) {
                self.next()?;
                let mut list = Vec::new();
                loop {
                    match self.peek()? {
                        Token::Word(..) => list.push(self.next_word()?),
                        Token::Op(Op::Semi) | Token::Newline => {
                            self.next()?;
                            break;
                        }
                        _ => return Err(self.unexpected()),
                    }
                }

                words = Some(list);
            }
        }

        self.skip_newlines()?;
        let body = self.do_group()?;
        Ok(Compound::For { var, words, body })
    }

    fn case_clause(&mut self) -> Result<Compound, ParseError> {
        self.next()?;
        let word = self.next_word()?;
        self.skip_newlines()?;
        self.expect_keyword(Keyword::In)?;

        let mut items = Vec::new();
        loop {
            self.skip_newlines()?;
            if self.peek_keyword()? == Some(Keyword::Esac) {
                self.next()?;
                break;
            }

            // `(pattern | pattern)`, where the `(` is optional.
            if self.peek_op()? == Some(Op::LParen) {
                self.next()?;
            }

            let mut patterns = vec![self.next_word()?];
            while self.peek_op()? == Some(Op::Pipe) {
                self.next()?;
                patterns.push(self.next_word()?);
            }

            self.expect_op(Op::RParen)?;
            let body = self.compound_list()?;
            items.push(CaseItem { patterns, body });

            if self.peek_op()? == Some(Op::DSemi) {
                self.next()?;
                continue;
            }

            self.expect_keyword(Keyword::Esac)?;
            break;
        }

        Ok(Compound::Case { word, items })
    }

    fn brace_group(&mut self) -> Result<Compound, ParseError> {
        self.next()?;
        let list = self.nonempty_list()?;
        self.expect_keyword(Keyword::RBrace)?;
        Ok(Compound::Brace(list))
    }

    fn peek(&mut self) -> Result<&Token, ParseError> {
        self.lexer.peek_token()
    }

    fn next(&mut self) -> Result<Token, ParseError> {
        self.lexer.next_token()
    }

    fn next_word(&mut self) -> Result<Word, ParseError> {
        if !matches!(self.peek()?, Token::Word(..)) {
            return Err(self.unexpected());
        }

        let Token::Word(word, _) = self.next()? else {
            unreachable!();
        };

        Ok(word)
    }

    fn peek_op(&mut self) -> Result<Option<Op>, ParseError> {
        match self.peek()? {
            Token::Op(op) => Ok(Some(*op)),
            _ => Ok(None),
        }
    }

    fn peek_keyword(&mut self) -> Result<Option<Keyword>, ParseError> {
        match self.peek()? {
            Token::Word(word, _) => Ok(keyword(word)),
            _ => Ok(None),
        }
    }

    fn expect_op(&mut self, op: Op) -> Result<(), ParseError> {
        if self.peek_op()? != Some(op) {
            return Err(self.unexpected());
        }

        self.next()?;
        Ok(())
    }

    fn expect_keyword(&mut self, expected: Keyword) -> Result<(), ParseError> {
        if self.peek_keyword()? != Some(expected) {
            return Err(self.unexpected());
        }

        self.next()?;
        Ok(())
    }

    fn skip_newlines(&mut self) -> Result<(), ParseError> {
        while *self.peek()? == Token::Newline {
            self.next()?;
        }

        Ok(())
    }

    /// Builds an error for the next token. The end of input means the
    /// command is incomplete.
    fn unexpected(&mut self) -> ParseError {
        let desc = match self.peek() {
            Err(err) => return err,
            Ok(Token::Eof) => return ParseError::Incomplete,
            Ok(Token::Newline) => "newline".to_string(),
            Ok(Token::Op(op)) => op.as_str().to_string(),
            Ok(Token::IoNumber(n)) => n.to_string(),
            Ok(Token::Word(word, _)) => match word.literal() {
                Some(text) => String::from_utf8_lossy(text).into_owned(),
                None => "word".to_string(),
            },
        };

        self.lexer.syntax_error(&format!("unexpected `{}'", desc))
    }
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeMap;

    use super::*;
    use crate::word::WordPart;

    fn parse_with_aliases(input: &str, aliases: &[(&str, &str)]) -> Vec<List> {
        let mut map = BTreeMap::new();
        for (name, value) in aliases {
            map.insert(name.to_string(), value.as_bytes().to_vec());
        }

        let mut lexer = Lexer::from_bytes(input.as_bytes().to_vec());
        lexer.aliases = Rc::new(map);

        let mut lists = Vec::new();
        while let Some(list) = Parser::new(&mut lexer).complete_command().unwrap() {
            lists.push(list);
        }

        lists
    }

    fn parse(input: &str) -> Vec<List> {
        parse_with_aliases(input, &[])
    }

    fn parse_err(input: &str) -> ParseError {
        let mut lexer = Lexer::from_bytes(input.as_bytes().to_vec());
        loop {
            match Parser::new(&mut lexer).complete_command() {
                Ok(Some(_)) => {}
                Ok(None) => panic!("no error"),
                Err(err) => return err,
            }
        }
    }

    /// Returns the words of the simple command as strings.
    fn words(command: &Command) -> Vec<String> {
        let Command::Simple(cmd) = command else {
            panic!("not a simple command: {:?}", command);
        };

        let mut words = Vec::new();
        for word in &cmd.words {
            words.push(String::from_utf8_lossy(word.literal().unwrap()).into_owned());
        }

        words
    }

    fn first_command(list: &List) -> &Command {
        &list[0].and_or.first.commands[0]
    }

    #[test]
    fn simple_and_list() {
        let lists = parse("echo a; echo b &\nls | wc -l && true || false\n");
        assert_eq!(lists.len(), 2);
        assert_eq!(lists[0].len(), 2);
        assert!(lists[0][1].background);
        assert_eq!(lists[1][0].and_or.first.commands.len(), 2);
        assert_eq!(lists[1][0].and_or.rest.len(), 2);
    }

    #[test]
    fn assignments_and_redirects() {
        let lists = parse("A=1 B=2 cmd x=y 2>&1 <in");
        let Command::Simple(cmd) = first_command(&lists[0]) else {
            panic!();
        };

        assert_eq!(cmd.assigns.len(), 2);
        assert_eq!(cmd.words.len(), 2);
        assert_eq!(cmd.redirects.len(), 2);
        assert_eq!(cmd.redirects[0].fd, Some(2));
        assert_eq!(cmd.redirects[0].op, RedirOp::DupOutput);
    }

    #[test]
    fn compound_commands() {
        let input = "if a; then b; elif c; then d; else e; fi
            while a; do b; done
            for x in 1 2 3; do echo $x; done
            for x do echo; done
            case $x in a|b) echo ab;; (c) echo c;; *) ;; esac
            { a; b; } > out
            (a; b)
            f() { echo f; }
        ";
        let lists = parse(input);
        assert_eq!(lists.len(), 8);
        assert!(matches!(
            first_command(&lists[0]),
            Command::Compound(Compound::If { .. }, _)
        ));
        let Command::Compound(Compound::Case { items, .. }, _) = first_command(&lists[4]) else {
            panic!();
        };

        assert_eq!(items.len(), 3);
        assert_eq!(items[0].patterns.len(), 2);
        let Command::Compound(_, redirects) = first_command(&lists[5]) else {
            panic!();
        };

        assert_eq!(redirects.len(), 1);
        assert!(matches!(first_command(&lists[7]), Command::FuncDef(..)));
    }

    #[test]
    fn reserved_words_only_in_command_position() {
        let lists = parse("echo if then fi");
        assert_eq!(
            words(first_command(&lists[0])),
            vec!["echo", "if", "then", "fi"]
        );
    }

    #[test]
    fn heredoc() {
        let lists = parse("cat <<EOF; cat <<-'END'\nhello $x\nEOF\n\tworld\n\tEND\necho done\n");
        assert_eq!(lists.len(), 2);
        let mut bodies = Vec::new();
        for item in &lists[0] {
            let Command::Simple(cmd) = &item.and_or.first.commands[0] else {
                panic!();
            };

            let RedirTarget::HereDoc(body) = &cmd.redirects[0].target else {
                panic!();
            };

            bodies.push(body.get().unwrap().clone());
        }

        assert_eq!(bodies[0].parts.len(), 3);
        assert_eq!(bodies[1].parts, vec![WordPart::Quoted(b"world\n".to_vec())]);
    }

    #[test]
    fn syntax_errors() {
        assert!(matches!(parse_err("if true; then"), ParseError::Incomplete));
        assert!(matches!(parse_err("echo 'abc"), ParseError::Incomplete));
        assert!(matches!(parse_err("fi"), ParseError::Syntax(_)));
        assert!(matches!(parse_err("echo a; ;"), ParseError::Syntax(_)));
        assert!(matches!(parse_err("{ }"), ParseError::Syntax(_)));
    }

    #[test]
    fn alias_simple() {
        let lists = parse_with_aliases("ll /tmp", &[("ll", "ls -l")]);
        assert_eq!(words(first_command(&lists[0])), vec!["ls", "-l", "/tmp"]);
    }

    #[test]
    fn alias_not_recursive() {
        let lists = parse_with_aliases("ls x", &[("ls", "ls -F")]);
        assert_eq!(words(first_command(&lists[0])), vec!["ls", "-F", "x"]);

        let lists = parse_with_aliases("a", &[("a", "b"), ("b", "a")]);
        assert_eq!(words(first_command(&lists[0])), vec!["a"]);
    }

    #[test]
    fn alias_only_in_command_position() {
        let lists = parse_with_aliases("echo ll", &[("ll", "ls -l")]);
        assert_eq!(words(first_command(&lists[0])), vec!["echo", "ll"]);
    }

    #[test]
    fn alias_quoted_is_not_substituted() {
        let lists = parse_with_aliases("'ll' \\ll", &[("ll", "ls -l")]);
        let Command::Simple(cmd) = first_command(&lists[0]) else {
            panic!();
        };

        assert_eq!(cmd.words.len(), 2);
    }

    #[test]
    fn alias_trailing_blank() {
        let aliases = [("e", "echo "), ("ll", "ls -l")];
        let lists = parse_with_aliases("e ll", &aliases);
        assert_eq!(words(first_command(&lists[0])), vec!["echo", "ls", "-l"]);

        let lists = parse_with_aliases("e e", &aliases);
        assert_eq!(words(first_command(&lists[0])), vec!["echo", "echo"]);
    }

    #[test]
    fn alias_with_operators() {
        let aliases = [("both", "echo a; echo b |"), ("quiet", ">/dev/null")];
        let lists = parse_with_aliases("both cat\nquiet echo x", &aliases);
        assert_eq!(lists[0].len(), 2);
        assert_eq!(lists[0][1].and_or.first.commands.len(), 2);

        let Command::Simple(cmd) = first_command(&lists[1]) else {
            panic!();
        };

        assert_eq!(cmd.redirects.len(), 1);
        assert_eq!(cmd.words.len(), 2);
    }

    #[test]
    fn alias_to_reserved_word() {
        let aliases = [("loop", "while true; do")];
        let lists = parse_with_aliases("loop echo; done", &aliases);
        assert!(matches!(
            first_command(&lists[0]),
            Command::Compound(Compound::While { .. }, _)
        ));
    }

    #[test]
    fn alias_in_command_subst() {
        let lists = parse_with_aliases("echo $(ll)", &[("ll", "ls -l")]);
        let Command::Simple(cmd) = first_command(&lists[0]) else {
            panic!();
        };

        let WordPart::CommandSubst(inner) = &cmd.words[1].parts[0] else {
            panic!();
        };

        assert_eq!(words(first_command(inner)), vec!["ls", "-l"]);
    }
}
