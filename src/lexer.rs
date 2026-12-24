//! The tokenizer (POSIX 2.3 "Token Recognition").
//!
//! The parser pulls one token at a time. Input comes from a stack of frames:
//! the bottom frame is the script (or stdin), and each alias substitution
//! pushes its value as a new frame on top so that it is tokenized as if it
//! were part of the input.
use std::cell::OnceCell;
use std::collections::BTreeMap;
use std::fmt;
use std::mem;
use std::rc::Rc;
use std::str;

use crate::ast::List;
use crate::ast::RedirOp;
use crate::parser::Parser;
use crate::parser::parse_program;
use crate::prompt::LineEditor;
use crate::prompt::ReadLine;
use crate::word::Param;
use crate::word::ParamOp;
use crate::word::Word;
use crate::word::WordPart;
use crate::word::is_digits;

pub type Aliases = Rc<BTreeMap<String, Vec<u8>>>;

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Op {
    /// `;`
    Semi,
    /// `;;`
    DSemi,
    /// `;&`
    SemiAmp,
    /// `&`
    Amp,
    /// `&&`
    AndIf,
    /// `|`
    Pipe,
    /// `|&` (Bash): `|` with `2>&1`.
    PipeAmp,
    /// `||`
    OrIf,
    /// `(`
    LParen,
    /// `)`
    RParen,
    /// `<`
    Less,
    /// `>`
    Great,
    /// `<<`
    DLess,
    /// `<<-`
    DLessDash,
    /// `<<<` (Bash)
    TLess,
    /// `>>`
    DGreat,
    /// `<&`
    LessAnd,
    /// `>&`
    GreatAnd,
    /// `<>`
    LessGreat,
    /// `>|`
    Clobber,
}

impl Op {
    pub fn as_str(self) -> &'static str {
        match self {
            Op::Semi => ";",
            Op::DSemi => ";;",
            Op::SemiAmp => ";&",
            Op::Amp => "&",
            Op::AndIf => "&&",
            Op::Pipe => "|",
            Op::PipeAmp => "|&",
            Op::OrIf => "||",
            Op::LParen => "(",
            Op::RParen => ")",
            Op::Less => "<",
            Op::Great => ">",
            Op::DLess => "<<",
            Op::DLessDash => "<<-",
            Op::TLess => "<<<",
            Op::DGreat => ">>",
            Op::LessAnd => "<&",
            Op::GreatAnd => ">&",
            Op::LessGreat => "<>",
            Op::Clobber => ">|",
        }
    }

    /// Returns the redirection if it's a redirection operator.
    pub fn redir_op(self) -> Option<RedirOp> {
        let op = match self {
            Op::Less => RedirOp::Input,
            Op::Great => RedirOp::Output,
            Op::DGreat => RedirOp::Append,
            Op::Clobber => RedirOp::Clobber,
            Op::LessGreat => RedirOp::ReadWrite,
            Op::LessAnd => RedirOp::DupInput,
            Op::GreatAnd => RedirOp::DupOutput,
            Op::DLess | Op::DLessDash => RedirOp::HereDoc,
            Op::TLess => RedirOp::HereString,
            _ => return None,
        };

        Some(op)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Token {
    /// A word. The flag is set if it follows an alias whose value ends with
    /// a blank, which makes it eligible for alias substitution.
    Word(Word, bool),
    /// Digits followed by `<` or `>`, like `2` in `2>/dev/null`.
    IoNumber(i32),
    Op(Op),
    Newline,
    Eof,
}

#[derive(Debug, Clone, PartialEq)]
pub enum ParseError {
    /// The input ended in the middle of a command.
    Incomplete,
    Syntax(String),
}

/// Prompts printed when reading interactive input.
pub struct Prompt {
    pub ps1: Vec<u8>,
    pub ps2: Vec<u8>,
    /// Whether the next line is the first line of a command.
    pub first: bool,
    /// Edits lines if the input is a terminal.
    pub editor: LineEditor,
}

impl Prompt {
    pub fn new() -> Prompt {
        Prompt {
            ps1: Vec::new(),
            ps2: Vec::new(),
            first: true,
            editor: LineEditor::new(),
        }
    }
}

#[derive(Clone)]
struct Frame {
    bytes: Vec<u8>,
    pos: usize,
    /// The alias name if this frame is an alias value.
    alias: Option<String>,
}

#[derive(Clone)]
struct PendingHereDoc {
    delimiter: Vec<u8>,
    strip_tabs: bool,
    quoted: bool,
    body: Rc<OnceCell<Word>>,
}

/// A position to go back to with `Lexer::rewind`.
struct Checkpoint {
    /// The position in the bottom frame, whose bytes only grow.
    base_pos: usize,
    /// The alias frames on top of it.
    alias_frames: Vec<Frame>,
    heredocs: Vec<PendingHereDoc>,
    line: usize,
    capture_lens: Vec<usize>,
}

pub struct Lexer {
    frames: Vec<Frame>,
    /// The file descriptor to read more lines from, if any.
    fd: Option<i32>,
    eof: bool,
    /// Ctrl-C was pressed at a prompt. The input looks ended until
    /// `take_interrupted`, so that the parser stops.
    interrupted: bool,
    heredocs: Vec<PendingHereDoc>,
    pub lookahead: Option<Token>,
    pub aliases: Aliases,
    pub prompt: Option<Prompt>,
    /// Echo input lines to stderr (`set -v`).
    pub verbose: bool,
    pub line: usize,
    /// Buffers capturing the source bytes of words being scanned.
    captures: Vec<Vec<u8>>,
    /// While positive, consumed bytes are kept for `rewind`.
    checkpoints: usize,
    /// The position in the bottom frame up to which `verbose` has echoed.
    echoed: usize,
}

impl Lexer {
    pub fn from_bytes(bytes: Vec<u8>) -> Lexer {
        Lexer {
            frames: vec![Frame {
                bytes,
                pos: 0,
                alias: None,
            }],
            fd: None,
            eof: true,
            interrupted: false,
            heredocs: Vec::new(),
            lookahead: None,
            aliases: Rc::new(BTreeMap::new()),
            prompt: None,
            verbose: false,
            line: 1,
            captures: Vec::new(),
            checkpoints: 0,
            echoed: 0,
        }
    }

    /// Reads input line by line from `fd`. It reads one byte at a time so
    /// that commands we run can read the rest of the input.
    pub fn from_fd(fd: i32) -> Lexer {
        let mut lexer = Lexer::from_bytes(Vec::new());
        lexer.fd = Some(fd);
        lexer.eof = false;
        lexer
    }

    pub fn next_token(&mut self) -> Result<Token, ParseError> {
        if let Some(token) = self.lookahead.take() {
            return Ok(token);
        }

        self.lex()
    }

    pub fn peek_token(&mut self) -> Result<&Token, ParseError> {
        if self.lookahead.is_none() {
            let token = self.lex()?;
            self.lookahead = Some(token);
        }

        Ok(self.lookahead.as_ref().unwrap())
    }

    /// Pushes an alias value to be tokenized next.
    pub fn push_alias(&mut self, name: String, value: Vec<u8>) {
        self.frames.push(Frame {
            bytes: value,
            pos: 0,
            alias: Some(name),
        });
    }

    /// Returns true if we're in the middle of substituting the alias.
    pub fn is_alias_active(&self, name: &str) -> bool {
        for frame in &self.frames {
            if frame.alias.as_deref() == Some(name) {
                return true;
            }
        }

        false
    }

    /// Registers a here-document whose body starts after the next newline.
    pub fn add_heredoc(
        &mut self,
        delimiter: Vec<u8>,
        strip_tabs: bool,
        quoted: bool,
    ) -> Rc<OnceCell<Word>> {
        let body = Rc::new(OnceCell::new());
        self.heredocs.push(PendingHereDoc {
            delimiter,
            strip_tabs,
            quoted,
            body: body.clone(),
        });
        body
    }

    /// Returns true if Ctrl-C was pressed while reading a command, and gets
    /// ready to read a new one.
    pub fn take_interrupted(&mut self) -> bool {
        if !self.interrupted {
            return false;
        }

        self.interrupted = false;
        self.discard_line();
        true
    }

    /// Gets ready to read more input after the end of input (`set -o
    /// ignoreeof`).
    pub fn clear_eof(&mut self) {
        self.eof = false;
        self.discard_line();
    }

    /// Throws away the rest of the current line (after a syntax error).
    pub fn discard_line(&mut self) {
        self.frames.truncate(1);
        let frame = &mut self.frames[0];
        frame.pos = frame.bytes.len();
        self.lookahead = None;
        self.heredocs.clear();
    }

    pub fn syntax_error(&self, message: impl fmt::Display) -> ParseError {
        ParseError::Syntax(format!("line {}: syntax error: {}", self.line, message))
    }

    fn lex(&mut self) -> Result<Token, ParseError> {
        let mut after_alias = false;
        loop {
            // Leave alias frames that have been fully read.
            let top = self.frames.len() - 1;
            if top > 0 && self.frames[top].pos == self.frames[top].bytes.len() {
                let frame = self.frames.pop().unwrap();
                if matches!(frame.bytes.last(), Some(b' ' | b'\t')) {
                    after_alias = true;
                }

                continue;
            }

            let Some(c) = self.peek() else {
                return Ok(Token::Eof);
            };

            match c {
                b' ' | b'\t' => self.bump(),
                b'\\' if self.peek_at(1) == Some(b'\n') => {
                    self.bump();
                    self.bump();
                }
                b'#' => self.skip_comment(),
                b'\n' => {
                    self.bump();
                    self.read_heredocs()?;
                    return Ok(Token::Newline);
                }
                b'&' | b'|' | b';' | b'<' | b'>' | b'(' | b')' => {
                    return Ok(Token::Op(self.scan_operator()));
                }
                _ => return self.scan_word_token(after_alias),
            }
        }
    }

    fn skip_comment(&mut self) {
        loop {
            match self.peek() {
                None | Some(b'\n') => break,
                Some(_) => self.bump(),
            }
        }
    }

    fn scan_operator(&mut self) -> Op {
        let c = self.peek().unwrap();
        self.bump();
        self.skip_line_continuations();

        // Extend the operator with the next byte if possible.
        let next = self.peek();
        let (op, extended) = match (c, next) {
            (b'&', Some(b'&')) => (Op::AndIf, true),
            (b'&', _) => (Op::Amp, false),
            (b'|', Some(b'|')) => (Op::OrIf, true),
            (b'|', Some(b'&')) => (Op::PipeAmp, true),
            (b'|', _) => (Op::Pipe, false),
            (b';', Some(b';')) => (Op::DSemi, true),
            (b';', Some(b'&')) => (Op::SemiAmp, true),
            (b';', _) => (Op::Semi, false),
            (b'(', _) => (Op::LParen, false),
            (b')', _) => (Op::RParen, false),
            (b'<', Some(b'<')) => (Op::DLess, true),
            (b'<', Some(b'&')) => (Op::LessAnd, true),
            (b'<', Some(b'>')) => (Op::LessGreat, true),
            (b'<', _) => (Op::Less, false),
            (b'>', Some(b'>')) => (Op::DGreat, true),
            (b'>', Some(b'&')) => (Op::GreatAnd, true),
            (b'>', Some(b'|')) => (Op::Clobber, true),
            _ => (Op::Great, false),
        };

        if extended {
            self.bump();
        }

        // `<<-` and `<<<`.
        if op == Op::DLess {
            self.skip_line_continuations();
            match self.peek() {
                Some(b'-') => {
                    self.bump();
                    return Op::DLessDash;
                }
                Some(b'<') => {
                    self.bump();
                    return Op::TLess;
                }
                _ => {}
            }
        }

        op
    }

    fn scan_word_token(&mut self, after_alias: bool) -> Result<Token, ParseError> {
        self.captures.push(Vec::new());
        let result = self.scan_word();
        let raw = self.captures.pop().unwrap();
        let parts = result?;

        // Digits right before `<` or `>` are an IO number.
        if let [WordPart::Literal(text)] = parts.as_slice() {
            if is_digits(text)
                && matches!(self.peek(), Some(b'<' | b'>'))
                && let Ok(text) = str::from_utf8(text)
                && let Ok(fd) = text.parse()
            {
                return Ok(Token::IoNumber(fd));
            }
        }

        Ok(Token::Word(Word { parts, raw }, after_alias))
    }

    /// Scans an unquoted word until a blank, a newline, or an operator.
    fn scan_word(&mut self) -> Result<Vec<WordPart>, ParseError> {
        let mut parts = Vec::new();
        loop {
            let Some(c) = self.peek() else {
                break;
            };

            match c {
                b' ' | b'\t' | b'\n' | b'&' | b'|' | b';' | b'<' | b'>' | b'(' | b')' => break,
                b'\'' => {
                    let text = self.scan_single_quoted()?;
                    parts.push(WordPart::Quoted(text));
                }
                b'"' => {
                    self.bump();
                    let inner = self.scan_quoted_text(false)?;
                    parts.push(WordPart::DoubleQuoted(inner));
                }
                b'\\' => self.scan_backslash(&mut parts),
                _ => self.scan_common(&mut parts, c, false)?,
            }
        }

        Ok(parts)
    }

    /// Scans what's common in all word contexts: `$...`, `` `...` ``, or
    /// a literal byte.
    fn scan_common(
        &mut self,
        parts: &mut Vec<WordPart>,
        c: u8,
        in_dq: bool,
    ) -> Result<(), ParseError> {
        match c {
            b'$' => self.scan_dollar(parts, in_dq)?,
            b'`' => {
                let list = self.scan_backquote(in_dq)?;
                parts.push(WordPart::CommandSubst(list));
            }
            _ => {
                self.bump();
                push_literal(parts, c);
            }
        }

        Ok(())
    }

    /// Scans `\x` outside of quotes.
    fn scan_backslash(&mut self, parts: &mut Vec<WordPart>) {
        self.bump();
        match self.peek() {
            // Line continuation.
            Some(b'\n') => self.bump(),
            Some(c) => {
                self.bump();
                push_quoted(parts, c);
            }
            None => push_literal(parts, b'\\'),
        }
    }

    /// Scans `\x` inside double quotes, where only some characters can be
    /// escaped.
    fn scan_quoted_backslash(&mut self, parts: &mut Vec<WordPart>, dquote: bool) {
        self.bump();
        match self.peek() {
            Some(b'\n') => self.bump(),
            Some(c) if c == b'$' || c == b'`' || c == b'\\' || (dquote && c == b'"') => {
                self.bump();
                push_literal(parts, c);
            }
            _ => push_literal(parts, b'\\'),
        }
    }

    fn scan_single_quoted(&mut self) -> Result<Vec<u8>, ParseError> {
        self.bump();
        let mut text = Vec::new();
        loop {
            let Some(c) = self.peek() else {
                return Err(ParseError::Incomplete);
            };

            self.bump();
            if c == b'\'' {
                break;
            }

            text.push(c);
        }

        Ok(text)
    }

    /// Scans the inside of double quotes (after `"`), or a here-document
    /// body if `heredoc` is true.
    fn scan_quoted_text(&mut self, heredoc: bool) -> Result<Vec<WordPart>, ParseError> {
        let mut parts = Vec::new();
        loop {
            let Some(c) = self.peek() else {
                if heredoc {
                    break;
                }

                return Err(ParseError::Incomplete);
            };

            match c {
                b'"' if !heredoc => {
                    self.bump();
                    break;
                }
                b'\\' => self.scan_quoted_backslash(&mut parts, !heredoc),
                _ => self.scan_common(&mut parts, c, true)?,
            }
        }

        Ok(parts)
    }

    /// Scans what follows `$`.
    fn scan_dollar(&mut self, parts: &mut Vec<WordPart>, in_dq: bool) -> Result<(), ParseError> {
        self.bump();
        self.skip_line_continuations();
        let Some(c) = self.peek() else {
            push_literal(parts, b'$');
            return Ok(());
        };

        match c {
            b'{' => {
                self.bump();
                let param = self.scan_braced_param(in_dq)?;
                parts.push(WordPart::Param(param));
            }
            b'(' => {
                self.bump();
                self.skip_line_continuations();
                if self.peek() == Some(b'(') {
                    let part = self.scan_arith_or_subshell()?;
                    parts.push(part);
                } else {
                    let list = self.scan_command_subst()?;
                    parts.push(WordPart::CommandSubst(list));
                }
            }
            b'\'' if !in_dq => {
                let text = self.scan_dollar_single_quoted()?;
                parts.push(WordPart::Quoted(text));
            }
            _ if is_name_start(c) => {
                let name = self.scan_while(is_name_char);
                parts.push(WordPart::Param(plain_param(name)));
            }
            _ if c.is_ascii_digit() || is_special_param(c) => {
                self.bump();
                parts.push(WordPart::Param(plain_param((c as char).to_string())));
            }
            _ => push_literal(parts, b'$'),
        }

        Ok(())
    }

    /// Scans `${...}` (after `${`).
    fn scan_braced_param(&mut self, in_dq: bool) -> Result<Param, ParseError> {
        self.skip_line_continuations();

        // `${#name}` is the length; `${#}` is the number of arguments.
        let mut length = false;
        if self.peek() == Some(b'#')
            && let Some(next) = self.peek_after_continuations_from(1)
            && (is_name_char(next) || is_special_param(next))
        {
            length = true;
            self.bump();
            self.skip_line_continuations();
        }

        let name = self.scan_param_name()?;
        self.skip_line_continuations();
        if length {
            if self.peek() != Some(b'}') {
                return Err(self.syntax_error("invalid parameter expansion"));
            }

            self.bump();
            return Ok(Param {
                name,
                op: ParamOp::Length,
                colon: false,
                word: Word::default(),
                second: None,
            });
        }

        let Some(mut c) = self.peek() else {
            return Err(ParseError::Incomplete);
        };

        if c == b'}' {
            self.bump();
            return Ok(plain_param(name));
        }

        // An optional `:` before `-=?+`.
        let mut colon = false;
        if c == b':' {
            colon = true;
            self.bump();
            self.skip_line_continuations();
            let Some(next) = self.peek() else {
                return Err(ParseError::Incomplete);
            };

            c = next;

            // `${x:offset}` and `${x:offset:length}`.
            if !matches!(c, b'-' | b'=' | b'?' | b'+') {
                let offset = self.scan_param_word(in_dq, false, b':')?;
                let mut length = None;
                if self.peek() == Some(b':') {
                    self.bump();
                    length = Some(self.scan_param_word(in_dq, false, b'}')?);
                }

                self.bump();
                return Ok(Param {
                    name,
                    op: ParamOp::Substring,
                    colon: false,
                    word: offset,
                    second: length,
                });
            }
        }

        // `${x/pattern/replacement}` and the `//`, `/#`, and `/%` forms.
        if c == b'/' && !colon {
            self.bump();
            let op = match self.peek() {
                Some(b'/') => ParamOp::ReplaceAll,
                Some(b'#') => ParamOp::ReplacePrefix,
                Some(b'%') => ParamOp::ReplaceSuffix,
                _ => ParamOp::Replace,
            };

            if op != ParamOp::Replace {
                self.bump();
            }

            let pattern = self.scan_param_word(in_dq, true, b'/')?;
            let mut replacement = None;
            if self.peek() == Some(b'/') {
                self.bump();
                replacement = Some(self.scan_param_word(in_dq, false, b'}')?);
            }

            self.bump();
            return Ok(Param {
                name,
                op,
                colon: false,
                word: pattern,
                second: replacement,
            });
        }

        let op = match c {
            b'-' => ParamOp::Default,
            b'=' => ParamOp::Assign,
            b'?' => ParamOp::Error,
            b'+' => ParamOp::Alternative,
            b'%' if !colon => {
                if self.peek_at(1) == Some(b'%') {
                    self.bump();
                    ParamOp::RemoveLargestSuffix
                } else {
                    ParamOp::RemoveSmallestSuffix
                }
            }
            b'#' if !colon => {
                if self.peek_at(1) == Some(b'#') {
                    self.bump();
                    ParamOp::RemoveLargestPrefix
                } else {
                    ParamOp::RemoveSmallestPrefix
                }
            }
            _ => return Err(self.syntax_error("invalid parameter expansion")),
        };

        // Single quotes in a pattern are quotes even inside double quotes.
        let is_pattern = matches!(c, b'%' | b'#');
        self.bump();
        let word = self.scan_param_word(in_dq, is_pattern, b'}')?;
        self.bump();
        Ok(Param {
            name,
            op,
            colon,
            word,
            second: None,
        })
    }

    /// Scans bytes while `accept` returns true, skipping line continuations.
    fn scan_while(&mut self, accept: fn(u8) -> bool) -> String {
        let mut text = String::new();
        while let Some(c) = self.peek() {
            if accept(c) {
                text.push(c as char);
                self.bump();
                continue;
            }

            if c == b'\\' && self.peek_at(1) == Some(b'\n') {
                self.bump();
                self.bump();
                continue;
            }

            break;
        }

        text
    }

    fn scan_param_name(&mut self) -> Result<String, ParseError> {
        let Some(c) = self.peek() else {
            return Err(ParseError::Incomplete);
        };

        // A variable name, a positional parameter like `${10}`, or a
        // special parameter.
        if is_name_start(c) {
            return Ok(self.scan_while(is_name_char));
        }

        if c.is_ascii_digit() {
            return Ok(self.scan_while(is_digit));
        }

        if is_special_param(c) {
            self.bump();
            return Ok((c as char).to_string());
        }

        Err(self.syntax_error("invalid parameter expansion"))
    }

    /// Scans the word in `${x:-word}` until the closing `}`, or until `stop`
    /// (like the `:` in `${x:offset:length}`).
    fn scan_param_word(
        &mut self,
        in_dq: bool,
        is_pattern: bool,
        stop: u8,
    ) -> Result<Word, ParseError> {
        let mut parts = Vec::new();
        loop {
            let Some(c) = self.peek() else {
                return Err(ParseError::Incomplete);
            };

            if c == stop {
                break;
            }

            match c {
                b'}' => break,
                // A pattern is not quoted by the double quotes around `${}`.
                b'\\' if in_dq && !is_pattern => {
                    if self.peek_at(1) == Some(b'}') {
                        self.bump();
                        self.bump();
                        push_literal(&mut parts, b'}');
                    } else {
                        self.scan_quoted_backslash(&mut parts, true);
                    }
                }
                b'\\' => self.scan_backslash(&mut parts),
                b'\'' if !in_dq || is_pattern => {
                    let text = self.scan_single_quoted()?;
                    parts.push(WordPart::Quoted(text));
                }
                b'"' => {
                    self.bump();
                    let inner = self.scan_quoted_text(false)?;
                    parts.push(WordPart::DoubleQuoted(inner));
                }
                _ => self.scan_common(&mut parts, c, in_dq)?,
            }
        }

        Ok(Word {
            parts,
            raw: Vec::new(),
        })
    }

    /// Scans `$((...))` (after `$(`). If it can't be an arithmetic expansion,
    /// it's a command substitution starting with a subshell like
    /// `$((a) | b)` (POSIX 2.6.3).
    fn scan_arith_or_subshell(&mut self) -> Result<WordPart, ParseError> {
        let checkpoint = self.checkpoint();
        self.bump();
        let arith = self.scan_arith();
        self.checkpoints -= 1;
        let err = match arith {
            Ok(expr) => return Ok(WordPart::Arith(expr)),
            Err(err) => err,
        };

        // If both fail, it's more likely a mistake in an expression.
        self.rewind(checkpoint);
        match self.scan_command_subst() {
            Ok(list) => Ok(WordPart::CommandSubst(list)),
            Err(_) => Err(err),
        }
    }

    /// Remembers the current position, and keeps the bytes consumed from now
    /// on until `checkpoints` is decremented.
    fn checkpoint(&mut self) -> Checkpoint {
        self.checkpoints += 1;
        let mut capture_lens = Vec::new();
        for capture in &self.captures {
            capture_lens.push(capture.len());
        }

        Checkpoint {
            base_pos: self.frames[0].pos,
            alias_frames: self.frames[1..].to_vec(),
            heredocs: self.heredocs.clone(),
            line: self.line,
            capture_lens,
        }
    }

    /// Goes back to the checkpoint.
    fn rewind(&mut self, checkpoint: Checkpoint) {
        self.frames.truncate(1);
        self.frames[0].pos = checkpoint.base_pos;
        self.frames.extend(checkpoint.alias_frames);
        self.heredocs = checkpoint.heredocs;
        self.line = checkpoint.line;
        for (i, len) in checkpoint.capture_lens.into_iter().enumerate() {
            self.captures[i].truncate(len);
        }
    }

    /// Scans `$((...))` (after `$((`).
    fn scan_arith(&mut self) -> Result<Word, ParseError> {
        let mut parts = Vec::new();
        let mut depth = 0;
        loop {
            let Some(c) = self.peek() else {
                return Err(ParseError::Incomplete);
            };

            match c {
                b'(' => {
                    depth += 1;
                    self.bump();
                    push_literal(&mut parts, c);
                }
                b')' if depth > 0 => {
                    depth -= 1;
                    self.bump();
                    push_literal(&mut parts, c);
                }
                b')' => {
                    if self.peek_at(1) != Some(b')') {
                        return Err(self.syntax_error("missing closing ))"));
                    }

                    self.bump();
                    self.bump();
                    break;
                }
                b'\\' => self.scan_quoted_backslash(&mut parts, true),
                _ => self.scan_common(&mut parts, c, true)?,
            }
        }

        Ok(Word {
            parts,
            raw: Vec::new(),
        })
    }

    /// Parses `$(...)` (after `$(`) with a nested parser on the same input.
    fn scan_command_subst(&mut self) -> Result<List, ParseError> {
        let saved = self.lookahead.take();
        let result = Parser::new(self).subst_body();
        self.lookahead = saved;
        result
    }

    /// Scans `` `...` ``. Backslashes are processed first, and then the text
    /// is parsed as a separate program.
    fn scan_backquote(&mut self, in_dq: bool) -> Result<List, ParseError> {
        let line = self.line;
        self.bump();
        let mut text = Vec::new();
        loop {
            let Some(c) = self.peek() else {
                return Err(ParseError::Incomplete);
            };

            self.bump();
            match c {
                b'`' => break,
                b'\\' => match self.peek() {
                    Some(n) if n == b'$' || n == b'`' || n == b'\\' || (in_dq && n == b'"') => {
                        self.bump();
                        text.push(n);
                    }
                    _ => text.push(b'\\'),
                },
                _ => text.push(c),
            }
        }

        parse_program(text, self.aliases.clone(), line)
    }

    /// Scans `$'...'` (POSIX 2024).
    fn scan_dollar_single_quoted(&mut self) -> Result<Vec<u8>, ParseError> {
        self.bump();
        let mut text = Vec::new();
        loop {
            let Some(c) = self.peek() else {
                return Err(ParseError::Incomplete);
            };

            self.bump();
            if c == b'\'' {
                break;
            }

            if c != b'\\' {
                text.push(c);
                continue;
            }

            self.scan_ansi_escape(&mut text)?;
        }

        Ok(text)
    }

    /// Scans an escape sequence in `$'...'` (after the backslash).
    fn scan_ansi_escape(&mut self, text: &mut Vec<u8>) -> Result<(), ParseError> {
        let Some(e) = self.peek() else {
            return Err(ParseError::Incomplete);
        };

        self.bump();
        match e {
            b'n' => text.push(b'\n'),
            b't' => text.push(b'\t'),
            b'r' => text.push(b'\r'),
            b'a' => text.push(7),
            b'b' => text.push(8),
            b'e' | b'E' => text.push(27),
            b'f' => text.push(12),
            b'v' => text.push(11),
            b'\\' | b'\'' | b'"' | b'?' => text.push(e),
            b'c' => {
                // A control character like `\cA`; `\c?` is DEL and
                // `\c\\` is FS (the backslash must be escaped).
                let Some(x) = self.peek() else {
                    return Err(ParseError::Incomplete);
                };

                if x == b'\\' {
                    self.bump();
                    let Some(next) = self.peek() else {
                        return Err(ParseError::Incomplete);
                    };

                    if next == b'\\' {
                        self.bump();
                        text.push(0x1c);
                    } else {
                        text.push(0x1c);
                    }
                } else {
                    self.bump();
                    let value = if x == b'?' { 0x7f } else { x & 0x1f };
                    text.push(value);
                }
            }
            b'x' => {
                // Up to two hex digits.
                let mut value = 0;
                for _ in 0..2 {
                    let Some(digit) = self.peek_digit(16) else {
                        break;
                    };

                    self.bump();
                    value = value * 16 + digit;
                }

                text.push(value as u8);
            }
            b'0'..=b'7' => {
                // Up to three octal digits.
                let mut value = (e - b'0') as u32;
                for _ in 0..2 {
                    let Some(digit) = self.peek_digit(8) else {
                        break;
                    };

                    self.bump();
                    value = value * 8 + digit;
                }

                text.push(value as u8);
            }
            _ => {
                text.push(b'\\');
                text.push(e);
            }
        }

        Ok(())
    }

    /// Returns the value of the next byte if it's a digit in the radix.
    fn peek_digit(&mut self, radix: u32) -> Option<u32> {
        let c = self.peek()?;
        (c as char).to_digit(radix)
    }

    /// Reads the bodies of pending here-documents (after a newline).
    fn read_heredocs(&mut self) -> Result<(), ParseError> {
        let pending = mem::take(&mut self.heredocs);
        for doc in pending {
            let mut text = Vec::new();

            // With an unquoted delimiter, line continuations are removed
            // while searching for the trailing delimiter (POSIX 2.7.4).
            loop {
                let Some((mut line, mut has_newline)) = self.read_line() else {
                    break;
                };

                if !doc.quoted {
                    while has_newline && line.last() == Some(&b'\\') {
                        line.pop();
                        let Some((next, next_newline)) = self.read_line() else {
                            break;
                        };

                        line.extend_from_slice(&next);
                        has_newline = next_newline;
                    }
                }

                if doc.strip_tabs {
                    let mut start = 0;
                    while start < line.len() && line[start] == b'\t' {
                        start += 1;
                    }

                    line.drain(..start);
                }

                if line == doc.delimiter {
                    break;
                }

                text.extend_from_slice(&line);
                text.push(b'\n');
            }

            let word = if doc.quoted {
                Word {
                    parts: vec![WordPart::Quoted(text)],
                    raw: Vec::new(),
                }
            } else {
                parse_quoted_text(text, self.aliases.clone())?
            };

            let _ = doc.body.set(word);
        }

        Ok(())
    }

    /// Reads a line without the trailing newline. Returns `None` at the end.
    /// The flag is true if the line was terminated by a newline.
    fn read_line(&mut self) -> Option<(Vec<u8>, bool)> {
        if self.peek().is_none() {
            return None;
        }

        let mut line = Vec::new();
        let mut has_newline = false;
        loop {
            let Some(c) = self.peek() else {
                break;
            };

            self.bump();
            if c == b'\n' {
                has_newline = true;
                break;
            }

            line.push(c);
        }

        Some((line, has_newline))
    }

    /// Skips backslash-newline pairs (line continuation).
    fn skip_line_continuations(&mut self) {
        while self.peek() == Some(b'\\') && self.peek_at(1) == Some(b'\n') {
            self.bump();
            self.bump();
        }
    }

    /// Returns the byte at `offset` after any line continuations.
    fn peek_after_continuations_from(&mut self, mut offset: usize) -> Option<u8> {
        loop {
            let c = self.peek_at(offset)?;
            if c == b'\\' && self.peek_at(offset + 1) == Some(b'\n') {
                offset += 2;
                continue;
            }

            return Some(c);
        }
    }

    fn peek(&mut self) -> Option<u8> {
        self.peek_at(0)
    }

    /// Returns the byte `offset` bytes ahead in the current frame.
    fn peek_at(&mut self, offset: usize) -> Option<u8> {
        loop {
            let frame = &self.frames[self.frames.len() - 1];
            if frame.pos + offset < frame.bytes.len() {
                return Some(frame.bytes[frame.pos + offset]);
            }

            if !self.refill() {
                return None;
            }
        }
    }

    fn bump(&mut self) {
        let base = self.frames.len() == 1;
        let top = self.frames.len() - 1;
        let frame = &mut self.frames[top];
        let byte = frame.bytes[frame.pos];
        if base && byte == b'\n' {
            self.line += 1;
        }

        frame.pos += 1;
        let pos = frame.pos;

        // Record source bytes for the words being scanned.
        if !self.captures.is_empty() {
            for capture in &mut self.captures {
                capture.push(byte);
            }
        }

        // `set -v`: echo the input as it is consumed.
        if base && pos > self.echoed {
            self.echoed = pos;
            if self.verbose {
                crate::io::write_all(2, &[byte]);
            }
        }
    }

    /// Reads one more line from the input file descriptor.
    fn refill(&mut self) -> bool {
        // Only the bottom frame reads from the file descriptor.
        if self.frames.len() != 1 || self.eof || self.interrupted {
            return false;
        }

        let Some(fd) = self.fd else {
            return false;
        };

        // Drop the bytes we have already consumed.
        let frame = &mut self.frames[0];
        if frame.pos == frame.bytes.len() && self.checkpoints == 0 {
            frame.bytes.clear();
            frame.pos = 0;
            self.echoed = 0;
        }

        let start = frame.bytes.len();

        // Show the prompt, and let the line editor read the line if possible.
        let mut edited = false;
        if let Some(prompt) = &mut self.prompt {
            let text = if prompt.first {
                &prompt.ps1
            } else {
                &prompt.ps2
            };

            prompt.first = false;
            match prompt.editor.read_line(fd, text) {
                ReadLine::Line(line) => {
                    frame.bytes.extend_from_slice(&line);
                    edited = true;
                }
                ReadLine::Eof => {
                    self.eof = true;
                    return false;
                }
                ReadLine::Interrupted => {
                    self.interrupted = true;
                    return false;
                }
                ReadLine::Unavailable => {
                    crate::io::write_all(2, text);
                }
            }
        }

        // Read up to a newline, one byte at a time so that commands run
        // by this line can read the rest of the input.
        while !edited {
            let Some(byte) = crate::io::read_byte(fd) else {
                self.eof = true;
                break;
            };

            frame.bytes.push(byte);
            if byte == b'\n' {
                break;
            }
        }

        frame.bytes.len() > start
    }
}

/// Parses text like a here-document body (or a prompt), where only `$`,
/// `` ` ``, and `\` are special.
pub fn parse_quoted_text(text: Vec<u8>, aliases: Aliases) -> Result<Word, ParseError> {
    let mut lexer = Lexer::from_bytes(text);
    lexer.aliases = aliases;
    match lexer.scan_quoted_text(true) {
        Ok(parts) => Ok(Word {
            parts,
            raw: Vec::new(),
        }),
        Err(ParseError::Incomplete) => Err(lexer.syntax_error("here-document is not closed")),
        Err(err) => Err(err),
    }
}

/// Decodes the contents of a `$'...'` word (the argument starts with `$'`).
pub fn decode_dollar_single_quoted(raw: &[u8]) -> Vec<u8> {
    let mut lexer = Lexer::from_bytes(raw.to_vec());
    lexer.bump();
    match lexer.scan_dollar_single_quoted() {
        Ok(text) => text,
        Err(_) => raw.to_vec(),
    }
}

fn plain_param(name: String) -> Param {
    Param {
        name,
        op: ParamOp::Plain,
        colon: false,
        word: Word::default(),
        second: None,
    }
}

/// Appends a byte to the last literal part, or starts a new one.
fn push_literal(parts: &mut Vec<WordPart>, c: u8) {
    if let Some(WordPart::Literal(text)) = parts.last_mut() {
        text.push(c);
        return;
    }

    parts.push(WordPart::Literal(vec![c]));
}

fn push_quoted(parts: &mut Vec<WordPart>, c: u8) {
    if let Some(WordPart::Quoted(text)) = parts.last_mut() {
        text.push(c);
        return;
    }

    parts.push(WordPart::Quoted(vec![c]));
}

fn is_name_start(c: u8) -> bool {
    c.is_ascii_alphabetic() || c == b'_'
}

fn is_name_char(c: u8) -> bool {
    c.is_ascii_alphanumeric() || c == b'_'
}

fn is_digit(c: u8) -> bool {
    c.is_ascii_digit()
}

fn is_special_param(c: u8) -> bool {
    matches!(c, b'@' | b'*' | b'#' | b'?' | b'-' | b'$' | b'!')
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tokens(input: &str) -> Vec<Token> {
        let mut lexer = Lexer::from_bytes(input.as_bytes().to_vec());
        let mut tokens = Vec::new();
        loop {
            let token = lexer.next_token().unwrap();
            if token == Token::Eof {
                break;
            }

            tokens.push(token);
        }

        tokens
    }

    fn lit(text: &str) -> Token {
        Token::Word(Word::from_literal(text.as_bytes()), false)
    }

    #[test]
    fn here_string_operator() {
        assert_eq!(
            tokens("cat <<<x <<-y <<z\n"),
            vec![
                lit("cat"),
                Token::Op(Op::TLess),
                lit("x"),
                Token::Op(Op::DLessDash),
                lit("y"),
                Token::Op(Op::DLess),
                lit("z"),
                Token::Newline,
            ]
        );
    }

    #[test]
    fn pipe_amp_operator() {
        assert_eq!(
            tokens("a |& b | c\n"),
            vec![
                lit("a"),
                Token::Op(Op::PipeAmp),
                lit("b"),
                Token::Op(Op::Pipe),
                lit("c"),
                Token::Newline,
            ]
        );
    }

    #[test]
    fn words_and_operators() {
        assert_eq!(
            tokens("echo hi>>out&&ls;;\n"),
            vec![
                lit("echo"),
                lit("hi"),
                Token::Op(Op::DGreat),
                lit("out"),
                Token::Op(Op::AndIf),
                lit("ls"),
                Token::Op(Op::DSemi),
                Token::Newline,
            ]
        );
    }

    #[test]
    fn io_number() {
        assert_eq!(
            tokens("2>&1 a2>x"),
            vec![
                Token::IoNumber(2),
                Token::Op(Op::GreatAnd),
                lit("1"),
                lit("a2"),
                Token::Op(Op::Great),
                lit("x"),
            ]
        );
    }

    #[test]
    fn quotes() {
        let toks = tokens(r#"a'b c'"d $x"\e"#);
        let Token::Word(word, _) = &toks[0] else {
            panic!();
        };

        assert_eq!(word.parts.len(), 4);
        assert_eq!(word.parts[1], WordPart::Quoted(b"b c".to_vec()));
        assert_eq!(word.parts[3], WordPart::Quoted(b"e".to_vec()));
    }

    #[test]
    fn comments_and_continuations() {
        assert_eq!(
            tokens("ec\\\nho a # comment\nb"),
            vec![lit("echo"), lit("a"), Token::Newline, lit("b")]
        );
    }

    #[test]
    fn incomplete_quote() {
        let mut lexer = Lexer::from_bytes(b"echo 'abc".to_vec());
        lexer.next_token().unwrap();
        assert_eq!(lexer.next_token(), Err(ParseError::Incomplete));
    }

    #[test]
    fn nested_command_subst_with_case() {
        let toks = tokens("echo $(case x in x) echo y;; esac)");
        assert_eq!(toks.len(), 2);
        let Token::Word(word, _) = &toks[1] else {
            panic!();
        };

        assert!(matches!(word.parts[0], WordPart::CommandSubst(_)));
    }

    #[test]
    fn braced_params() {
        let toks = tokens("${#x} ${x:-a b} ${x%%.*}");
        assert_eq!(toks.len(), 3);
        let Token::Word(word, _) = &toks[1] else {
            panic!();
        };

        let WordPart::Param(param) = &word.parts[0] else {
            panic!();
        };

        assert_eq!(param.op, ParamOp::Default);
        assert!(param.colon);
        assert_eq!(param.word, Word::from_literal(b"a b"));
    }

    #[test]
    fn replace_params() {
        let toks = tokens("${x/a/b} ${x//a} ${x/#a/} ${x/%a\\/b/c}");
        let mut params = Vec::new();
        for tok in &toks {
            let Token::Word(word, _) = tok else {
                panic!();
            };

            let WordPart::Param(param) = &word.parts[0] else {
                panic!();
            };

            params.push(param.clone());
        }

        assert_eq!(params[0].op, ParamOp::Replace);
        assert_eq!(params[0].second, Some(Word::from_literal(b"b")));
        assert_eq!(params[1].op, ParamOp::ReplaceAll);
        assert_eq!(params[1].second, None);
        assert_eq!(params[2].op, ParamOp::ReplacePrefix);
        assert_eq!(params[2].second, Some(Word::default()));
        assert_eq!(params[3].op, ParamOp::ReplaceSuffix);
        assert_eq!(params[3].second, Some(Word::from_literal(b"c")));
    }

    #[test]
    fn substring_params() {
        let toks = tokens("${x:1} ${x: -2:n}");
        let mut params = Vec::new();
        for tok in &toks {
            let Token::Word(word, _) = tok else {
                panic!();
            };

            let WordPart::Param(param) = &word.parts[0] else {
                panic!();
            };

            params.push(param.clone());
        }

        assert_eq!(params[0].op, ParamOp::Substring);
        assert_eq!(params[0].word, Word::from_literal(b"1"));
        assert_eq!(params[0].second, None);
        assert_eq!(params[1].word, Word::from_literal(b" -2"));
        assert_eq!(params[1].second, Some(Word::from_literal(b"n")));
    }

    #[test]
    fn dollar_single_quote() {
        let toks = tokens(r"$'a\tb\x41\101'");
        assert_eq!(
            toks[0],
            Token::Word(
                Word {
                    parts: vec![WordPart::Quoted(b"a\tbAA".to_vec())],
                    raw: br"$'a\tb\x41\101'".to_vec(),
                },
                false
            )
        );
    }
}
