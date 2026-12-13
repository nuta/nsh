//! Word expansions (POSIX 2.6).
//!
//! A word is expanded into fields. Each byte remembers where it came from
//! so that later steps know what to do with it:
//!
//! - field splitting only splits on bytes produced by unquoted expansions,
//! - pathname expansion ignores quoted pattern characters,
//! - quote removal is just taking the bytes.
use crate::arith;
use crate::glob;
use crate::io;
use crate::pattern;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::word::Param;
use crate::word::ParamOp;
use crate::word::Word;
use crate::word::WordPart;
use crate::word::is_name;

#[derive(Debug, Clone, Copy, PartialEq)]
enum Kind {
    /// Unquoted text written in the source.
    Literal,
    /// The result of an unquoted expansion.
    Expanded,
    /// Quoted text, or the result of a quoted expansion.
    Quoted,
}

#[derive(Debug, Default)]
struct Field {
    bytes: Vec<u8>,
    kinds: Vec<Kind>,
    /// Contains quotes, so it's kept even if empty (e.g. `""`).
    quoted: bool,
}

impl Field {
    /// Returns true if the byte is an IFS character produced by an expansion.
    fn is_delim(&self, ifs: &[u8], i: usize) -> bool {
        self.kinds[i] == Kind::Expanded && ifs.contains(&self.bytes[i])
    }

    /// Returns true if the byte is an IFS whitespace produced by an expansion.
    fn is_ws_delim(&self, ifs: &[u8], i: usize) -> bool {
        self.is_delim(ifs, i) && is_ifs_whitespace(self.bytes[i])
    }

    /// Builds a pattern where quoted characters are escaped by backslashes.
    fn to_pattern(&self) -> Vec<u8> {
        let mut pattern = Vec::new();
        for (i, c) in self.bytes.iter().enumerate() {
            let special = matches!(c, b'*' | b'?' | b'[' | b']' | b'\\' | b'!' | b'^' | b'-');
            if self.kinds[i] == Kind::Quoted && special {
                pattern.push(b'\\');
            }

            pattern.push(*c);
        }

        pattern
    }
}

/// Expands words into fields (command arguments, `for` words, ...).
pub fn expand_words(shell: &mut Shell, words: &[Word]) -> Result<Vec<Vec<u8>>, Unwind> {
    let mut result = Vec::new();
    for word in words {
        let fields = expand_fields(shell, word)?;
        let ifs = shell.ifs();
        for field in split_fields(fields, &ifs) {
            glob_field(shell, field, &mut result);
        }
    }

    Ok(result)
}

/// Expands a word into a single string without field splitting and
/// pathname expansion (assignments, redirection targets, `case` words).
pub fn expand_word(shell: &mut Shell, word: &Word) -> Result<Vec<u8>, Unwind> {
    let fields = expand_fields(shell, word)?;
    Ok(join_fields(fields))
}

/// Expands a word in a quoted context (here-document bodies).
pub fn expand_quoted(shell: &mut Shell, word: &Word) -> Result<Vec<u8>, Unwind> {
    let mut expander = Expander::new(shell);
    expander.expand_parts(&word.parts, true, Kind::Quoted)?;
    Ok(join_fields(expander.fields))
}

/// Expands a word into a pattern where quoted characters are escaped.
pub fn expand_pattern(shell: &mut Shell, word: &Word) -> Result<Vec<u8>, Unwind> {
    let mut expander = Expander::new(shell);
    expander.expand_parts(&word.parts, false, Kind::Literal)?;

    let mut pattern = Vec::new();
    for field in &expander.fields {
        pattern.extend_from_slice(&field.to_pattern());
    }

    Ok(pattern)
}

fn expand_fields(shell: &mut Shell, word: &Word) -> Result<Vec<Field>, Unwind> {
    let mut expander = Expander::new(shell);
    let mut parts = word.parts.as_slice();

    // Tilde expansion at the beginning of the word.
    if let Some(WordPart::Literal(text)) = parts.first()
        && text.first() == Some(&b'~')
        && let Some((home, rest)) = expand_tilde(expander.shell, text, parts.len() > 1)
    {
        expander.push(&home, Kind::Quoted);
        expander.push(rest, Kind::Literal);
        parts = &parts[1..];
    }

    expander.expand_parts(parts, false, Kind::Literal)?;
    Ok(expander.fields)
}

/// Expands `~` or `~user` at the beginning of `text`. Returns the home
/// directory and the rest of the text.
fn expand_tilde<'a>(
    shell: &Shell,
    text: &'a [u8],
    more_parts: bool,
) -> Option<(Vec<u8>, &'a [u8])> {
    let mut end = text.len();
    for (i, c) in text.iter().enumerate() {
        if *c == b'/' {
            end = i;
            break;
        }
    }

    // The prefix must not contain quoted characters (e.g. `~"user"`).
    if end == text.len() && more_parts {
        return None;
    }

    let user = &text[1..end];
    let home = if user.is_empty() {
        match shell.get_var("HOME") {
            Some(home) => home.to_vec(),
            None => home_of_user(None)?,
        }
    } else {
        home_of_user(Some(user))?
    };

    Some((home, &text[end..]))
}

fn home_of_user(name: Option<&[u8]>) -> Option<Vec<u8>> {
    use std::os::unix::ffi::OsStrExt;

    let user = match name {
        Some(name) => {
            let name = std::str::from_utf8(name).ok()?;
            nix::unistd::User::from_name(name).ok()??
        }
        None => nix::unistd::User::from_uid(nix::unistd::getuid()).ok()??,
    };

    Some(user.dir.as_os_str().as_bytes().to_vec())
}

struct Expander<'a> {
    shell: &'a mut Shell,
    fields: Vec<Field>,
}

impl<'a> Expander<'a> {
    fn new(shell: &'a mut Shell) -> Expander<'a> {
        Expander {
            shell,
            fields: vec![Field::default()],
        }
    }

    fn push(&mut self, bytes: &[u8], kind: Kind) {
        let field = self.fields.last_mut().unwrap();
        for b in bytes {
            field.bytes.push(*b);
            field.kinds.push(kind);
        }
    }

    fn new_field(&mut self, quoted: bool) {
        self.fields.push(Field {
            quoted,
            ..Field::default()
        });
    }

    fn mark_quoted(&mut self) {
        self.fields.last_mut().unwrap().quoted = true;
    }

    /// Expands parts. `quoted` is set inside double quotes. `literal_kind`
    /// is the kind of unquoted literal text: in `${x:-a b}`, the `a b` is
    /// subject to field splitting.
    fn expand_parts(
        &mut self,
        parts: &[WordPart],
        quoted: bool,
        literal_kind: Kind,
    ) -> Result<(), Unwind> {
        for part in parts {
            self.expand_part(part, quoted, literal_kind)?;
        }

        Ok(())
    }

    fn expand_part(
        &mut self,
        part: &WordPart,
        quoted: bool,
        literal_kind: Kind,
    ) -> Result<(), Unwind> {
        let kind = if quoted { Kind::Quoted } else { Kind::Expanded };
        match part {
            WordPart::Literal(text) => {
                let kind = if quoted { Kind::Quoted } else { literal_kind };
                self.push(text, kind);
            }
            WordPart::Quoted(text) => {
                self.mark_quoted();
                self.push(text, Kind::Quoted);
            }
            WordPart::DoubleQuoted(inner) => {
                // `"$@"` with no arguments expands to no fields at all.
                if !(is_lone_at(inner) && self.shell.args.is_empty()) {
                    self.mark_quoted();
                }

                self.expand_parts(inner, true, Kind::Quoted)?;
            }
            WordPart::Param(param) => self.expand_param(param, quoted)?,
            WordPart::CommandSubst(list) => {
                let output = self.shell.command_subst(list)?;
                self.push(&output, kind);
            }
            WordPart::Arith(expr) => {
                let mut expander = Expander::new(self.shell);
                expander.expand_parts(&expr.parts, true, Kind::Quoted)?;
                let text = join_fields(expander.fields);
                match arith::eval(self.shell, &text) {
                    Ok(value) => self.push(value.to_string().as_bytes(), kind),
                    Err(message) => return Err(expansion_error(self.shell, &message)),
                }
            }
        }

        Ok(())
    }

    fn expand_param(&mut self, param: &Param, quoted: bool) -> Result<(), Unwind> {
        let kind = if quoted { Kind::Quoted } else { Kind::Expanded };
        let name = param.name.as_str();
        let is_at = name == "@" || name == "*";

        // `$@` and `$*` expand to multiple fields.
        if param.op == ParamOp::Plain && is_at {
            self.expand_at(name == "@", quoted);
            return Ok(());
        }

        let value = self.shell.get_param(name);
        let is_set = match &value {
            Some(value) => !(param.colon && value.is_empty()),
            None => false,
        };

        match param.op {
            ParamOp::Plain => match value {
                Some(value) => self.push(&value, kind),
                None => self.check_unset(name)?,
            },
            ParamOp::Length => {
                if value.is_none() {
                    self.check_unset(name)?;
                }

                let len = char_count(&value.unwrap_or_default());
                self.push(len.to_string().as_bytes(), kind);
            }
            ParamOp::Default => {
                if is_set {
                    self.push(&value.unwrap(), kind);
                } else {
                    self.expand_parts(&param.word.parts, quoted, Kind::Expanded)?;
                }
            }
            ParamOp::Alternative => {
                if is_set {
                    self.expand_parts(&param.word.parts, quoted, Kind::Expanded)?;
                }
            }
            ParamOp::Assign => {
                if is_set {
                    self.push(&value.unwrap(), kind);
                    return Ok(());
                }

                let new_value = self.expand_text(&param.word)?;
                if !is_name(name.as_bytes()) {
                    let message = format!("{}: cannot assign in this way", name);
                    return Err(expansion_error(self.shell, &message));
                }

                if let Err(message) = self.shell.set_var(name, new_value.clone()) {
                    return Err(expansion_error(self.shell, &message));
                }

                self.push(&new_value, kind);
            }
            ParamOp::Error => {
                if is_set {
                    self.push(&value.unwrap(), kind);
                    return Ok(());
                }

                let mut message = self.expand_text(&param.word)?;
                if message.is_empty() {
                    message = b"parameter null or not set".to_vec();
                }

                let message = format!("{}: {}", name, String::from_utf8_lossy(&message));
                return Err(expansion_error(self.shell, &message));
            }
            ParamOp::RemoveSmallestSuffix
            | ParamOp::RemoveLargestSuffix
            | ParamOp::RemoveSmallestPrefix
            | ParamOp::RemoveLargestPrefix => {
                if value.is_none() {
                    self.check_unset(name)?;
                }

                let value = value.unwrap_or_default();
                let pattern = expand_pattern(self.shell, &param.word)?;
                let result = remove_pattern(param.op, &pattern, &value);
                self.push(result, kind);
            }
        }

        Ok(())
    }

    /// `$@`, `$*`, `"$@"`, and `"$*"`.
    fn expand_at(&mut self, at: bool, quoted: bool) {
        let args = self.shell.args.clone();

        // `"$*"` joins the arguments with the first character of IFS.
        if quoted && !at {
            let ifs = self.shell.ifs();
            for (i, arg) in args.iter().enumerate() {
                if i > 0 && !ifs.is_empty() {
                    self.push(&ifs[..1], Kind::Quoted);
                }

                self.push(arg, Kind::Quoted);
            }

            return;
        }

        // Otherwise, each argument becomes a separate field.
        let kind = if quoted { Kind::Quoted } else { Kind::Expanded };
        for (i, arg) in args.iter().enumerate() {
            if i > 0 {
                self.new_field(quoted);
            }

            self.push(arg, kind);
        }
    }

    /// Expands a word into a string in the current context.
    fn expand_text(&mut self, word: &Word) -> Result<Vec<u8>, Unwind> {
        let mut expander = Expander::new(self.shell);
        expander.expand_parts(&word.parts, false, Kind::Literal)?;
        Ok(join_fields(expander.fields))
    }

    /// Fails on an unset parameter if `set -u` is enabled.
    fn check_unset(&mut self, name: &str) -> Result<(), Unwind> {
        if self.shell.opts.nounset && name != "@" && name != "*" {
            let message = format!("{}: parameter not set", name);
            return Err(expansion_error(self.shell, &message));
        }

        Ok(())
    }
}

fn expansion_error(shell: &mut Shell, message: &str) -> Unwind {
    io::error(message);
    shell.status = 2;
    Unwind::Error
}

/// Returns true if the parts are just `$@` (inside double quotes).
fn is_lone_at(parts: &[WordPart]) -> bool {
    if parts.len() != 1 {
        return false;
    }

    match &parts[0] {
        WordPart::Param(param) => param.name == "@" && param.op == ParamOp::Plain,
        _ => false,
    }
}

fn remove_pattern<'a>(op: ParamOp, pattern: &[u8], value: &'a [u8]) -> &'a [u8] {
    match op {
        ParamOp::RemoveSmallestSuffix | ParamOp::RemoveLargestSuffix => {
            let longest = op == ParamOp::RemoveLargestSuffix;
            match pattern::match_suffix(pattern, value, longest) {
                Some(start) => &value[..start],
                None => value,
            }
        }
        _ => {
            let longest = op == ParamOp::RemoveLargestPrefix;
            match pattern::match_prefix(pattern, value, longest) {
                Some(len) => &value[len..],
                None => value,
            }
        }
    }
}

/// Counts UTF-8 characters.
fn char_count(text: &[u8]) -> usize {
    let mut count = 0;
    for b in text {
        // Skip continuation bytes.
        if *b & 0xc0 != 0x80 {
            count += 1;
        }
    }

    count
}

fn join_fields(fields: Vec<Field>) -> Vec<u8> {
    let mut text = Vec::new();
    for (i, field) in fields.into_iter().enumerate() {
        if i > 0 {
            text.push(b' ');
        }

        text.extend_from_slice(&field.bytes);
    }

    text
}

fn is_ifs_whitespace(c: u8) -> bool {
    c == b' ' || c == b'\t' || c == b'\n'
}

/// Field splitting (POSIX 2.6.5).
fn split_fields(fields: Vec<Field>, ifs: &[u8]) -> Vec<Field> {
    let mut result = Vec::new();
    for field in fields {
        let n = field.bytes.len();

        // Skip leading IFS whitespace.
        let mut i = 0;
        while i < n && field.is_ws_delim(ifs, i) {
            i += 1;
        }

        // An empty unquoted field is removed.
        if i == n {
            if field.quoted {
                result.push(Field {
                    quoted: true,
                    ..Field::default()
                });
            }

            continue;
        }

        let mut first = true;
        loop {
            // Collect bytes until a delimiter.
            let mut piece = Field {
                quoted: first && field.quoted,
                ..Field::default()
            };

            while i < n && !field.is_delim(ifs, i) {
                piece.bytes.push(field.bytes[i]);
                piece.kinds.push(field.kinds[i]);
                i += 1;
            }

            result.push(piece);
            first = false;
            if i == n {
                break;
            }

            // A delimiter is IFS whitespace around at most one other IFS
            // character.
            while i < n && field.is_ws_delim(ifs, i) {
                i += 1;
            }

            if i < n && field.is_delim(ifs, i) && !field.is_ws_delim(ifs, i) {
                i += 1;
                while i < n && field.is_ws_delim(ifs, i) {
                    i += 1;
                }
            }

            if i == n {
                break;
            }
        }
    }

    result
}

/// Pathname expansion (POSIX 2.6.6).
fn glob_field(shell: &Shell, field: Field, result: &mut Vec<Vec<u8>>) {
    if !shell.opts.noglob {
        let pattern = field.to_pattern();
        if pattern::has_meta(&pattern) {
            let paths = glob::glob(&pattern);
            if !paths.is_empty() {
                result.extend(paths);
                return;
            }
        }
    }

    result.push(field.bytes);
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lexer::Lexer;
    use crate::lexer::Token;

    fn word(text: &str) -> Word {
        let mut lexer = Lexer::from_bytes(text.as_bytes().to_vec());
        let Token::Word(word, _) = lexer.next_token().unwrap() else {
            panic!();
        };

        word
    }

    fn expand(shell: &mut Shell, text: &str) -> Vec<String> {
        let fields = expand_words(shell, &[word(text)]).unwrap();
        let mut strings = Vec::new();
        for field in fields {
            strings.push(String::from_utf8(field).unwrap());
        }

        strings
    }

    #[test]
    fn splitting() {
        let mut shell = Shell::new();
        shell.set_var("x", b" a  b ".to_vec()).unwrap();
        shell.set_var("e", b"".to_vec()).unwrap();
        assert_eq!(expand(&mut shell, "$x"), vec!["a", "b"]);
        assert_eq!(expand(&mut shell, "\"$x\""), vec![" a  b "]);
        assert_eq!(expand(&mut shell, "1${x}2"), vec!["1", "a", "b", "2"]);
        assert_eq!(expand(&mut shell, "$e"), Vec::<String>::new());
        assert_eq!(expand(&mut shell, "\"$e\""), vec![""]);

        shell.set_var("IFS", b":".to_vec()).unwrap();
        shell.set_var("y", b"a::b:".to_vec()).unwrap();
        assert_eq!(expand(&mut shell, "$y"), vec!["a", "", "b"]);
    }

    #[test]
    fn positional() {
        let mut shell = Shell::new();
        shell.args = vec![b"a b".to_vec(), b"c".to_vec()];
        assert_eq!(expand(&mut shell, "\"$@\""), vec!["a b", "c"]);
        assert_eq!(expand(&mut shell, "\"x$@y\""), vec!["xa b", "cy"]);
        assert_eq!(expand(&mut shell, "$@"), vec!["a", "b", "c"]);
        assert_eq!(expand(&mut shell, "\"$*\""), vec!["a b c"]);

        shell.args.clear();
        assert_eq!(expand(&mut shell, "\"$@\""), Vec::<String>::new());
    }

    #[test]
    fn param_ops() {
        let mut shell = Shell::new();
        shell.set_var("f", b"a.tar.gz".to_vec()).unwrap();
        assert_eq!(expand(&mut shell, "${f%.*}"), vec!["a.tar"]);
        assert_eq!(expand(&mut shell, "${f%%.*}"), vec!["a"]);
        assert_eq!(expand(&mut shell, "${f#*.}"), vec!["tar.gz"]);
        assert_eq!(expand(&mut shell, "\"${f%\".gz\"}\""), vec!["a.tar"]);
        assert_eq!(expand(&mut shell, "${#f}"), vec!["8"]);
        assert_eq!(expand(&mut shell, "${u:-a b}"), vec!["a", "b"]);
        assert_eq!(expand(&mut shell, "\"${u:-a b}\""), vec!["a b"]);
        assert_eq!(expand(&mut shell, "${f:+set}"), vec!["set"]);
        assert_eq!(expand(&mut shell, "${n:=new}"), vec!["new"]);
        assert_eq!(shell.get_var("n"), Some(&b"new"[..]));
    }

    #[test]
    fn arith() {
        let mut shell = Shell::new();
        shell.set_var("x", b"3".to_vec()).unwrap();
        assert_eq!(expand(&mut shell, "$((x * 2 + $x))"), vec!["9"]);
    }
}
