//! Word expansions (POSIX 2.6).
//!
//! A word is expanded into fields. Each byte remembers where it came from
//! so that later steps know what to do with it:
//!
//! - field splitting only splits on bytes produced by unquoted expansions,
//! - pathname expansion ignores quoted pattern characters,
//! - quote removal is just taking the bytes.
use std::fmt;
use std::mem;
use std::ops::Range;
use std::str;

use nix::unistd::User;
use nix::unistd::getuid;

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
        delim_len(self, ifs, i) > 0
    }

    /// Returns true if field splitting would split this field.
    fn has_delim(&self, ifs: &[u8]) -> bool {
        for i in 0..self.bytes.len() {
            if self.is_delim(ifs, i) {
                return true;
            }
        }

        false
    }

    /// Returns true if the byte is an IFS whitespace produced by an expansion.
    fn is_ws_delim(&self, ifs: &[u8], i: usize) -> bool {
        self.is_delim(ifs, i) && is_ifs_whitespace(self.bytes[i])
    }

    /// Builds a pattern where quoted characters are escaped by backslashes.
    fn to_pattern(&self) -> Vec<u8> {
        let mut pattern = Vec::new();
        for (i, c) in self.bytes.iter().enumerate() {
            // `:`, `.`, and `=` delimit classes like `[:alpha:]` in brackets.
            let special = matches!(
                c,
                b'*' | b'?' | b'[' | b']' | b'\\' | b'!' | b'^' | b'-' | b':' | b'.' | b'='
            );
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
        let fields = expand_word_fields(shell, word)?;
        result.extend(fields);
    }

    Ok(result)
}

/// Expands the words of a simple command. Arguments that look like variable
/// assignments to a declaration utility (`export x=~`) are expanded in
/// assignment context (POSIX 2.9.1.1).
pub fn expand_command_words(shell: &mut Shell, words: &[Word]) -> Result<Vec<Vec<u8>>, Unwind> {
    let declaration_index = declaration_utility_index(words);
    let mut result = Vec::new();
    for (i, word) in words.iter().enumerate() {
        let assignment_context = match declaration_index {
            Some(index) if i > index => word.assignment(),
            _ => None,
        };

        if let Some((name, value_word)) = assignment_context {
            let value = expand_assignment(shell, &value_word)?;
            let mut arg = name.into_bytes();
            arg.push(b'=');
            arg.extend_from_slice(&value);
            result.push(arg);
            continue;
        }

        let fields = expand_word_fields(shell, word)?;
        result.extend(fields);
    }

    Ok(result)
}

/// Returns the index of the word that is a declaration utility, including
/// through `command`.
fn declaration_utility_index(words: &[Word]) -> Option<usize> {
    let mut index = 0;
    loop {
        let word = words.get(index)?;
        let name = word.literal()?;
        if matches!(name, b"export" | b"readonly" | b"local") {
            return Some(index);
        }

        if name != b"command" {
            return None;
        }

        // Skip the options of `command` to find the wrapped command name.
        index += 1;
        loop {
            let word = words.get(index)?;
            let literal = word.literal()?;
            if literal == b"--" {
                index += 1;
                break;
            }

            if literal.len() > 1 && literal[0] == b'-' {
                // `-v` and `-V` do not run the wrapped command.
                for c in &literal[1..] {
                    if *c == b'v' || *c == b'V' {
                        return None;
                    }
                }

                index += 1;
                continue;
            }

            break;
        }
    }
}

fn expand_word_fields(shell: &mut Shell, word: &Word) -> Result<Vec<Vec<u8>>, Unwind> {
    let mut result = Vec::new();
    let fields = expand_fields(shell, word)?;
    let ifs = shell.ifs();
    for field in split_fields(fields, ifs) {
        glob_field(shell, field, &mut result);
    }

    Ok(result)
}

/// Expands a word into a single string without field splitting and
/// pathname expansion (assignments, redirection targets, `case` words).
pub fn expand_word(shell: &mut Shell, word: &Word) -> Result<Vec<u8>, Unwind> {
    let mut expander = Expander::new(shell);
    expander.no_split = true;
    expander.expand_word_parts(&word.parts, false, Kind::Literal, false)?;
    Ok(join_fields(expander.fields))
}

/// Expands a word in a quoted context (here-document bodies).
pub fn expand_quoted(shell: &mut Shell, word: &Word) -> Result<Vec<u8>, Unwind> {
    let mut expander = Expander::new(shell);
    expander.expand_parts(&word.parts, true, Kind::Quoted)?;
    Ok(join_fields(expander.fields))
}

/// Expands a word into a pattern where quoted characters are escaped.
pub fn expand_pattern(shell: &mut Shell, word: &Word) -> Result<Vec<u8>, Unwind> {
    // A tilde prefix is expanded too (e.g. `case $dir in ~/*)`).
    let mut expander = Expander::new(shell);
    expander.expand_word_parts(&word.parts, false, Kind::Literal, false)?;

    let mut pattern = Vec::new();
    for field in &expander.fields {
        pattern.extend_from_slice(&field.to_pattern());
    }

    Ok(pattern)
}

fn expand_fields(shell: &mut Shell, word: &Word) -> Result<Vec<Field>, Unwind> {
    let mut expander = Expander::new(shell);
    expander.expand_word_parts(&word.parts, false, Kind::Literal, false)?;
    Ok(expander.fields)
}

/// Expands the value of an assignment: like `expand_word`, but a tilde
/// after `:` is also expanded (e.g. `PATH=~/bin:~/sbin`).
pub fn expand_assignment(shell: &mut Shell, word: &Word) -> Result<Vec<u8>, Unwind> {
    let mut expander = Expander::new(shell);
    expander.no_split = true;
    expander.expand_word_parts(&word.parts, false, Kind::Literal, true)?;
    Ok(join_fields(expander.fields))
}

/// Expands the tilde prefix (`~` or `~user`) at the beginning of `text`.
/// Returns the home directory and the length of the prefix.
fn expand_tilde(
    shell: &Shell,
    text: &[u8],
    assignment: bool,
    more_parts: bool,
) -> Option<(Vec<u8>, usize)> {
    // The prefix ends at `/` (or `:` in assignments).
    let mut end = text.len();
    for (i, c) in text.iter().enumerate() {
        if *c == b'/' || (assignment && *c == b':') {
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

    Some((home, end))
}

fn home_of_user(name: Option<&[u8]>) -> Option<Vec<u8>> {
    use std::os::unix::ffi::OsStringExt;

    let user = match name {
        Some(name) => {
            let name = str::from_utf8(name).ok()?;
            User::from_name(name).ok()??
        }
        None => User::from_uid(getuid()).ok()??,
    };

    Some(user.dir.into_os_string().into_vec())
}

struct Expander<'a> {
    shell: &'a mut Shell,
    fields: Vec<Field>,
    /// Field splitting is not performed (e.g. assignments): `$*` joins the
    /// arguments with the first character of IFS like `"$*"`.
    no_split: bool,
}

impl<'a> Expander<'a> {
    fn new(shell: &'a mut Shell) -> Expander<'a> {
        Expander {
            shell,
            fields: vec![Field::default()],
            no_split: false,
        }
    }

    fn push(&mut self, bytes: &[u8], kind: Kind) {
        push_bytes(&mut self.fields, bytes, kind);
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

    /// Expands the parts of a whole word, including tilde prefixes at the
    /// beginning (and after `:` in assignments) unless `quoted`.
    fn expand_word_parts(
        &mut self,
        parts: &[WordPart],
        quoted: bool,
        literal_kind: Kind,
        assignment: bool,
    ) -> Result<(), Unwind> {
        if quoted {
            return self.expand_parts(parts, true, literal_kind);
        }

        for (i, part) in parts.iter().enumerate() {
            let WordPart::Literal(text) = part else {
                self.expand_part(part, false, literal_kind)?;
                continue;
            };

            self.push_tilde_literal(text, i == 0, assignment, i + 1 < parts.len(), literal_kind);
        }

        Ok(())
    }

    /// Pushes unquoted literal text, expanding tilde prefixes in it.
    fn push_tilde_literal(
        &mut self,
        text: &[u8],
        at_start: bool,
        assignment: bool,
        more_parts: bool,
        kind: Kind,
    ) {
        let mut start = 0;
        let mut i = 0;
        while i < text.len() {
            // A tilde prefix starts the word or follows `:` in assignments.
            let at_prefix = if i == 0 {
                at_start
            } else {
                assignment && text[i - 1] == b':'
            };

            if at_prefix
                && text[i] == b'~'
                && let Some((home, len)) =
                    expand_tilde(self.shell, &text[i..], assignment, more_parts)
            {
                self.push(&text[start..i], kind);
                self.push(&home, Kind::Quoted);
                i += len;
                start = i;
                continue;
            }

            i += 1;
        }

        self.push(&text[start..], kind);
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
                let value = self.eval_arith(expr)?;
                self.push(value.to_string().as_bytes(), kind);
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
                Some(value) => push_bytes(&mut self.fields, &value, kind),
                None => self.check_unset(name)?,
            },
            ParamOp::Length => {
                // `${#@}` and `${#*}` are the number of arguments like `$#`.
                if is_at {
                    drop(value);
                    let len = self.shell.args.len().to_string();
                    push_bytes(&mut self.fields, len.as_bytes(), kind);
                    return Ok(());
                }

                match value {
                    Some(value) => {
                        let len = char_count(&value).to_string();
                        push_bytes(&mut self.fields, len.as_bytes(), kind);
                    }
                    None => {
                        self.check_unset(name)?;
                        push_bytes(&mut self.fields, b"0", kind);
                    }
                }
            }
            ParamOp::Default => {
                if is_at {
                    drop(value);
                    if is_set {
                        self.expand_at(name == "@", quoted);
                    } else {
                        self.expand_word_parts(&param.word.parts, quoted, Kind::Expanded, false)?;
                    }
                } else if is_set {
                    let value = value.unwrap();
                    push_bytes(&mut self.fields, &value, kind);
                } else {
                    drop(value);
                    self.expand_word_parts(&param.word.parts, quoted, Kind::Expanded, false)?;
                }
            }
            ParamOp::Alternative => {
                drop(value);
                if is_set {
                    self.expand_word_parts(&param.word.parts, quoted, Kind::Expanded, false)?;
                }
            }
            ParamOp::Assign => {
                if is_set {
                    let value = value.unwrap();
                    push_bytes(&mut self.fields, &value, kind);
                    return Ok(());
                }

                drop(value);
                let new_value = self.expand_text(&param.word)?;
                if !is_name(name.as_bytes()) {
                    return Err(expansion_error(
                        self.shell,
                        format_args!(
                            "{}: cannot assign to a positional or special parameter",
                            name
                        ),
                    ));
                }

                if let Err(err) = self.shell.set_var(name, new_value.clone()) {
                    return Err(expansion_error(self.shell, err));
                }

                self.push(&new_value, kind);
            }
            ParamOp::Error => {
                if is_set && is_at {
                    drop(value);
                    self.expand_at(name == "@", quoted);
                    return Ok(());
                }

                if is_set {
                    let value = value.unwrap();
                    push_bytes(&mut self.fields, &value, kind);
                    return Ok(());
                }

                drop(value);
                let mut message = self.expand_text(&param.word)?;
                if message.is_empty() && param.colon {
                    message = b"variable is empty or not set".to_vec();
                } else if message.is_empty() {
                    message = b"variable is not set".to_vec();
                }

                return Err(expansion_error(
                    self.shell,
                    format_args!("{}: {}", name, io::Utf8Lossy(&message)),
                ));
            }
            ParamOp::RemoveSmallestSuffix
            | ParamOp::RemoveLargestSuffix
            | ParamOp::RemoveSmallestPrefix
            | ParamOp::RemoveLargestPrefix
            | ParamOp::Replace
            | ParamOp::ReplaceAll
            | ParamOp::ReplacePrefix
            | ParamOp::ReplaceSuffix => {
                let value = match value {
                    Some(value) => value.into_owned(),
                    None => {
                        self.check_unset(name)?;
                        Vec::new()
                    }
                };

                // Removal is a replacement with nothing.
                let pattern = expand_pattern(self.shell, &param.word)?;
                let mut replacement = Vec::new();
                if let Some(word) = &param.second {
                    replacement = self.expand_text(word)?;
                }

                // `${@#pattern}` applies to each argument.
                if is_at {
                    let mut args = Vec::new();
                    for arg in &self.shell.args {
                        args.push(replace_pattern(param.op, &pattern, &replacement, arg));
                    }

                    self.expand_list(&args, name == "@", quoted);
                    return Ok(());
                }

                let result = replace_pattern(param.op, &pattern, &replacement, &value);
                self.push(&result, kind);
            }
            ParamOp::Substring => {
                // Copy the value: evaluating the offsets needs the shell.
                let value = match value {
                    Some(value) => Some(value.into_owned()),
                    None => None,
                };

                return self.expand_substring(param, value, quoted);
            }
        }

        Ok(())
    }

    /// `${x:offset:length}`. `${@:offset:length}` slices the positional
    /// parameters, where 0 is `$0`.
    fn expand_substring(
        &mut self,
        param: &Param,
        value: Option<Vec<u8>>,
        quoted: bool,
    ) -> Result<(), Unwind> {
        let offset = self.eval_arith(&param.word)?;
        let mut length = None;
        if let Some(word) = &param.second {
            length = Some(self.eval_arith(word)?);
        }

        let name = param.name.as_str();
        if name == "@" || name == "*" {
            let mut all = vec![self.shell.arg0.clone()];
            all.extend_from_slice(&self.shell.args);
            let Some(range) = slice_range(all.len(), offset, length) else {
                return Err(expansion_error(self.shell, "substring expression < 0"));
            };

            self.expand_list(&all[range], name == "@", quoted);
            return Ok(());
        }

        let value = match value {
            Some(value) => value,
            None => {
                self.check_unset(name)?;
                Vec::new()
            }
        };

        // Offsets count characters, not bytes.
        let mut starts = char_starts(&value);
        let Some(range) = slice_range(starts.len(), offset, length) else {
            return Err(expansion_error(self.shell, "substring expression < 0"));
        };

        starts.push(value.len());
        let kind = if quoted { Kind::Quoted } else { Kind::Expanded };
        self.push(&value[starts[range.start]..starts[range.end]], kind);
        Ok(())
    }

    /// Evaluates the expression of `$((...))` or `${x:offset}`.
    fn eval_arith(&mut self, expr: &Word) -> Result<i64, Unwind> {
        let mut expander = Expander::new(self.shell);
        expander.expand_parts(&expr.parts, true, Kind::Quoted)?;
        let text = join_fields(expander.fields);
        match arith::eval(self.shell, &text) {
            Ok(value) => Ok(value),
            Err(err) => Err(expansion_error(self.shell, err)),
        }
    }

    /// `$@`, `$*`, `"$@"`, and `"$*"`.
    fn expand_at(&mut self, at: bool, quoted: bool) {
        // Take the arguments out while expanding them, instead of copying.
        let args = mem::take(&mut self.shell.args);
        self.expand_list(&args, at, quoted);
        self.shell.args = args;
    }

    /// Expands the arguments (possibly modified like `${@#pattern}`) as
    /// `$@` or `$*`.
    fn expand_list(&mut self, args: &[Vec<u8>], at: bool, quoted: bool) {
        // `"$*"` joins the arguments with the first character of IFS.
        if !at && (quoted || self.no_split) {
            let kind = if quoted { Kind::Quoted } else { Kind::Expanded };
            let ifs = self.shell.ifs();
            for (i, arg) in args.iter().enumerate() {
                if i > 0 && !ifs.is_empty() {
                    push_bytes(&mut self.fields, &ifs[..pattern::char_len(ifs)], kind);
                }

                push_bytes(&mut self.fields, arg, kind);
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
        expander.expand_word_parts(&word.parts, false, Kind::Literal, false)?;
        Ok(join_fields(expander.fields))
    }

    /// Fails on an unset parameter if `set -u` is enabled.
    fn check_unset(&mut self, name: &str) -> Result<(), Unwind> {
        if self.shell.opts.nounset && name != "@" && name != "*" {
            return Err(expansion_error(
                self.shell,
                format_args!("{}: variable is not set", name),
            ));
        }

        Ok(())
    }
}

fn expansion_error(shell: &mut Shell, message: impl fmt::Display) -> Unwind {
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

/// Replaces the pattern in `value` for `${x#pattern}`, `${x/pattern/rep}`,
/// and so on. The removal operators replace with nothing.
fn replace_pattern(op: ParamOp, pattern: &[u8], replacement: &[u8], value: &[u8]) -> Vec<u8> {
    // The part of `value` that matches, if any.
    let found = match op {
        ParamOp::RemoveSmallestPrefix | ParamOp::RemoveLargestPrefix | ParamOp::ReplacePrefix => {
            let longest = op != ParamOp::RemoveSmallestPrefix;
            match pattern::match_prefix(pattern, value, longest) {
                Some(len) => Some(0..len),
                None => None,
            }
        }
        ParamOp::RemoveSmallestSuffix | ParamOp::RemoveLargestSuffix | ParamOp::ReplaceSuffix => {
            let longest = op != ParamOp::RemoveSmallestSuffix;
            match pattern::match_suffix(pattern, value, longest) {
                Some(start) => Some(start..value.len()),
                None => None,
            }
        }
        _ => return replace_anywhere(pattern, replacement, value, op == ParamOp::ReplaceAll),
    };

    let Some(found) = found else {
        return value.to_vec();
    };

    let mut result = value[..found.start].to_vec();
    result.extend_from_slice(replacement);
    result.extend_from_slice(&value[found.end..]);
    result
}

/// `${x/pattern/rep}` and `${x//pattern/rep}`: replaces the longest match
/// at the first position where it matches, or at every such position.
fn replace_anywhere(pattern: &[u8], replacement: &[u8], value: &[u8], all: bool) -> Vec<u8> {
    // An empty pattern matches nothing, as in Bash.
    if pattern.is_empty() {
        return value.to_vec();
    }

    let mut result = Vec::new();
    let mut pos = 0;
    while pos < value.len() {
        // An empty match doesn't count, or it would match everywhere.
        let len = match pattern::match_prefix(pattern, &value[pos..], true) {
            Some(len) if len > 0 => len,
            _ => {
                let char_len = pattern::char_len(&value[pos..]);
                result.extend_from_slice(&value[pos..pos + char_len]);
                pos += char_len;
                continue;
            }
        };

        result.extend_from_slice(replacement);
        pos += len;
        if !all {
            break;
        }
    }

    result.extend_from_slice(&value[pos..]);
    result
}

/// Returns the range of `${x:offset:length}` in `count` items. A negative
/// offset counts from the end, and a negative length is where it ends from
/// the end. Returns None if the end is before the start.
fn slice_range(count: usize, offset: i64, length: Option<i64>) -> Option<Range<usize>> {
    let count = count as i64;
    let mut start = offset;
    if start < 0 {
        start += count;
    }

    // Out of range: nothing.
    if start < 0 || start > count {
        return Some(0..0);
    }

    let end = match length {
        None => count,
        Some(length) if length < 0 => count + length,
        Some(length) => start.saturating_add(length).min(count),
    };

    if end < start {
        return None;
    }

    Some(start as usize..end as usize)
}

/// Returns the byte offsets where UTF-8 characters start.
fn char_starts(text: &[u8]) -> Vec<usize> {
    let mut starts = Vec::new();
    for (i, b) in text.iter().enumerate() {
        // Skip continuation bytes.
        if *b & 0xc0 != 0x80 {
            starts.push(i);
        }
    }

    starts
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

fn join_fields(mut fields: Vec<Field>) -> Vec<u8> {
    // Usually there's only one field: take its bytes.
    if fields.len() == 1 {
        return fields.swap_remove(0).bytes;
    }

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

/// Returns the length of the IFS character at `i` produced by an
/// expansion, or 0 if it's not a delimiter.
fn delim_len(field: &Field, ifs: &[u8], i: usize) -> usize {
    if field.kinds[i] != Kind::Expanded {
        return 0;
    }

    // Fast path for ASCII.
    let c = field.bytes[i];
    if c < 0x80 {
        return if ifs.contains(&c) { 1 } else { 0 };
    }

    // A multibyte character must match a whole IFS character.
    let len = pattern::char_len(&field.bytes[i..]);
    let ch = &field.bytes[i..i + len];
    let mut j = 0;
    while j < ifs.len() {
        let ifs_len = pattern::char_len(&ifs[j..]);
        if &ifs[j..j + ifs_len] == ch {
            return len;
        }

        j += ifs_len;
    }

    0
}

/// Field splitting (POSIX 2.6.5).
/// Appends bytes to the last field.
fn push_bytes(fields: &mut Vec<Field>, bytes: &[u8], kind: Kind) {
    let field = fields.last_mut().unwrap();
    for b in bytes {
        field.bytes.push(*b);
        field.kinds.push(kind);
    }
}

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

        // A field without delimiters is kept as is.
        if i == 0 && !field.has_delim(ifs) {
            result.push(field);
            continue;
        }

        let mut first = true;
        loop {
            // Collect bytes until a delimiter.
            let mut piece = Field {
                quoted: first && field.quoted,
                ..Field::default()
            };

            while i < n && delim_len(&field, ifs, i) == 0 {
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

            if i < n && delim_len(&field, ifs, i) > 0 && !field.is_ws_delim(ifs, i) {
                i += delim_len(&field, ifs, i);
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
    // Build a pattern only if there's a byte which could be special.
    let bytes = &field.bytes;
    let may_glob = bytes.contains(&b'*') || bytes.contains(&b'?') || bytes.contains(&b'[');
    if may_glob && !shell.opts.noglob {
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
