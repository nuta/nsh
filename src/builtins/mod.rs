//! Builtin commands.
use std::fmt;
use std::str;

use crate::args::Opt;
use crate::io;
use crate::shell::Shell;
use crate::shell::Unwind;

pub mod alias;
pub mod cd;
pub mod command;
pub mod control;
pub mod echo;
pub mod eval;
pub mod getopts;
pub mod jobs;
pub mod printf;
pub mod read;
pub mod set;
pub mod test;
pub mod times;
pub mod trap;
pub mod ulimit;
pub mod umask;
pub mod vars;
pub mod wait;

/// A builtin takes the arguments (including the command name) and returns
/// the exit status.
pub type Builtin = fn(&mut Shell, &[Vec<u8>]) -> Result<i32, Unwind>;

/// Special builtins (POSIX 2.15): errors in them exit the shell, and
/// assignments before them persist.
const SPECIAL: &[(&str, Builtin)] = &[
    (":", colon),
    (".", eval::dot),
    ("break", control::do_break),
    ("continue", control::do_continue),
    ("eval", eval::eval),
    ("exec", eval::exec),
    ("exit", control::exit),
    ("export", vars::export),
    ("readonly", vars::readonly),
    ("return", control::do_return),
    ("set", set::set),
    // Not special in POSIX, but it behaves exactly like `.`, as in Bash.
    ("source", eval::dot),
    ("shift", set::shift),
    ("times", times::times),
    ("trap", trap::trap),
    ("unset", vars::unset),
];

pub fn find_special(name: &str) -> Option<Builtin> {
    find(SPECIAL, name)
}

/// Regular builtins.
const REGULAR: &[(&str, Builtin)] = &[
    ("[", test::test),
    ("test", test::test),
    ("alias", alias::alias),
    ("bg", jobs::bg),
    ("cd", cd::cd),
    ("command", command::command),
    ("echo", echo::echo),
    ("false", false_),
    ("fg", jobs::fg),
    ("getopts", getopts::getopts),
    ("hash", command::hash),
    ("jobs", jobs::jobs),
    ("kill", trap::kill),
    ("local", vars::local),
    ("printf", printf::printf),
    ("pwd", cd::pwd),
    ("read", read::read),
    ("true", colon),
    ("type", command::type_),
    ("ulimit", ulimit::ulimit),
    ("umask", umask::umask),
    ("unalias", alias::unalias),
    ("wait", wait::wait),
];

pub fn find_regular(name: &str) -> Option<Builtin> {
    find(REGULAR, name)
}

fn find(table: &[(&str, Builtin)], name: &str) -> Option<Builtin> {
    for (builtin_name, builtin) in table {
        if *builtin_name == name {
            return Some(*builtin);
        }
    }

    None
}

/// Returns the names of all builtins, for completion.
pub fn names() -> Vec<String> {
    let mut names = Vec::new();
    for table in [SPECIAL, REGULAR] {
        for (name, _) in table {
            names.push(name.to_string());
        }
    }

    names
}

fn colon(_shell: &mut Shell, _argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    Ok(0)
}

fn false_(_shell: &mut Shell, _argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    Ok(1)
}

/// A stdout write failed. The error has already been reported to stderr.
#[derive(Debug, Clone, Copy)]
pub struct WriteError;

impl fmt::Display for WriteError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "write error")
    }
}

impl std::error::Error for WriteError {}

/// Writes bytes to stdout. On failure, reports the error and returns `Err`.
pub fn write_stdout(bytes: &[u8]) -> Result<(), WriteError> {
    if io::write_all(1, bytes) {
        return Ok(());
    }

    // Report the error (e.g. stdout is closed).
    io::error(format_args!("write error: {}", io::strerror_last()));
    Err(WriteError)
}

/// Writes the parts and a newline to stdout.
pub fn write_stdout_line(parts: &[&[u8]]) -> Result<(), WriteError> {
    let mut line = Vec::new();
    for part in parts {
        line.extend_from_slice(part);
    }

    line.push(b'\n');
    write_stdout(&line)
}

/// Prints `nsh: <name>: <message>`.
pub fn error(name: &str, message: impl fmt::Display) {
    io::error(format_args!("{}: {}", name, message));
}

/// Reports an error in a special builtin. Unlike other builtins, it aborts
/// the current command and exits a non-interactive shell (POSIX 2.8.1).
pub fn special_builtin_error(
    shell: &mut Shell,
    name: &str,
    message: impl fmt::Display,
) -> Result<i32, Unwind> {
    error(name, message);
    shell.status = 2;
    Err(Unwind::Error)
}

/// Prints `nsh: <name>: <message>` with a byte-string name.
pub fn error_bytes(name: &[u8], message: impl fmt::Display) {
    io::error(format_args!("{}: {}", io::Utf8Lossy(name), message));
}

/// Reports an invalid option and returns the exit status for it.
pub fn invalid_option(name: &str, opt: Opt) -> i32 {
    error(name, format_args!("{}: invalid option", opt));
    2
}

/// Quotes a string with single quotes so that it can be read back.
pub fn quote(text: &[u8]) -> Vec<u8> {
    let mut quoted = vec![b'\''];
    for c in text {
        if *c == b'\'' {
            quoted.extend_from_slice(b"'\\''");
        } else {
            quoted.push(*c);
        }
    }

    quoted.push(b'\'');
    quoted
}

/// Quotes a string only if it contains special characters.
pub fn quote_if_needed(text: &[u8]) -> Vec<u8> {
    let mut plain = !text.is_empty();
    for c in text {
        if !(c.is_ascii_alphanumeric() || b"_-+./:=@%,".contains(c)) {
            plain = false;
            break;
        }
    }

    if plain {
        return text.to_vec();
    }

    quote(text)
}

/// Parses a non-negative decimal number argument.
pub fn parse_count(text: &[u8]) -> Option<usize> {
    let text = str::from_utf8(text).ok()?;
    text.parse::<usize>().ok()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn names_include_every_builtin() {
        let names = names();
        for name in ["export", "[", "test", "bg", "fg", "ulimit"] {
            assert!(names.contains(&name.to_string()), "{} is missing", name);
        }
    }
}
