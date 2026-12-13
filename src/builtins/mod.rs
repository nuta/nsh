//! Builtin commands.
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
pub mod printf;
pub mod read;
pub mod set;
pub mod test;
pub mod times;
pub mod trap;
pub mod umask;
pub mod vars;
pub mod wait;

/// A builtin takes the arguments (including the command name) and returns
/// the exit status.
pub type Builtin = fn(&mut Shell, &[Vec<u8>]) -> Result<i32, Unwind>;

/// Special builtins (POSIX 2.15): errors in them exit the shell, and
/// assignments before them persist.
pub fn find_special(name: &str) -> Option<Builtin> {
    let builtin: Builtin = match name {
        ":" => colon,
        "." => eval::dot,
        "break" => control::do_break,
        "continue" => control::do_continue,
        "eval" => eval::eval,
        "exec" => eval::exec,
        "exit" => control::exit,
        "export" => vars::export,
        "readonly" => vars::readonly,
        "return" => control::do_return,
        "set" => set::set,
        "shift" => set::shift,
        "times" => times::times,
        "trap" => trap::trap,
        "unset" => vars::unset,
        _ => return None,
    };

    Some(builtin)
}

/// Regular builtins.
pub fn find_regular(name: &str) -> Option<Builtin> {
    let builtin: Builtin = match name {
        "[" | "test" => test::test,
        "alias" => alias::alias,
        "cd" => cd::cd,
        "command" => command::command,
        "echo" => echo::echo,
        "false" => false_,
        "getopts" => getopts::getopts,
        "hash" => command::hash,
        "jobs" => wait::jobs,
        "kill" => trap::kill,
        "local" => vars::local,
        "printf" => printf::printf,
        "pwd" => cd::pwd,
        "read" => read::read,
        "true" => colon,
        "type" => command::type_,
        "umask" => umask::umask,
        "unalias" => alias::unalias,
        "wait" => wait::wait,
        _ => return None,
    };

    Some(builtin)
}

fn colon(_shell: &mut Shell, _argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    Ok(0)
}

fn false_(_shell: &mut Shell, _argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    Ok(1)
}

/// Writes to stdout. Returns false on an error.
pub fn out(bytes: &[u8]) -> bool {
    io::write_all(1, bytes)
}

/// Writes the parts and a newline to stdout. Returns false on an error.
pub fn out_line(parts: &[&[u8]]) -> bool {
    let mut line = Vec::new();
    for part in parts {
        line.extend_from_slice(part);
    }

    line.push(b'\n');
    out(&line)
}

/// Prints `nsh: <name>: <message>`.
pub fn error(name: &[u8], message: &str) {
    io::error(&format!("{}: {}", String::from_utf8_lossy(name), message));
}

/// Reports an error in a special builtin. Unlike other builtins, it aborts
/// the current command and exits a non-interactive shell (POSIX 2.8.1).
pub fn special_builtin_error(shell: &mut Shell, name: &[u8], message: &str) -> Result<i32, Unwind> {
    error(name, message);
    shell.status = 2;
    Err(Unwind::Error)
}

/// Reports an invalid option and returns the exit status for it.
pub fn invalid_option(name: &[u8], opt: Opt) -> i32 {
    error(name, &format!("{}: invalid option", opt));
    2
}

pub fn lossy(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).into_owned()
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
    lossy(text).parse::<usize>().ok()
}
