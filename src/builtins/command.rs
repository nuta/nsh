//! `command`, `type`, and `hash`.
use super::error;
use super::find_regular;
use super::find_special;
use super::invalid_option;
use super::lossy;
use super::out_line;
use super::quote;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::shell::Shell;
use crate::shell::Unwind;

const KEYWORDS: &[&str] = &[
    "!", "{", "}", "case", "do", "done", "elif", "else", "esac", "fi", "for", "if", "in", "then",
    "until", "while",
];

/// Describes what a command name refers to, as in `type`. If `verbose` is
/// false, prints in the `command -v` format. Returns false if not found.
fn describe(shell: &Shell, name: &[u8], verbose: bool, functions: bool) -> bool {
    let name_str = lossy(name);

    // Aliases.
    if let Some(value) = shell.aliases.get(&name_str) {
        if verbose {
            out_line(&[name, b" is an alias for ", value]);
        } else {
            out_line(&[b"alias ", name, b"=", &quote(value)]);
        }

        return true;
    }

    // Keywords, functions, and builtins.
    let kind = if KEYWORDS.contains(&name_str.as_str()) {
        Some("a shell keyword")
    } else if functions && shell.functions.contains_key(&name_str) {
        Some("a function")
    } else if find_special(&name_str).is_some() {
        Some("a special shell builtin")
    } else if find_regular(&name_str).is_some() {
        Some("a shell builtin")
    } else {
        None
    };

    if let Some(kind) = kind {
        if verbose {
            out_line(&[name, b" is ", kind.as_bytes()]);
        } else {
            out_line(&[name]);
        }

        return true;
    }

    // An external command.
    let path = if name.contains(&b'/') {
        if !crate::process::is_executable_file(name) {
            return false;
        }

        name.to_vec()
    } else {
        match shell.find_in_path(name) {
            Some(path) => path,
            None => return false,
        }
    };

    if verbose {
        out_line(&[name, b" is ", &path]);
    } else {
        out_line(&[&path]);
    }

    true
}

pub fn command(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // Options.
    let mut verbose = None;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'v') => verbose = Some(false),
            Opt::Minus(b'V') => verbose = Some(true),
            Opt::Minus(b'p') => {}
            _ => return Ok(invalid_option(b"command", opt)),
        }
    }

    let operands = parser.operands();
    if operands.is_empty() {
        return Ok(0);
    }

    // `command -v name` and `command -V name`.
    if let Some(verbose) = verbose {
        let mut status = 0;
        for name in operands {
            if !describe(shell, name, verbose, true) {
                if verbose {
                    error(name, "not found");
                }

                status = 1;
            }
        }

        return Ok(status);
    }

    // Run the command, skipping functions.
    shell.run_argv(operands, &[], &[], true, false)?;
    Ok(shell.status)
}

pub fn type_(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut status = 0;
    for name in &argv[1..] {
        if !describe(shell, name, true, true) {
            error(name, "not found");
            status = 1;
        }
    }

    Ok(status)
}

/// We don't cache command paths, so `hash` only checks that commands exist.
pub fn hash(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut status = 0;
    for name in &argv[1..] {
        if name == b"-r" {
            continue;
        }

        let found = find_special(&lossy(name)).is_some()
            || find_regular(&lossy(name)).is_some()
            || shell.find_in_path(name).is_some();
        if !found {
            error(b"hash", &format!("{}: not found", lossy(name)));
            status = 1;
        }
    }

    Ok(status)
}
