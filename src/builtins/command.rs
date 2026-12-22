//! `command`, `type`, and `hash`.
use std::str;

use super::error;
use super::error_bytes;
use super::find_regular;
use super::find_special;
use super::invalid_option;
use super::quote;
use super::write_stdout_line;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io::Utf8Lossy;
use crate::shell::DEFAULT_PATH;
use crate::shell::Shell;
use crate::shell::Unwind;

const KEYWORDS: &[&str] = &[
    "!", "{", "}", "case", "do", "done", "elif", "else", "esac", "fi", "for", "if", "in", "then",
    "until", "while",
];

/// Describes what a command name refers to, as in `type`. If `verbose` is
/// false, prints in the `command -v` format. Returns false if not found.
fn describe(shell: &Shell, name: &[u8], verbose: bool) -> bool {
    // Aliases, keywords, functions, and builtins have UTF-8 names.
    if let Ok(name_str) = str::from_utf8(name) {
        // Aliases.
        if let Some(value) = shell.aliases.get(name_str) {
            if verbose {
                let _ = write_stdout_line(&[name, b" is an alias for ", value]);
            } else {
                let _ = write_stdout_line(&[b"alias ", name, b"=", &quote(value)]);
            }

            return true;
        }

        // Keywords, functions, and builtins.
        let kind = if KEYWORDS.contains(&name_str) {
            Some("a shell keyword")
        } else if shell.functions.contains_key(name_str) {
            Some("a function")
        } else if find_special(name_str).is_some() {
            Some("a special shell builtin")
        } else if find_regular(name_str).is_some() {
            Some("a shell builtin")
        } else {
            None
        };

        if let Some(kind) = kind {
            if verbose {
                let _ = write_stdout_line(&[name, b" is ", kind.as_bytes()]);
            } else {
                let _ = write_stdout_line(&[name]);
            }

            return true;
        }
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
        let _ = write_stdout_line(&[name, b" is ", &path]);
    } else {
        let _ = write_stdout_line(&[&path]);
    }

    true
}

/// Returns true if it's `exec` without a command to run, possibly through
/// `command`, whose redirections stay in effect.
pub fn is_bare_exec(argv: &[Vec<u8>]) -> bool {
    let mut args = argv;
    while !args.is_empty() && args[0] == b"command" {
        let mut parser = ArgParser::new(args);
        while let Some(opt) = parser.next() {
            // `-v` and `-V` do not run the command.
            if opt != Opt::Minus(b'p') {
                return false;
            }
        }

        args = parser.operands();
    }

    match args {
        [name] => name == b"exec",
        [name, dashes] => name == b"exec" && dashes == b"--",
        _ => false,
    }
}

pub fn command(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // Options.
    let mut verbose = None;
    let mut default_path = false;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'v') => verbose = Some(false),
            Opt::Minus(b'V') => verbose = Some(true),
            Opt::Minus(b'p') => default_path = true,
            _ => return Ok(invalid_option("command", opt)),
        }
    }

    let operands = parser.operands();
    if operands.is_empty() {
        return Ok(0);
    }

    // `-p` searches using the default PATH without changing the shell's
    // PATH variable or the environment of the command.
    let saved_override = shell.path_override.take();
    if default_path {
        shell.path_override = Some(DEFAULT_PATH.to_vec());
    }

    let result = if let Some(verbose) = verbose {
        let mut status = 0;
        for name in operands {
            if !describe(shell, name, verbose) {
                if verbose {
                    error_bytes(name, "command not found");
                }

                status = 1;
            }
        }

        Ok(status)
    } else {
        // Run the command, skipping functions.
        let result = shell.run_argv(operands, &[], &[], true, false);
        match result {
            Ok(()) => Ok(shell.status),
            Err(unwind) => Err(unwind),
        }
    };

    shell.path_override = saved_override;

    result
}

pub fn type_(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut status = 0;
    for name in &argv[1..] {
        if !describe(shell, name, true) {
            error_bytes(name, "command not found");
            status = 1;
        }
    }

    Ok(status)
}

/// `hash [utility...]` remembers and reports utility locations.
pub fn hash(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut parser = ArgParser::new(argv);
    let mut reset = false;
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'r') => reset = true,
            _ => return Ok(invalid_option("hash", opt)),
        }
    }

    shell.forget_stale_utilities();
    if reset {
        shell.hashed.clear();
    }

    let operands = parser.operands();
    if operands.is_empty() {
        if !reset {
            for path in shell.hashed.values() {
                let _ = write_stdout_line(&[path]);
            }
        }

        return Ok(0);
    }

    let mut status = 0;
    for name in operands {
        let Ok(name_str) = str::from_utf8(name) else {
            error(
                "hash",
                format_args!("{}: command not found", Utf8Lossy(name)),
            );
            status = 1;
            continue;
        };

        // Built-ins and functions are not reported by hash.
        if find_special(name_str).is_some()
            || find_regular(name_str).is_some()
            || shell.functions.contains_key(name_str)
        {
            continue;
        }

        match shell.find_in_path(name) {
            Some(path) => {
                shell.hashed.insert(name_str.to_string(), path);
            }
            None => {
                shell.hashed.remove(name_str);
                error(
                    "hash",
                    format_args!("{}: command not found", Utf8Lossy(name)),
                );
                status = 1;
            }
        }
    }

    Ok(status)
}

impl Shell {
    /// Clears the paths remembered for `hash` if PATH has changed.
    fn forget_stale_utilities(&mut self) {
        let current_path = match self.get_var("PATH") {
            Some(path) => path.to_vec(),
            None => DEFAULT_PATH.to_vec(),
        };

        if self.hashed_path.as_deref() != Some(current_path.as_slice()) {
            self.hashed.clear();
            self.hashed_path = Some(current_path);
        }
    }

    /// Remembers the path of a utility about to run, to be listed by `hash`.
    pub fn remember_utility(&mut self, name: &[u8], assigns: &[(String, Vec<u8>)]) {
        // It isn't searched for in the shell's PATH (`command -p`).
        if name.contains(&b'/') || self.path_override.is_some() {
            return;
        }

        // Neither with `PATH=... utility`.
        for (assign_name, _) in assigns {
            if assign_name == "PATH" {
                return;
            }
        }

        let Ok(name_str) = str::from_utf8(name) else {
            return;
        };

        self.forget_stale_utilities();
        if let Some(path) = self.find_in_path(name) {
            self.hashed.insert(name_str.to_string(), path);
        }
    }
}
