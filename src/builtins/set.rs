//! `set` and `shift`.
use std::str;

use super::parse_count;
use super::quote;
use super::special_builtin_error;
use super::write_stdout;
use super::write_stdout_line;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io::Utf8Lossy;
use crate::shell::OPTION_NAMES;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::signal;

fn print_vars(shell: &Shell) {
    for (name, var) in &shell.vars {
        if let Some(value) = &var.value {
            let _ = write_stdout_line(&[name.as_bytes(), b"=", &quote(value)]);
        }
    }
}

/// `set -o` prints the options in a human-readable form, `set +o` as
/// commands.
fn print_options(shell: &mut Shell, as_commands: bool) {
    for (name, _) in OPTION_NAMES {
        let enabled = shell.opts.get(name).unwrap();
        let line = if as_commands {
            format!("set {}o {}\n", if enabled { '-' } else { '+' }, name)
        } else {
            format!("{:<16}{}\n", name, if enabled { "on" } else { "off" })
        };

        let _ = write_stdout(line.as_bytes());
    }
}

pub fn set(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    if argv.len() == 1 {
        print_vars(shell);
        return Ok(0);
    }

    let monitor = shell.opts.monitor;
    let mut parser = ArgParser::with_plus(argv);
    while let Some(opt) = parser.next() {
        let (c, enable) = match opt {
            Opt::Minus(c) => (c, true),
            Opt::Plus(c) => (c, false),
        };

        if c == b'o' {
            // `-o name`, or `-o` alone to print the options.
            let Some(name) = parser.next_word() else {
                print_options(shell, !enable);
                return Ok(0);
            };

            let Ok(name) = str::from_utf8(name) else {
                return special_builtin_error(
                    shell,
                    "set",
                    format_args!("{}: invalid option name", Utf8Lossy(name)),
                );
            };

            if !shell.opts.set_by_name(name, enable) {
                return special_builtin_error(
                    shell,
                    "set",
                    format_args!("{}: invalid option name", name),
                );
            }

            continue;
        }

        if !shell.opts.set_by_letter(c, enable) {
            return special_builtin_error(shell, "set", format_args!("{}: invalid option", opt));
        }
    }

    // An interactive shell handles other signals with job control.
    if shell.interactive_signals && shell.opts.monitor != monitor {
        signal::setup_interactive(&shell.traps, shell.opts.monitor);
    }

    // `-` turns off -x and -v, and ends the options.
    let mut operands = parser.operands();
    if !parser.saw_double_dash() && !operands.is_empty() && operands[0] == b"-" {
        shell.opts.xtrace = false;
        shell.opts.verbose = false;
        operands = &operands[1..];
    } else if !parser.saw_double_dash() && !operands.is_empty() && operands[0] == b"+" {
        // A lone `+` also ends the options.
        operands = &operands[1..];
    }

    // `--` sets the positional parameters even if there are no operands.
    if parser.saw_double_dash() || !operands.is_empty() {
        shell.args = operands.to_vec();
    }

    Ok(0)
}

pub fn shift(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let n = match argv.get(1) {
        Some(arg) => match parse_count(arg) {
            Some(n) => n,
            None => {
                return special_builtin_error(
                    shell,
                    "shift",
                    format_args!("{}: shift count must be a number", Utf8Lossy(arg)),
                );
            }
        },
        None => 1,
    };

    if n > shell.args.len() {
        return special_builtin_error(shell, "shift", "not enough arguments to shift");
    }

    shell.args.drain(..n);
    Ok(0)
}
