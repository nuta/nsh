//! `alias` and `unalias`.
use std::str;

use super::error;
use super::invalid_option;
use super::quote;
use super::write_stdout_line;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io::Utf8Lossy;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::word::find_byte;

fn print_alias(name: &str, value: &[u8]) {
    let _ = write_stdout_line(&[name.as_bytes(), b"=", &quote(value)]);
}

/// Returns true if the name can be an alias: no blanks, quotes, or
/// characters that would be tokenized as operators or expansions.
fn is_alias_name(name: &[u8]) -> bool {
    if name.is_empty() {
        return false;
    }

    for c in name {
        if b" \t\n'\"\\`$&|;<>()/".contains(c) {
            return false;
        }
    }

    true
}

pub fn alias(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // `--` ends the options (there are none).
    let mut args = &argv[1..];
    if !args.is_empty() && args[0] == b"--" {
        args = &args[1..];
    }

    // Without arguments, print all aliases.
    if args.is_empty() {
        for (name, value) in shell.aliases.iter() {
            print_alias(name, value);
        }

        return Ok(0);
    }

    let mut status = 0;
    for arg in args {
        match find_byte(arg, b'=') {
            // `alias name=value` defines an alias.
            Some(eq) => {
                let name_bytes = &arg[..eq];
                let Ok(name) = str::from_utf8(name_bytes) else {
                    error(
                        "alias",
                        format_args!("{}: invalid alias name", Utf8Lossy(name_bytes)),
                    );
                    status = 1;
                    continue;
                };

                if !is_alias_name(name_bytes) {
                    error("alias", format_args!("{}: invalid alias name", name));
                    status = 1;
                    continue;
                }

                let value = arg[eq + 1..].to_vec();
                shell.aliases_mut().insert(name.to_string(), value);
            }
            // `alias name` prints it.
            None => {
                let Ok(name) = str::from_utf8(arg) else {
                    error("alias", format_args!("{}: alias not found", Utf8Lossy(arg)));
                    status = 1;
                    continue;
                };

                match shell.aliases.get(name) {
                    Some(value) => print_alias(name, value),
                    None => {
                        error("alias", format_args!("{}: alias not found", name));
                        status = 1;
                    }
                }
            }
        }
    }

    Ok(status)
}

pub fn unalias(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'a') => {
                shell.aliases_mut().clear();
                return Ok(0);
            }
            _ => return Ok(invalid_option("unalias", opt)),
        }
    }

    let mut status = 0;
    for arg in parser.operands() {
        let Ok(name) = str::from_utf8(arg) else {
            error(
                "unalias",
                format_args!("{}: alias not found", Utf8Lossy(arg)),
            );
            status = 1;
            continue;
        };

        if shell.aliases_mut().remove(name).is_none() {
            error("unalias", format_args!("{}: alias not found", name));
            status = 1;
        }
    }

    Ok(status)
}
