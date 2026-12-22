//! `getopts optstring name [args...]`
use std::str;

use super::error;
use super::error_bytes;
use crate::io::Utf8Lossy;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::word::is_name;

pub fn getopts(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    if argv.len() < 3 {
        error("getopts", "usage: getopts optstring name [arg...]");
        return Ok(2);
    }

    let optstring = argv[1].as_slice();
    let name = match str::from_utf8(&argv[2]) {
        Ok(name) => name,
        Err(_) => {
            error(
                "getopts",
                format_args!("{}: invalid variable name", Utf8Lossy(&argv[2])),
            );
            return Ok(2);
        }
    };

    if !is_name(&argv[2]) {
        error("getopts", format_args!("{}: invalid variable name", name));
        return Ok(2);
    }

    // A leading `:` means silent error reporting.
    let silent = optstring.first() == Some(&b':');

    // OPTIND is the index of the next argument (from 1). In the middle of
    // grouped options like `-ab`, `getopts_pos` is the position in the
    // current argument and OPTIND already points to the next one (like
    // dash), so that any reset by the user (e.g. `OPTIND=1`) is detected.
    let optind_text = shell.get_var_string("OPTIND").unwrap_or_default();
    let mut optind = optind_text.trim().parse::<usize>().unwrap_or(1).max(1);
    let mut pos = 0;
    if optind_text == shell.getopts_optind && shell.getopts_pos > 0 {
        optind -= 1;
        pos = shell.getopts_pos;
    }

    // Parse the given arguments, or else the positional parameters.
    let args = if argv.len() > 3 {
        &argv[3..]
    } else {
        shell.args.as_slice()
    };
    let result = next_option(args, optstring, silent, &mut optind, &mut pos);

    let exported = if pos > 0 { optind + 1 } else { optind };
    shell.getopts_pos = pos;
    shell.getopts_optind = exported.to_string();
    let mut failed = false;
    if let Err(err) = shell.set_var("OPTIND", exported.to_string().into_bytes()) {
        error("getopts", err);
        failed = true;
    }

    match result {
        Parsed::End => {
            if !set_name(shell, name, b"?") {
                failed = true;
            }

            if !unset_optarg(shell) {
                failed = true;
            }

            if failed {
                return Ok(2);
            }

            Ok(1)
        }
        Parsed::Option(c, arg) => {
            if !set_name(shell, name, &[c]) {
                failed = true;
            }

            if !set_optarg(shell, arg) {
                failed = true;
            }

            if failed {
                return Ok(2);
            }

            Ok(0)
        }
        Parsed::Unknown(c) => {
            if !set_name(shell, name, b"?") {
                failed = true;
            }

            if silent {
                if !set_optarg(shell, Some(vec![c])) {
                    failed = true;
                }
            } else {
                if !unset_optarg(shell) {
                    failed = true;
                }

                error_bytes(&argv[0], format_args!("-{}: invalid option", c as char));
            }

            if failed {
                return Ok(2);
            }

            Ok(0)
        }
        Parsed::MissingArg(c) => {
            if silent {
                if !set_name(shell, name, b":") {
                    failed = true;
                }

                if !set_optarg(shell, Some(vec![c])) {
                    failed = true;
                }
            } else {
                if !set_name(shell, name, b"?") {
                    failed = true;
                }

                if !unset_optarg(shell) {
                    failed = true;
                }

                error_bytes(
                    &argv[0],
                    format_args!("-{}: missing option argument", c as char),
                );
            }

            if failed {
                return Ok(2);
            }

            Ok(0)
        }
    }
}

fn set_name(shell: &mut Shell, name: &str, value: &[u8]) -> bool {
    if let Err(err) = shell.set_var(name, value.to_vec()) {
        error("getopts", err);
        return false;
    }

    true
}

fn set_optarg(shell: &mut Shell, value: Option<Vec<u8>>) -> bool {
    let result = match value {
        Some(value) => shell.set_var("OPTARG", value),
        None => shell.unset_var("OPTARG"),
    };

    if let Err(err) = result {
        error("getopts", err);
        return false;
    }

    true
}

fn unset_optarg(shell: &mut Shell) -> bool {
    set_optarg(shell, None)
}

enum Parsed {
    End,
    Option(u8, Option<Vec<u8>>),
    Unknown(u8),
    MissingArg(u8),
}

fn next_option(
    args: &[Vec<u8>],
    optstring: &[u8],
    silent: bool,
    optind: &mut usize,
    pos: &mut usize,
) -> Parsed {
    if *optind > args.len() {
        *pos = 0;
        return Parsed::End;
    }

    let arg = &args[*optind - 1];

    // The arguments may have changed in the middle of grouped options.
    if *pos >= arg.len() {
        *pos = 0;
    }

    // At the start of an argument, check that it's an option.
    if *pos == 0 {
        if arg == b"--" {
            *optind += 1;
            return Parsed::End;
        }

        if arg.len() < 2 || arg[0] != b'-' {
            return Parsed::End;
        }

        *pos = 1;
    }

    let c = arg[*pos];
    *pos += 1;
    let at_end = *pos >= arg.len();

    // Look up the option letter.
    let spec_start = if silent { 1 } else { 0 };
    let mut found = None;
    for i in spec_start..optstring.len() {
        if optstring[i] == c && c != b':' {
            found = Some(optstring.get(i + 1) == Some(&b':'));
            break;
        }
    }

    let Some(takes_arg) = found else {
        if at_end {
            *optind += 1;
            *pos = 0;
        }

        return Parsed::Unknown(c);
    };

    if !takes_arg {
        if at_end {
            *optind += 1;
            *pos = 0;
        }

        return Parsed::Option(c, None);
    }

    // The argument is the rest of this word or the next word.
    if !at_end {
        let value = arg[*pos..].to_vec();
        *optind += 1;
        *pos = 0;
        return Parsed::Option(c, Some(value));
    }

    *pos = 0;
    if *optind < args.len() {
        let value = args[*optind].clone();
        *optind += 2;
        return Parsed::Option(c, Some(value));
    }

    *optind += 1;
    Parsed::MissingArg(c)
}
