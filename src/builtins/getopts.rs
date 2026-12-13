//! `getopts optstring name [args...]`
use super::error;
use super::lossy;
use crate::shell::Shell;
use crate::shell::Unwind;

pub fn getopts(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    if argv.len() < 3 {
        error(b"getopts", "usage: getopts optstring name [arg...]");
        return Ok(2);
    }

    let optstring = argv[1].as_slice();
    let name = lossy(&argv[2]);
    let args = if argv.len() > 3 {
        argv[3..].to_vec()
    } else {
        shell.args.clone()
    };

    // A leading `:` means silent error reporting.
    let silent = optstring.first() == Some(&b':');

    // OPTIND is the index of the next argument (from 1). `getopts_pos` is
    // the position in that argument, reset if OPTIND was changed by the user.
    let optind_text = shell.get_var_string("OPTIND").unwrap_or_default();
    let mut optind = optind_text.trim().parse::<usize>().unwrap_or(1).max(1);
    if optind_text != shell.getopts_optind {
        shell.getopts_pos = 0;
    }

    let mut pos = shell.getopts_pos;
    let result = next_option(&args, optstring, silent, &mut optind, &mut pos);

    shell.getopts_pos = pos;
    shell.getopts_optind = optind.to_string();
    let _ = shell.set_var("OPTIND", optind.to_string().into_bytes());

    match result {
        Parsed::End => {
            set_name(shell, &name, b"?");
            let _ = shell.unset_var("OPTARG");
            Ok(1)
        }
        Parsed::Option(c, arg) => {
            set_name(shell, &name, &[c]);
            match arg {
                Some(arg) => {
                    let _ = shell.set_var("OPTARG", arg);
                }
                None => {
                    let _ = shell.unset_var("OPTARG");
                }
            }

            Ok(0)
        }
        Parsed::Unknown(c) => {
            set_name(shell, &name, b"?");
            if silent {
                let _ = shell.set_var("OPTARG", vec![c]);
            } else {
                let _ = shell.unset_var("OPTARG");
                error(&argv[0], &format!("illegal option -- {}", c as char));
            }

            Ok(0)
        }
        Parsed::MissingArg(c) => {
            if silent {
                set_name(shell, &name, b":");
                let _ = shell.set_var("OPTARG", vec![c]);
            } else {
                set_name(shell, &name, b"?");
                let _ = shell.unset_var("OPTARG");
                error(
                    &argv[0],
                    &format!("option requires an argument -- {}", c as char),
                );
            }

            Ok(0)
        }
    }
}

fn set_name(shell: &mut Shell, name: &str, value: &[u8]) {
    if let Err(message) = shell.set_var(name, value.to_vec()) {
        error(b"getopts", &message);
    }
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
        return Parsed::End;
    }

    let arg = &args[*optind - 1];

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
