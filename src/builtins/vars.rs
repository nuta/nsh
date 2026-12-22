//! `export`, `readonly`, `unset`, and `local`.
use std::str;

use super::error;
use super::quote;
use super::special_builtin_error;
use super::write_stdout_line;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io::Utf8Lossy;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::word::find_byte;
use crate::word::is_name;

/// Splits `name=value` into the name and the value (if any).
fn split_assignment(arg: &[u8]) -> (&[u8], Option<&[u8]>) {
    match find_byte(arg, b'=') {
        Some(eq) => (&arg[..eq], Some(&arg[eq + 1..])),
        None => (arg, None),
    }
}

/// `export` and `readonly` share the same syntax.
fn export_or_readonly(shell: &mut Shell, argv: &[Vec<u8>], readonly: bool) -> Result<i32, Unwind> {
    let command = if readonly { "readonly" } else { "export" };
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            // `-p` prints the variables, which is also the default.
            Opt::Minus(b'p') => {}
            _ => {
                return special_builtin_error(
                    shell,
                    command,
                    format_args!("{}: invalid option", opt),
                );
            }
        }
    }

    let args = parser.operands();

    // Without names, print the variables.
    if args.is_empty() {
        for (name, var) in &shell.vars {
            if (readonly && !var.readonly) || (!readonly && !var.exported) {
                continue;
            }

            match &var.value {
                Some(value) => {
                    let _ = write_stdout_line(&[
                        command.as_bytes(),
                        b" ",
                        name.as_bytes(),
                        b"=",
                        &quote(value),
                    ]);
                }
                None => {
                    let _ = write_stdout_line(&[command.as_bytes(), b" ", name.as_bytes()]);
                }
            };
        }

        return Ok(0);
    }

    for arg in args {
        let (name, value) = split_assignment(arg);
        let Ok(name_str) = str::from_utf8(name) else {
            return special_builtin_error(
                shell,
                command,
                format_args!("{}: invalid variable name", Utf8Lossy(name)),
            );
        };

        if !is_name(name) {
            return special_builtin_error(
                shell,
                command,
                format_args!("{}: invalid variable name", name_str),
            );
        }

        if let Some(value) = value {
            if let Err(err) = shell.set_var(name_str, value.to_vec()) {
                return special_builtin_error(shell, command, err);
            }
        }

        if readonly {
            shell.set_readonly(name_str);
        } else {
            shell.export_var(name_str);
        }
    }

    Ok(0)
}

pub fn export(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    export_or_readonly(shell, argv, false)
}

pub fn readonly(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    export_or_readonly(shell, argv, true)
}

pub fn unset(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut functions = false;
    let mut variables = false;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'f') => functions = true,
            Opt::Minus(b'v') => variables = true,
            _ => {
                return special_builtin_error(
                    shell,
                    "unset",
                    format_args!("{}: invalid option", opt),
                );
            }
        }
    }

    let mut status = 0;
    for arg in parser.operands() {
        let Ok(name) = str::from_utf8(arg) else {
            error(
                "unset",
                format_args!("{}: invalid variable name", Utf8Lossy(arg)),
            );
            status = 1;
            continue;
        };

        if functions {
            shell.functions.remove(name);
            continue;
        }

        // Without options, unset a function if there's no such variable.
        if !variables && !is_name(arg) && shell.functions.remove(name).is_some() {
            continue;
        }

        if !is_name(arg) {
            error("unset", format_args!("{}: invalid variable name", name));
            status = 1;
            continue;
        }

        if !variables && !shell.vars.contains_key(name) {
            shell.functions.remove(name);
            continue;
        }

        if let Err(err) = shell.unset_var(name) {
            return special_builtin_error(shell, "unset", err);
        }
    }

    Ok(status)
}

pub fn local(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    if shell.scopes.is_empty() {
        error("local", "only allowed inside a function");
        return Ok(1);
    }

    for arg in &argv[1..] {
        let (name, value) = split_assignment(arg);
        let Ok(name_str) = str::from_utf8(name) else {
            error(
                "local",
                format_args!("{}: invalid variable name", Utf8Lossy(name)),
            );
            return Ok(1);
        };

        if !is_name(name) {
            error("local", format_args!("{}: invalid variable name", name_str));
            return Ok(1);
        }

        shell.make_local(name_str);
        if let Some(value) = value {
            if let Err(err) = shell.set_var(name_str, value.to_vec()) {
                error("local", err);
                return Ok(1);
            }
        }
    }

    Ok(0)
}
