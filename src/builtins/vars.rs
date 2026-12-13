//! `export`, `readonly`, `unset`, and `local`.
use super::error;
use super::lossy;
use super::out_line;
use super::quote;
use super::special_builtin_error;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::word::find_byte;
use crate::word::is_name;

/// Splits `name=value` into the name and the value (if any).
fn split_assignment(arg: &[u8]) -> (String, Option<Vec<u8>>) {
    match find_byte(arg, b'=') {
        Some(eq) => (lossy(&arg[..eq]), Some(arg[eq + 1..].to_vec())),
        None => (lossy(arg), None),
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
                    command.as_bytes(),
                    &format!("{}: invalid option", opt),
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
                Some(value) => out_line(&[
                    command.as_bytes(),
                    b" ",
                    name.as_bytes(),
                    b"=",
                    &quote(value),
                ]),
                None => out_line(&[command.as_bytes(), b" ", name.as_bytes()]),
            };
        }

        return Ok(0);
    }

    for arg in args {
        let (name, value) = split_assignment(arg);
        if !is_name(name.as_bytes()) {
            return special_builtin_error(
                shell,
                command.as_bytes(),
                &format!("{}: bad variable name", name),
            );
        }

        if let Some(value) = value {
            if let Err(message) = shell.set_var(&name, value) {
                return special_builtin_error(shell, command.as_bytes(), &message);
            }
        }

        if readonly {
            shell.set_readonly(&name);
        } else {
            shell.export_var(&name);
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
                return special_builtin_error(shell, b"unset", &format!("{}: invalid option", opt));
            }
        }
    }

    let mut status = 0;
    for arg in parser.operands() {
        let name = lossy(arg);
        if functions {
            shell.functions.remove(&name);
            continue;
        }

        // Without options, unset a function if there's no such variable.
        if !variables && !shell.vars.contains_key(&name) {
            shell.functions.remove(&name);
            continue;
        }

        if let Err(message) = shell.unset_var(&name) {
            error(b"unset", &message);
            status = 1;
        }
    }

    Ok(status)
}

pub fn local(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    if shell.scopes.is_empty() {
        error(b"local", "not in a function");
        return Ok(1);
    }

    for arg in &argv[1..] {
        let (name, value) = split_assignment(arg);
        if !is_name(name.as_bytes()) {
            error(b"local", &format!("{}: bad variable name", name));
            return Ok(1);
        }

        shell.make_local(&name);
        if let Some(value) = value {
            if let Err(message) = shell.set_var(&name, value) {
                error(b"local", &message);
                return Ok(1);
            }
        }
    }

    Ok(0)
}
