//! `alias` and `unalias`.
use super::error;
use super::invalid_option;
use super::lossy;
use super::out_line;
use super::quote;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::word::find_byte;

fn print_alias(name: &str, value: &[u8]) {
    out_line(&[name.as_bytes(), b"=", &quote(value)]);
}

pub fn alias(shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    // Without arguments, print all aliases.
    if argv.len() == 1 {
        for (name, value) in shell.aliases.iter() {
            print_alias(name, value);
        }

        return Ok(0);
    }

    let mut status = 0;
    for arg in &argv[1..] {
        match find_byte(arg, b'=') {
            // `alias name=value` defines an alias.
            Some(eq) => {
                let name = lossy(&arg[..eq]);
                let value = arg[eq + 1..].to_vec();
                shell.aliases_mut().insert(name, value);
            }
            // `alias name` prints it.
            None => {
                let name = lossy(arg);
                match shell.aliases.get(&name) {
                    Some(value) => print_alias(&name, value),
                    None => {
                        error(b"alias", &format!("{}: not found", name));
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
            _ => return Ok(invalid_option(b"unalias", opt)),
        }
    }

    let mut status = 0;
    for arg in parser.operands() {
        let name = lossy(arg);
        if shell.aliases_mut().remove(&name).is_none() {
            error(b"unalias", &format!("{}: not found", name));
            status = 1;
        }
    }

    Ok(status)
}
