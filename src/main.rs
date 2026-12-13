mod args;
mod arith;
mod ast;
mod builtins;
mod eval;
mod expand;
mod glob;
mod io;
mod lexer;
mod parser;
mod pattern;
mod process;
mod redirect;
mod shell;
mod signal;
mod word;

use std::os::unix::ffi::OsStrExt;

use args::ArgParser;
use args::Opt;
use lexer::Lexer;
use lexer::Prompt;
use shell::Shell;

const USAGE: &str = "usage: nsh [-abCefimnuvx] [-o option] [-c command [name [arg...]] | -s [arg...] | script [arg...]]";

/// Where commands come from.
enum Input {
    Command(Vec<u8>),
    Script(Vec<u8>),
    Stdin,
}

fn usage_error(message: &str) -> ! {
    io::error(message);
    io::error(USAGE);
    std::process::exit(2);
}

/// Parses the command line arguments.
fn parse_args(shell: &mut Shell, args: &[Vec<u8>]) -> (Input, bool) {
    let mut command_mode = false;
    let mut stdin_mode = false;
    let mut interactive = false;
    let mut parser = ArgParser::with_plus(args);
    while let Some(opt) = parser.next() {
        let (c, enable) = match opt {
            Opt::Minus(c) => (c, true),
            Opt::Plus(c) => (c, false),
        };

        match c {
            b'c' => command_mode = true,
            b's' => stdin_mode = true,
            b'i' => interactive = true,
            b'o' => {
                let Some(name) = parser.next_word() else {
                    usage_error("-o: option requires an argument");
                };

                let name = String::from_utf8_lossy(name);
                if !shell.opts.set_by_name(&name, enable) {
                    usage_error(&format!("{}: invalid option name", name));
                }
            }
            c => {
                if !shell.opts.set_by_letter(c, enable) {
                    usage_error(&format!("{}: invalid option", opt));
                }
            }
        }
    }

    // A lone `-` also ends the options.
    let mut operands = parser.operands();
    if !parser.saw_double_dash() && !operands.is_empty() && operands[0] == b"-" {
        operands = &operands[1..];
    }

    let input = if command_mode {
        // `nsh -c command [name [args...]]`
        let Some(command) = operands.first() else {
            usage_error("-c: option requires an argument");
        };

        if let Some(name) = operands.get(1) {
            shell.arg0 = name.clone();
            shell.args = operands[2..].to_vec();
        }

        Input::Command(command.clone())
    } else if !stdin_mode && !operands.is_empty() {
        // `nsh script [args...]`
        shell.arg0 = operands[0].clone();
        shell.args = operands[1..].to_vec();
        Input::Script(operands[0].clone())
    } else {
        // `nsh [-s] [args...]`
        shell.arg0 = args[0].clone();
        shell.args = operands.to_vec();
        Input::Stdin
    };

    (input, interactive)
}

fn main() {
    let mut args = Vec::new();
    for arg in std::env::args_os() {
        args.push(arg.as_bytes().to_vec());
    }

    let mut shell = Shell::new();
    shell.init_vars();
    let (input, force_interactive) = parse_args(&mut shell, &args);

    let mut lexer = match &input {
        Input::Command(command) => Lexer::from_bytes(command.clone()),
        Input::Script(path) => match std::fs::read(std::ffi::OsStr::from_bytes(path)) {
            Ok(text) => Lexer::from_bytes(text),
            Err(err) => {
                let errno = err.raw_os_error().unwrap_or(0);
                let path = String::from_utf8_lossy(path);
                io::error(&format!("{}: {}", path, io::strerror(errno)));
                std::process::exit(127);
            }
        },
        Input::Stdin => Lexer::from_fd(0),
    };

    // Interactive if reading commands from a terminal.
    let on_terminal = unsafe { libc::isatty(0) == 1 && libc::isatty(2) == 1 };
    shell.interactive = force_interactive || (matches!(input, Input::Stdin) && on_terminal);
    if shell.interactive {
        signal::setup_interactive();
        lexer.prompt = Some(Prompt {
            ps1: Vec::new(),
            ps2: Vec::new(),
            first: true,
        });
    }

    let _ = shell.run_source(&mut lexer);
    shell.run_exit_trap();
    std::process::exit(shell.status & 0xff);
}
