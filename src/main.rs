use std::env;
use std::ffi::OsStr;
use std::fmt;
use std::fs;
use std::io::ErrorKind;
use std::path::PathBuf;
use std::process::exit;
use std::str;

mod args;
mod arith;
mod ast;
mod builtins;
mod cmdline;
mod complete;
mod eval;
mod expand;
mod glob;
mod io;
mod job;
mod lexer;
mod parser;
mod pattern;
mod process;
mod prompt;
mod redirect;
mod shell;
mod signal;
mod tty;
mod unparse;
mod word;

use std::os::unix::ffi::OsStrExt;
use std::os::unix::ffi::OsStringExt;

use args::ArgParser;
use args::Opt;
use io::Utf8Lossy;
use lexer::Lexer;
use lexer::Prompt;
use prompt::history::History;
use shell::Shell;
use shell::Unwind;

const USAGE: &str = "usage: nsh [-abCefilmnuvx] [-o option] [--login] [--norc] [--version] [-c command [name [arg...]] | -s [arg...] | script [arg...]]";

/// Where commands come from.
enum Input {
    Command(Vec<u8>),
    Script(Vec<u8>),
    Stdin,
}

/// What the command line arguments ask for, besides the shell options.
struct Invocation {
    input: Input,
    /// `-i`
    interactive: bool,
    /// `--norc`: do not run the startup files.
    norc: bool,
    /// If true, turn on job control at startup when the shell is interactive.
    /// It's true by default, and false with `+m`.
    enable_job_control: bool,
}

fn usage_error(message: impl fmt::Display) -> ! {
    io::error(message);
    io::error(USAGE);
    exit(2);
}

/// Parses the command line arguments.
fn parse_args(shell: &mut Shell, args: &[Vec<u8>]) -> Invocation {
    let mut command_mode = false;
    let mut stdin_mode = false;
    let mut interactive = false;
    let mut norc = false;
    let mut enable_job_control = true;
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
            // A login shell does nothing special.
            b'l' if enable => {}
            // Long options: `next` returns the second `-` of `--name`.
            b'-' if enable => match parser.option_argument() {
                Some(b"login") => {}
                Some(b"norc") => norc = true,
                Some(b"version") => {
                    println!("{}", env!("CARGO_PKG_VERSION"));
                    exit(0);
                }
                name => {
                    let name = name.unwrap_or_default();
                    usage_error(format_args!("--{}: invalid option", Utf8Lossy(name)));
                }
            },
            b'o' => {
                let Some(name) = parser.next_word() else {
                    usage_error("-o: missing option argument");
                };

                let Ok(name) = str::from_utf8(name) else {
                    usage_error(format_args!("{}: invalid option name", Utf8Lossy(name)));
                };

                if name == "monitor" {
                    enable_job_control = enable;
                }

                if !shell.opts.set_by_name(name, enable) {
                    usage_error(format_args!("{}: invalid option name", name));
                }
            }
            c => {
                if c == b'm' {
                    enable_job_control = enable;
                }

                if !shell.opts.set_by_letter(c, enable) {
                    usage_error(format_args!("{}: invalid option", opt));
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
            usage_error("-c: missing option argument");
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

    Invocation {
        input,
        interactive,
        norc,
        enable_job_control,
    }
}

/// Runs the startup files of an interactive shell: `~/.nshrc` and `$ENV`.
fn load_startup_files(shell: &mut Shell) -> Result<(), Unwind> {
    load_rc(shell)?;

    // POSIX requires ignoring ENV if the user IDs or the group IDs differ.
    let same_user = unsafe { libc::getuid() == libc::geteuid() };
    let same_group = unsafe { libc::getgid() == libc::getegid() };
    if !same_user || !same_group {
        return Ok(());
    }

    let path = shell.expand_value("ENV");
    if path.is_empty() {
        return Ok(());
    }

    run_startup_file(shell, &path)
}

/// Runs `~/.nshrc` in the current shell, if it exists.
fn load_rc(shell: &mut Shell) -> Result<(), Unwind> {
    let Some(home) = shell.get_var("HOME") else {
        return Ok(());
    };

    if home.is_empty() {
        return Ok(());
    }

    // Build `$HOME/.nshrc`.
    let mut path = home.to_vec();
    if !path.ends_with(b"/") {
        path.push(b'/');
    }
    path.extend_from_slice(b".nshrc");
    run_startup_file(shell, &path)
}

/// Runs a startup file in the current shell, if it exists.
fn run_startup_file(shell: &mut Shell, path: &[u8]) -> Result<(), Unwind> {
    // A missing file is not an error.
    let text = match fs::read(OsStr::from_bytes(path)) {
        Ok(text) => text,
        Err(err) if err.kind() == ErrorKind::NotFound => return Ok(()),
        Err(err) => {
            let errno = err.raw_os_error().unwrap_or(0);
            io::error(format_args!(
                "{}: {}",
                io::Utf8Lossy(path),
                io::strerror(errno)
            ));
            return Ok(());
        }
    };

    // Run it like `.`: an error stops the file but not the shell.
    shell.interactive = false;
    let mut lexer = Lexer::from_bytes(text);
    let result = shell.run_source(&mut lexer);
    shell.interactive = true;
    match result {
        Err(Unwind::Exit) => Err(Unwind::Exit),
        _ => Ok(()),
    }
}

/// Returns `$HISTFILE`, or `.nsh_history` in `$HOME`.
fn history_path(shell: &Shell) -> Option<PathBuf> {
    if let Some(file) = shell.get_var("HISTFILE")
        && !file.is_empty()
    {
        return Some(PathBuf::from(OsStr::from_bytes(file)));
    }

    let home = shell.get_var("HOME")?;
    Some(PathBuf::from(OsStr::from_bytes(home)).join(".nsh_history"))
}

/// Exits the shell, giving the terminal back to the process group that had it.
fn exit_shell(shell: &mut Shell, original_pgrp: Option<i32>) -> ! {
    shell.run_exit_trap();
    if let Some(pgrp) = original_pgrp
        && pgrp != shell.pid
    {
        tty::set_foreground(pgrp);
    }

    exit(shell.status & 0xff);
}

fn main() {
    // Rust ignores SIGPIPE at startup, and ignored signals are inherited by
    // the commands we run. Restore it so that `yes | head -1` just ends.
    signal::set_default(libc::SIGPIPE);

    let mut args = Vec::new();
    for arg in env::args_os() {
        args.push(arg.into_vec());
    }

    let mut shell = Shell::new();
    shell.ignored_signals = signal::ignored_signals();
    shell.init_vars();
    let invocation = parse_args(&mut shell, &args);
    let input = invocation.input;

    let mut lexer = match &input {
        Input::Command(command) => Lexer::from_bytes(command.clone()),
        Input::Script(path) => match fs::read(OsStr::from_bytes(path)) {
            Ok(text) => Lexer::from_bytes(text),
            Err(err) => {
                let errno = err.raw_os_error().unwrap_or(0);
                io::error(format_args!(
                    "{}: {}",
                    io::Utf8Lossy(path),
                    io::strerror(errno)
                ));
                // 126 means that it was found but could not be read.
                match err.kind() {
                    ErrorKind::NotFound | ErrorKind::NotADirectory => exit(127),
                    _ => exit(126),
                }
            }
        },
        Input::Stdin => Lexer::from_fd(0),
    };

    // Interactive if reading commands from a terminal.
    let on_terminal = unsafe { libc::isatty(0) == 1 && libc::isatty(2) == 1 };
    shell.interactive = invocation.interactive || (matches!(input, Input::Stdin) && on_terminal);
    let mut original_pgrp = None;
    if shell.interactive {
        shell.interactive_signals = true;
        shell.ignored_signals.clear();
        signal::setup_interactive(&shell.traps, shell.opts.monitor);

        if invocation.enable_job_control {
            original_pgrp = shell.start_job_control();
        }

        lexer.prompt = Some(Prompt::new());

        // `exit` in a startup file exits the shell.
        if !invocation.norc && load_startup_files(&mut shell).is_err() {
            exit_shell(&mut shell, original_pgrp);
        }

        // After the startup files, which may set `HISTFILE`.
        if let Some(prompt) = &mut lexer.prompt {
            prompt.editor.history = History::new(history_path(&shell));
        }
    }

    let _ = shell.run_source(&mut lexer);
    exit_shell(&mut shell, original_pgrp);
}
