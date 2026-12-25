//! A less-like diff viewer to stage changes line by line.
use std::env;
use std::ffi::OsString;
use std::process::exit;

mod diff;
mod document;
mod file;
mod git;
mod input;
mod paint;
mod pane;
mod screen;
mod scroll;
mod stat;
mod terminal;
mod text;
mod viewer;
mod words;

use git::Error;
use git::Git;
use terminal::Terminal;
use viewer::Viewer;

const USAGE: &str = "usage: nsh-diff [--help] [--version] [--] [pathspec...]";

/// Parses the command line arguments into pathspecs.
fn parse_args() -> Vec<OsString> {
    let mut pathspecs = Vec::new();
    let mut accept_options = true;
    for arg in env::args_os().skip(1) {
        if !accept_options || !arg.as_encoded_bytes().starts_with(b"-") {
            pathspecs.push(arg);
            continue;
        }

        match arg.as_encoded_bytes() {
            b"--" => accept_options = false,
            b"--help" => {
                println!("{}", USAGE);
                exit(0);
            }
            b"--version" => {
                println!("{}", env!("CARGO_PKG_VERSION"));
                exit(0);
            }
            _ => {
                eprintln!("nsh-diff: {}: invalid option", arg.to_string_lossy());
                eprintln!("{}", USAGE);
                exit(2);
            }
        }
    }

    pathspecs
}

/// Runs the viewer. Returns the exit status.
fn run(pathspecs: Vec<OsString>) -> Result<i32, Error> {
    let git = Git::open(pathspecs)?;
    let changes = git.load()?;
    if changes.files.is_empty() {
        if changes.num_unmerged > 0 {
            println!("Only files with conflicts are changed");
        } else {
            println!("No changes");
        }

        return Ok(0);
    }

    if unsafe { libc::isatty(0) == 0 || libc::isatty(1) == 0 } {
        eprintln!("nsh-diff: stdin and stdout must be a terminal");
        return Ok(1);
    }

    let use_color = env::var_os("NO_COLOR").unwrap_or_default().is_empty();
    let mut viewer = Viewer::new(git, changes, use_color);
    let terminal = Terminal::open()?;
    viewer.run(&terminal);

    // Exit like the shell reports a command killed by a signal.
    match terminal.terminated_by() {
        Some(signal) => Ok(128 + signal),
        None => Ok(0),
    }
}

fn main() {
    let status = match run(parse_args()) {
        Ok(status) => status,
        Err(err) => {
            eprintln!("nsh-diff: {}", err);
            1
        }
    };

    exit(status);
}
