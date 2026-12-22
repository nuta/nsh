//! `ulimit`.
use std::str;

use nix::sys::resource::RLIM_INFINITY;
use nix::sys::resource::Resource;
use nix::sys::resource::getrlimit;
use nix::sys::resource::rlim_t;
use nix::sys::resource::setrlimit;

use super::error;
use super::invalid_option;
use super::write_stdout;
use crate::args::ArgParser;
use crate::args::Opt;
use crate::io;
use crate::io::Utf8Lossy;
use crate::shell::Shell;
use crate::shell::Unwind;

/// A limit that `ulimit` can show and change.
struct Limit {
    option: u8,
    resource: Resource,
    /// The number of bytes (or seconds, etc.) in the unit `ulimit` uses.
    unit: rlim_t,
    description: &'static str,
}

const LIMITS: &[Limit] = &[
    Limit {
        option: b'c',
        resource: Resource::RLIMIT_CORE,
        unit: 512,
        description: "core file size (512-byte blocks)",
    },
    Limit {
        option: b'd',
        resource: Resource::RLIMIT_DATA,
        unit: 1024,
        description: "data segment size (kbytes)",
    },
    Limit {
        option: b'f',
        resource: Resource::RLIMIT_FSIZE,
        unit: 512,
        description: "file size (512-byte blocks)",
    },
    Limit {
        option: b'n',
        resource: Resource::RLIMIT_NOFILE,
        unit: 1,
        description: "open files",
    },
    Limit {
        option: b's',
        resource: Resource::RLIMIT_STACK,
        unit: 1024,
        description: "stack size (kbytes)",
    },
    Limit {
        option: b't',
        resource: Resource::RLIMIT_CPU,
        unit: 1,
        description: "CPU time (seconds)",
    },
    #[cfg(not(any(target_os = "freebsd", target_os = "netbsd", target_os = "openbsd")))]
    Limit {
        option: b'v',
        resource: Resource::RLIMIT_AS,
        unit: 1024,
        description: "address space (kbytes)",
    },
];

fn find_limit(option: u8) -> Option<&'static Limit> {
    for limit in LIMITS {
        if limit.option == option {
            return Some(limit);
        }
    }

    None
}

/// Returns a limit in the unit `ulimit` uses.
fn format_limit(limit: &Limit, value: rlim_t) -> String {
    if value == RLIM_INFINITY {
        return "unlimited".to_string();
    }

    (value / limit.unit).to_string()
}

/// Parses a new limit: a number in the unit of the limit, or `unlimited`.
fn parse_limit(limit: &Limit, text: &[u8]) -> Option<rlim_t> {
    if text == b"unlimited" {
        return Some(RLIM_INFINITY);
    }

    let text = str::from_utf8(text).ok()?;
    let value = text.parse::<rlim_t>().ok()?;
    value.checked_mul(limit.unit)
}

pub fn ulimit(_shell: &mut Shell, argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut hard = false;
    let mut soft = false;
    let mut all = false;
    let mut selected = None;
    let mut parser = ArgParser::new(argv);
    while let Some(opt) = parser.next() {
        match opt {
            Opt::Minus(b'H') => hard = true,
            Opt::Minus(b'S') => soft = true,
            Opt::Minus(b'a') => all = true,
            Opt::Minus(c) => match find_limit(c) {
                Some(limit) => selected = Some(limit),
                None => return Ok(invalid_option("ulimit", opt)),
            },
            Opt::Plus(_) => return Ok(invalid_option("ulimit", opt)),
        }
    }

    let operands = parser.operands();
    if operands.len() > 1 || (all && !operands.is_empty()) {
        error("ulimit", "too many arguments");
        return Ok(2);
    }

    // `ulimit -a` prints all limits.
    if all {
        for limit in LIMITS {
            let Ok((soft_limit, hard_limit)) = getrlimit(limit.resource) else {
                continue;
            };

            let value = if hard && !soft { hard_limit } else { soft_limit };
            let line = format!(
                "-{}: {:<34} {}\n",
                limit.option as char,
                limit.description,
                format_limit(limit, value)
            );
            if write_stdout(line.as_bytes()).is_err() {
                return Ok(1);
            }
        }

        return Ok(0);
    }

    // The file size is the default.
    let limit = match selected {
        Some(limit) => limit,
        None => find_limit(b'f').unwrap(),
    };

    let (mut soft_limit, mut hard_limit) = match getrlimit(limit.resource) {
        Ok(limits) => limits,
        Err(errno) => {
            error("ulimit", io::strerror(errno as i32));
            return Ok(1);
        }
    };

    // Without a new limit, print the current one.
    let Some(new_limit) = operands.first() else {
        let value = if hard && !soft { hard_limit } else { soft_limit };
        let line = format!("{}\n", format_limit(limit, value));
        if write_stdout(line.as_bytes()).is_err() {
            return Ok(1);
        }

        return Ok(0);
    };

    let Some(value) = parse_limit(limit, new_limit) else {
        error(
            "ulimit",
            format_args!("{}: invalid limit", Utf8Lossy(new_limit)),
        );
        return Ok(2);
    };

    // Change both limits unless `-H` or `-S` is given.
    if soft || !hard {
        soft_limit = value;
    }

    if hard || !soft {
        hard_limit = value;
    }

    if let Err(errno) = setrlimit(limit.resource, soft_limit, hard_limit) {
        error(
            "ulimit",
            format_args!("cannot change the limit: {}", io::strerror(errno as i32)),
        );
        return Ok(1);
    }

    Ok(0)
}
