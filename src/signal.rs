//! Signal handling for traps.
//!
//! The signal handler only records that a signal has arrived. Trap actions
//! run later at a safe point (after each command).
use std::collections::BTreeMap;
use std::mem;
use std::ptr;
use std::sync::atomic::AtomicBool;
use std::sync::atomic::Ordering;

use nix::sys::signal::SaFlags;
use nix::sys::signal::SigAction;
use nix::sys::signal::SigHandler;
use nix::sys::signal::SigSet;
use nix::sys::signal::Signal;

const MAX_SIGNAL: usize = 64;

static PENDING: [AtomicBool; MAX_SIGNAL] = [const { AtomicBool::new(false) }; MAX_SIGNAL];

extern "C" fn handler(sig: libc::c_int) {
    if (sig as usize) < MAX_SIGNAL {
        PENDING[sig as usize].store(true, Ordering::SeqCst);
    }
}

/// Signal names without the `SIG` prefix.
pub const SIGNALS: &[(&str, i32)] = &[
    ("HUP", libc::SIGHUP),
    ("INT", libc::SIGINT),
    ("QUIT", libc::SIGQUIT),
    ("ILL", libc::SIGILL),
    ("TRAP", libc::SIGTRAP),
    ("ABRT", libc::SIGABRT),
    ("FPE", libc::SIGFPE),
    ("KILL", libc::SIGKILL),
    ("BUS", libc::SIGBUS),
    ("SEGV", libc::SIGSEGV),
    ("SYS", libc::SIGSYS),
    ("PIPE", libc::SIGPIPE),
    ("ALRM", libc::SIGALRM),
    ("TERM", libc::SIGTERM),
    ("URG", libc::SIGURG),
    ("STOP", libc::SIGSTOP),
    ("TSTP", libc::SIGTSTP),
    ("CONT", libc::SIGCONT),
    ("CHLD", libc::SIGCHLD),
    ("TTIN", libc::SIGTTIN),
    ("TTOU", libc::SIGTTOU),
    ("XCPU", libc::SIGXCPU),
    ("XFSZ", libc::SIGXFSZ),
    ("VTALRM", libc::SIGVTALRM),
    ("PROF", libc::SIGPROF),
    ("WINCH", libc::SIGWINCH),
    ("USR1", libc::SIGUSR1),
    ("USR2", libc::SIGUSR2),
];

/// Parses a signal name (`INT`, `SIGINT`) or number. `EXIT` is 0.
pub fn parse(name: &str) -> Option<i32> {
    if let Ok(num) = name.parse::<i32>() {
        if num == 0 || signal_name(num).is_some() {
            return Some(num);
        }

        return None;
    }

    let upper = name.to_ascii_uppercase();
    let upper = upper.strip_prefix("SIG").unwrap_or(&upper);
    if upper == "EXIT" {
        return Some(0);
    }

    for (sig_name, num) in SIGNALS {
        if *sig_name == upper {
            return Some(*num);
        }
    }

    None
}

pub fn signal_name(num: i32) -> Option<&'static str> {
    if num == 0 {
        return Some("EXIT");
    }

    for (name, sig) in SIGNALS {
        if *sig == num {
            return Some(name);
        }
    }

    None
}

fn set_action(sig: i32, handler: SigHandler) {
    let Ok(signal) = Signal::try_from(sig) else {
        return;
    };

    let action = SigAction::new(handler, SaFlags::empty(), SigSet::empty());
    unsafe {
        let _ = nix::sys::signal::sigaction(signal, &action);
    }
}

pub fn set_handler(sig: i32) {
    set_action(sig, SigHandler::Handler(handler));
}

pub fn set_ignore(sig: i32) {
    set_action(sig, SigHandler::SigIgn);
}

pub fn set_default(sig: i32) {
    set_action(sig, SigHandler::SigDfl);
}

/// Returns the signals being ignored. SIGPIPE is not included because Rust
/// ignores it at startup, which hides how we were started.
pub fn ignored_signals() -> Vec<i32> {
    let mut signals = Vec::new();
    for (_, sig) in SIGNALS {
        if *sig == libc::SIGPIPE {
            continue;
        }

        let mut action: libc::sigaction = unsafe { mem::zeroed() };
        let ret = unsafe { libc::sigaction(*sig, ptr::null(), &mut action) };
        if ret == 0 && action.sa_sigaction == libc::SIG_IGN {
            signals.push(*sig);
        }
    }

    signals
}

/// Signals that an interactive shell handles by itself.
const INTERACTIVE_SIGNALS: &[i32] = &[
    libc::SIGINT,
    libc::SIGQUIT,
    libc::SIGTERM,
    libc::SIGTSTP,
    libc::SIGTTIN,
    libc::SIGTTOU,
];

/// Sets the action of an untrapped signal in an interactive shell (POSIX
/// 2.11): it catches SIGINT, and ignores SIGQUIT and SIGTERM. With job
/// control, it also ignores the signals which stop jobs.
pub fn set_interactive_default(sig: i32, job_control: bool) {
    match sig {
        libc::SIGINT => set_handler(sig),
        libc::SIGQUIT | libc::SIGTERM => set_ignore(sig),
        libc::SIGTSTP | libc::SIGTTIN | libc::SIGTTOU if job_control => set_ignore(sig),
        _ => set_default(sig),
    }
}

/// Sets up signals for an interactive shell, except for trapped ones.
pub fn setup_interactive(traps: &BTreeMap<i32, Vec<u8>>, job_control: bool) {
    for sig in INTERACTIVE_SIGNALS {
        if !traps.contains_key(sig) {
            set_interactive_default(*sig, job_control);
        }
    }
}

/// Undoes `setup_interactive` for a new program. Trapped signals are left
/// as they are, so that `trap '' INT` is inherited.
pub fn reset_interactive(traps: &BTreeMap<i32, Vec<u8>>) {
    for sig in INTERACTIVE_SIGNALS {
        if !traps.contains_key(sig) {
            set_default(*sig);
        }
    }
}

/// Behaves as if `sig` has arrived.
pub fn set_pending(sig: i32) {
    handler(sig);
}

/// Returns and clears signals that have arrived.
pub fn take_pending() -> Vec<i32> {
    let mut signals = Vec::new();
    for (sig, pending) in PENDING.iter().enumerate() {
        if pending.swap(false, Ordering::SeqCst) {
            signals.push(sig as i32);
        }
    }

    signals
}

/// Clears `sig` if it has arrived. Returns true if it had.
pub fn take(sig: i32) -> bool {
    if (sig as usize) >= MAX_SIGNAL {
        return false;
    }

    PENDING[sig as usize].swap(false, Ordering::SeqCst)
}

pub fn has_pending() -> bool {
    for pending in PENDING.iter() {
        if pending.load(Ordering::SeqCst) {
            return true;
        }
    }

    false
}

/// Returns the lowest pending signal without clearing it.
pub fn first_pending() -> Option<i32> {
    for (sig, pending) in PENDING.iter().enumerate() {
        if pending.load(Ordering::SeqCst) {
            return Some(sig as i32);
        }
    }

    None
}
