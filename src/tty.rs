//! The controlling terminal, shared between the shell and its jobs.
//!
//! It is opened for each operation, because the standard file descriptors
//! may be redirected.
use std::fs::File;
use std::fs::OpenOptions;
use std::mem;
use std::os::fd::AsRawFd;
use std::ptr;

use nix::sys::termios::SetArg;
use nix::sys::termios::Termios;
use nix::sys::termios::tcgetattr;
use nix::sys::termios::tcsetattr;

/// Blocks SIGTTOU until dropped, so that changing the terminal from a
/// background process group doesn't stop us.
struct BlockTtou {
    original: libc::sigset_t,
}

impl BlockTtou {
    fn new() -> BlockTtou {
        unsafe {
            let mut original: libc::sigset_t = mem::zeroed();
            let mut set: libc::sigset_t = mem::zeroed();
            libc::sigemptyset(&mut set);
            libc::sigaddset(&mut set, libc::SIGTTOU);
            libc::sigprocmask(libc::SIG_BLOCK, &set, &mut original);
            BlockTtou { original }
        }
    }
}

impl Drop for BlockTtou {
    fn drop(&mut self) {
        unsafe {
            libc::sigprocmask(libc::SIG_SETMASK, &self.original, ptr::null_mut());
        }
    }
}

/// Opens the controlling terminal, if there is one.
fn open() -> Option<File> {
    OpenOptions::new()
        .read(true)
        .write(true)
        .open("/dev/tty")
        .ok()
}

/// Returns the foreground process group.
pub fn foreground() -> Option<i32> {
    let tty = open()?;
    let pgid = unsafe { libc::tcgetpgrp(tty.as_raw_fd()) };
    if pgid < 0 { None } else { Some(pgid) }
}

/// Makes a process group the foreground one.
pub fn set_foreground(pgid: i32) {
    let Some(tty) = open() else {
        return;
    };

    let _block = BlockTtou::new();
    unsafe {
        libc::tcsetpgrp(tty.as_raw_fd(), pgid);
    }
}

/// Returns the terminal modes (echo, etc.).
pub fn modes() -> Option<Termios> {
    let tty = open()?;
    tcgetattr(&tty).ok()
}

pub fn set_modes(modes: &Termios) {
    let Some(tty) = open() else {
        return;
    };

    let _block = BlockTtou::new();
    let _ = tcsetattr(&tty, SetArg::TCSADRAIN, modes);
}
