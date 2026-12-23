//! Watching a directory for changes of its entries.
//!
//! The entries of the directory are watched rather than the files
//! themselves, as many programs (git, editors) replace a file by renaming a
//! new one over it. The watcher gives a file descriptor which becomes
//! readable on a change, to wait on it together with other input.
//!
//! A change may be reported when nothing of interest changed: the caller
//! checks what it cares about again.
#[cfg(any(target_os = "linux", target_os = "macos"))]
use std::ffi::CString;
#[cfg(any(target_os = "linux", target_os = "macos"))]
use std::os::unix::ffi::OsStrExt;
use std::path::Path;

/// Watches a directory with inotify.
#[cfg(target_os = "linux")]
pub struct Watcher {
    /// The inotify instance, or -1 before the first watch.
    fd: i32,
    /// The watch descriptor of the directory, or -1.
    wd: i32,
}

#[cfg(target_os = "linux")]
impl Watcher {
    pub fn new() -> Watcher {
        Watcher { fd: -1, wd: -1 }
    }

    /// Returns the file descriptor which becomes readable on a change.
    pub fn fd(&self) -> i32 {
        self.fd
    }

    /// Watches `dir` instead of the directory watched so far.
    pub fn watch(&mut self, dir: Option<&Path>) {
        if self.wd >= 0 {
            unsafe { libc::inotify_rm_watch(self.fd, self.wd) };
            self.wd = -1;
        }

        let Some(dir) = dir else {
            return;
        };

        let Ok(path) = CString::new(dir.as_os_str().as_bytes()) else {
            return;
        };

        // Create the inotify instance on the first use.
        if self.fd < 0 {
            self.fd = unsafe { libc::inotify_init1(libc::IN_NONBLOCK | libc::IN_CLOEXEC) };
        }

        let mask = libc::IN_CREATE | libc::IN_DELETE | libc::IN_MOVED_FROM | libc::IN_MOVED_TO;
        self.wd = unsafe { libc::inotify_add_watch(self.fd, path.as_ptr(), mask) };
    }

    /// Consumes the pending events. Returns true if there were any.
    pub fn drain(&mut self) -> bool {
        let mut changed = false;
        let mut buf = [0u8; 4096];
        while unsafe { libc::read(self.fd, buf.as_mut_ptr() as *mut libc::c_void, buf.len()) } > 0 {
            changed = true;
        }

        changed
    }
}

/// Watches a directory with kqueue.
#[cfg(target_os = "macos")]
pub struct Watcher {
    /// The kqueue, or -1 before the first watch.
    kqueue: i32,
    /// The watched directory opened for events only, or -1.
    dir_fd: i32,
}

#[cfg(target_os = "macos")]
impl Watcher {
    pub fn new() -> Watcher {
        Watcher {
            kqueue: -1,
            dir_fd: -1,
        }
    }

    /// Returns the file descriptor which becomes readable on a change.
    pub fn fd(&self) -> i32 {
        self.kqueue
    }

    /// Watches `dir` instead of the directory watched so far.
    pub fn watch(&mut self, dir: Option<&Path>) {
        // Closing the directory removes its event from the kqueue.
        if self.dir_fd >= 0 {
            unsafe { libc::close(self.dir_fd) };
            self.dir_fd = -1;
        }

        let Some(dir) = dir else {
            return;
        };

        let Ok(path) = CString::new(dir.as_os_str().as_bytes()) else {
            return;
        };

        // Create the kqueue on the first use.
        if self.kqueue < 0 {
            self.kqueue = unsafe { libc::kqueue() };
        }

        self.dir_fd = unsafe { libc::open(path.as_ptr(), libc::O_EVTONLY | libc::O_CLOEXEC) };
        if self.dir_fd < 0 {
            return;
        }

        // A write to a directory is a change of its entries.
        let event = libc::kevent {
            ident: self.dir_fd as usize,
            filter: libc::EVFILT_VNODE,
            flags: libc::EV_ADD | libc::EV_CLEAR,
            fflags: libc::NOTE_WRITE,
            data: 0,
            udata: std::ptr::null_mut(),
        };
        unsafe { libc::kevent(self.kqueue, &event, 1, std::ptr::null_mut(), 0, std::ptr::null()) };
    }

    /// Consumes the pending events. Returns true if there were any.
    pub fn drain(&mut self) -> bool {
        let zero = libc::timespec {
            tv_sec: 0,
            tv_nsec: 0,
        };

        let mut changed = false;
        let mut event: libc::kevent = unsafe { std::mem::zeroed() };
        while unsafe { libc::kevent(self.kqueue, std::ptr::null(), 0, &mut event, 1, &zero) } > 0 {
            changed = true;
        }

        changed
    }
}

/// Without a way to watch, no change is ever reported.
#[cfg(not(any(target_os = "linux", target_os = "macos")))]
pub struct Watcher {}

#[cfg(not(any(target_os = "linux", target_os = "macos")))]
impl Watcher {
    pub fn new() -> Watcher {
        Watcher {}
    }

    pub fn fd(&self) -> i32 {
        -1
    }

    pub fn watch(&mut self, _dir: Option<&Path>) {}

    pub fn drain(&mut self) -> bool {
        false
    }
}

impl Default for Watcher {
    fn default() -> Watcher {
        Watcher::new()
    }
}

#[cfg(test)]
mod tests {
    use std::fs;

    use super::*;

    #[test]
    fn reports_renames() {
        let dir = std::env::temp_dir().join(format!("nsh-watcher-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();

        let mut watcher = Watcher::new();
        watcher.watch(Some(&dir));
        let watching = watcher.fd() >= 0;

        // Replace a file the way git does.
        fs::write(dir.join("HEAD.lock"), "").unwrap();
        fs::rename(dir.join("HEAD.lock"), dir.join("HEAD")).unwrap();
        let changed = watcher.drain();
        let changed_again = watcher.drain();
        let _ = fs::remove_dir_all(&dir);

        // Without a way to watch, nothing is reported.
        assert_eq!(changed, watching);
        assert!(!changed_again);
    }
}
