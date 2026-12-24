//! The shell state: variables, functions, aliases, options, and so on.
use std::borrow::Cow;
use std::collections::BTreeMap;
use std::env;
use std::ffi::CString;
use std::fmt;
use std::process;
use std::rc::Rc;
use std::str;

use crate::ast::Command;
use crate::job::Job;
use crate::lexer::Aliases;
use crate::redirect::SavedFd;

/// How a non-local exit unwinds the evaluator.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Unwind {
    /// `break n`
    Break(usize),
    /// `continue n`
    Continue(usize),
    /// `return`
    Return,
    /// `exit`, or the end of a subshell.
    Exit,
    /// An error which exits a non-interactive shell (POSIX 2.8.1).
    Error,
    /// Ctrl-C (SIGINT without a trap) in an interactive shell: abandons the
    /// current command line and goes back to the prompt.
    Interrupt,
}

pub type Res = Result<(), Unwind>;

#[derive(Debug, Clone, Default)]
pub struct Var {
    /// `None` if declared (e.g. by `export x`) but not set.
    pub value: Option<Vec<u8>>,
    pub exported: bool,
    pub readonly: bool,
}

/// An error from setting or unsetting a variable.
#[derive(Debug, Clone, PartialEq)]
pub enum VarError {
    /// The variable is read-only.
    ReadOnly(String),
}

impl fmt::Display for VarError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            VarError::ReadOnly(name) => write!(f, "{}: cannot change read-only variable", name),
        }
    }
}

impl std::error::Error for VarError {}

#[derive(Debug, Default, Clone, Copy)]
pub struct Options {
    pub allexport: bool,
    pub errexit: bool,
    pub noglob: bool,
    pub noexec: bool,
    pub noclobber: bool,
    pub nounset: bool,
    pub pipefail: bool,
    pub verbose: bool,
    pub xtrace: bool,
    pub monitor: bool,
    pub notify: bool,
    pub ignoreeof: bool,
    pub nolog: bool,
    /// `-h`: commands are looked up on every use anyway, so this has no
    /// effect.
    pub hashall: bool,
    pub vi: bool,
    pub emacs: bool,
}

/// Option names for `set -o` and their single-letter flags.
pub const OPTION_NAMES: &[(&str, Option<char>)] = &[
    ("allexport", Some('a')),
    ("notify", Some('b')),
    ("noclobber", Some('C')),
    ("errexit", Some('e')),
    ("noglob", Some('f')),
    ("hashall", Some('h')),
    ("monitor", Some('m')),
    ("noexec", Some('n')),
    ("nounset", Some('u')),
    ("pipefail", None),
    ("verbose", Some('v')),
    ("xtrace", Some('x')),
    ("ignoreeof", None),
    ("nolog", None),
    ("vi", None),
    ("emacs", None),
];

impl Options {
    /// Returns the value of an option by name, like `errexit`.
    pub fn get(&self, name: &str) -> Option<bool> {
        // Options are just bools, so reuse `flag_mut` on a copy.
        let mut copy = *self;
        let flag = copy.flag_mut(name)?;
        Some(*flag)
    }

    /// Sets an option by name (`set -o name`). Returns false if there's no
    /// such option.
    pub fn set_by_name(&mut self, name: &str, enable: bool) -> bool {
        let Some(flag) = self.flag_mut(name) else {
            return false;
        };

        *flag = enable;
        true
    }

    /// Sets an option by its letter (`set -x`). Returns false if there's no
    /// such option.
    pub fn set_by_letter(&mut self, letter: u8, enable: bool) -> bool {
        for (name, option_letter) in OPTION_NAMES {
            if *option_letter == Some(letter as char) {
                return self.set_by_name(name, enable);
            }
        }

        false
    }

    fn flag_mut(&mut self, name: &str) -> Option<&mut bool> {
        let flag = match name {
            "allexport" => &mut self.allexport,
            "notify" => &mut self.notify,
            "noclobber" => &mut self.noclobber,
            "errexit" => &mut self.errexit,
            "noglob" => &mut self.noglob,
            "hashall" => &mut self.hashall,
            "monitor" => &mut self.monitor,
            "noexec" => &mut self.noexec,
            "nounset" => &mut self.nounset,
            "pipefail" => &mut self.pipefail,
            "verbose" => &mut self.verbose,
            "xtrace" => &mut self.xtrace,
            "ignoreeof" => &mut self.ignoreeof,
            "nolog" => &mut self.nolog,
            "vi" => &mut self.vi,
            "emacs" => &mut self.emacs,
            _ => return None,
        };

        Some(flag)
    }
}

/// The default PATH used when PATH is unset or by `command -p`.
pub const DEFAULT_PATH: &[u8] = b"/usr/bin:/bin";

pub struct Shell {
    pub vars: BTreeMap<String, Var>,
    pub functions: BTreeMap<String, Rc<Command>>,
    pub aliases: Aliases,
    /// Utility paths remembered by `hash`.
    pub hashed: BTreeMap<String, Vec<u8>>,
    /// PATH value when `hashed` was last updated.
    pub hashed_path: Option<Vec<u8>>,
    /// Positional parameters (`$1`, `$2`, ...).
    pub args: Vec<Vec<u8>>,
    pub arg0: Vec<u8>,
    pub opts: Options,
    /// `$?`
    pub status: i32,
    /// The exit status of the last command substitution.
    pub subst_status: i32,
    /// `$LINENO`: the line number of the running command.
    pub line: usize,
    /// In a trap action, `$?` before it.
    pub trap_status: Option<i32>,
    /// `$!`
    pub last_bg: Option<i32>,
    /// `$$`
    pub pid: i32,
    pub interactive: bool,
    /// Whether signals are set up for an interactive shell. Unlike
    /// `interactive`, it stays true while running `eval`, `.`, and traps.
    pub interactive_signals: bool,
    /// Trap actions by signal number (0 is EXIT).
    pub traps: BTreeMap<i32, Vec<u8>>,
    /// Signals ignored when a non-interactive shell started. They cannot be
    /// trapped or reset (POSIX 2.15 `trap`).
    pub ignored_signals: Vec<i32>,
    /// The traps of the parent shell in a subshell, listed by `trap` until
    /// the subshell changes a trap (so that `saved=$(trap)` works).
    pub parent_traps: Option<BTreeMap<i32, Vec<u8>>>,
    /// File descriptors saved by redirections in effect, oldest first.
    pub saved_fds: Vec<SavedFd>,
    /// Jobs in the background or stopped, sorted by number.
    pub jobs: Vec<Job>,
    /// In a subshell, whether `jobs` is still of the parent shell.
    pub jobs_inherited: bool,
    /// The last `Job::order` used.
    pub last_job_order: usize,
    /// The user has just been warned about stopped jobs on exit.
    pub exit_warned: bool,
    /// The statuses of finished jobs removed from `jobs`, by process ID,
    /// until `wait` asks for them.
    pub finished_jobs: BTreeMap<i32, i32>,
    /// The peak memory (in bytes) of the child processes waited for, for
    /// `time`.
    pub peak_child_memory: u64,
    /// Variables saved by `local` (and by assignments before a function
    /// call), restored when the function returns.
    pub scopes: Vec<Vec<(String, Option<Var>)>>,
    pub loop_depth: usize,
    pub func_depth: usize,
    pub dot_depth: usize,
    /// While positive, `set -e` is ignored (e.g. in `if` conditions).
    pub errexit_suppressed: usize,
    /// The last pipeline ran with `set -e` ignored (e.g. `false` in
    /// `false && true`). A compound command failing because of it doesn't
    /// exit the shell.
    pub errexit_ignored: bool,
    /// Set in a child process when the next simple command is its last
    /// command, so that it can `exec` without forking again.
    pub exec_in_place: bool,
    /// Whether we're in a subshell (a forked child).
    pub in_subshell: bool,
    /// The position in the current argument for `getopts`.
    pub getopts_pos: usize,
    /// OPTIND as last set by `getopts`, to detect resets by the user.
    pub getopts_optind: String,
    /// The path to the nsh executable, to run scripts without `#!`.
    pub self_exe: Vec<u8>,
    /// A PATH value used for one `command -p` invocation.
    pub path_override: Option<Vec<u8>>,
}

impl Shell {
    pub fn new() -> Shell {
        Shell {
            vars: BTreeMap::new(),
            functions: BTreeMap::new(),
            aliases: Rc::new(BTreeMap::new()),
            hashed: BTreeMap::new(),
            hashed_path: None,
            args: Vec::new(),
            arg0: b"nsh".to_vec(),
            opts: Options::default(),
            status: 0,
            subst_status: 0,
            line: 1,
            trap_status: None,
            last_bg: None,
            pid: process::id() as i32,
            interactive: false,
            interactive_signals: false,
            traps: BTreeMap::new(),
            ignored_signals: Vec::new(),
            parent_traps: None,
            saved_fds: Vec::new(),
            jobs: Vec::new(),
            jobs_inherited: false,
            last_job_order: 0,
            exit_warned: false,
            finished_jobs: BTreeMap::new(),
            peak_child_memory: 0,
            scopes: Vec::new(),
            loop_depth: 0,
            func_depth: 0,
            dot_depth: 0,
            errexit_suppressed: 0,
            errexit_ignored: false,
            exec_in_place: false,
            in_subshell: false,
            getopts_pos: 0,
            getopts_optind: String::new(),
            self_exe: b"nsh".to_vec(),
            path_override: None,
        }
    }

    /// Imports environment variables and sets the default variables.
    pub fn init_vars(&mut self) {
        use std::os::unix::ffi::OsStrExt;
        use std::os::unix::ffi::OsStringExt;

        for (name, value) in env::vars_os() {
            let Ok(name) = str::from_utf8(name.as_bytes()) else {
                continue;
            };

            if !crate::word::is_name(name.as_bytes()) {
                continue;
            }

            self.vars.insert(
                name.to_string(),
                Var {
                    value: Some(value.into_vec()),
                    exported: true,
                    readonly: false,
                },
            );
        }

        // IFS is always reset to the default (POSIX 2.5.3).
        self.set_var_unchecked("IFS", b" \t\n".to_vec());
        // PS1 is left unset so that the built-in default prompt is used.
        self.set_default("PS2", b"> ");
        self.set_default("PS4", b"+ ");
        self.set_var_unchecked("OPTIND", b"1".to_vec());

        let ppid = unsafe { libc::getppid() };
        self.set_var_unchecked("PPID", ppid.to_string().into_bytes());

        // Keep PWD only if it's correct.
        let mut pwd_ok = false;
        if let Some(pwd) = self.get_var("PWD") {
            pwd_ok = crate::process::is_same_dir(pwd, b".");
        }

        if !pwd_ok {
            if let Ok(cwd) = env::current_dir() {
                let cwd = cwd.into_os_string().into_vec();
                self.set_var_unchecked("PWD", cwd);
                self.export_var("PWD");
            }
        }

        if let Ok(exe) = env::current_exe() {
            self.self_exe = exe.into_os_string().into_vec();
        }
    }

    /// Returns the alias table for modification.
    ///
    /// The lexer holds a reference to the table while the current command
    /// runs, so this copies the table instead of changing the lexer's
    /// (copy-on-write). The change takes effect from the next command, as
    /// POSIX requires.
    pub fn aliases_mut(&mut self) -> &mut BTreeMap<String, Vec<u8>> {
        Rc::make_mut(&mut self.aliases)
    }

    fn set_default(&mut self, name: &str, value: &[u8]) {
        if self.get_var(name).is_none() {
            self.set_var_unchecked(name, value.to_vec());
        }
    }

    pub fn get_var(&self, name: &str) -> Option<&[u8]> {
        let var = self.vars.get(name)?;
        match &var.value {
            Some(value) => Some(value),
            None => None,
        }
    }

    pub fn get_var_string(&self, name: &str) -> Option<String> {
        let value = self.get_var(name)?;
        let text = str::from_utf8(value).ok()?;
        Some(text.to_string())
    }

    /// Sets a variable. Fails if it's read-only.
    pub fn set_var(&mut self, name: &str, value: Vec<u8>) -> Result<(), VarError> {
        if let Some(var) = self.vars.get(name)
            && var.readonly
        {
            return Err(VarError::ReadOnly(name.to_string()));
        }

        self.set_var_unchecked(name, value);
        Ok(())
    }

    fn set_var_unchecked(&mut self, name: &str, value: Vec<u8>) {
        let allexport = self.opts.allexport;
        let var = self.var_mut(name);
        var.value = Some(value);
        if allexport {
            var.exported = true;
        }
    }

    pub fn unset_var(&mut self, name: &str) -> Result<(), VarError> {
        if let Some(var) = self.vars.get(name)
            && var.readonly
        {
            return Err(VarError::ReadOnly(name.to_string()));
        }

        self.vars.remove(name);
        Ok(())
    }

    pub fn export_var(&mut self, name: &str) {
        self.var_mut(name).exported = true;
    }

    pub fn set_readonly(&mut self, name: &str) {
        self.var_mut(name).readonly = true;
    }

    /// Returns the variable, creating an unset one if it doesn't exist.
    fn var_mut(&mut self, name: &str) -> &mut Var {
        self.vars.entry(name.to_string()).or_default()
    }

    /// Makes a variable local to the current function (`local`).
    pub fn make_local(&mut self, name: &str) -> bool {
        let saved = self.vars.get(name).cloned();
        let Some(scope) = self.scopes.last_mut() else {
            return false;
        };

        // Only the first `local` in a function saves the outer value.
        for (saved_name, _) in scope.iter() {
            if saved_name == name {
                return true;
            }
        }

        scope.push((name.to_string(), saved));
        true
    }

    /// Restores variables saved in the innermost scope.
    pub fn pop_scope(&mut self) {
        let Some(scope) = self.scopes.pop() else {
            return;
        };

        self.restore_vars(scope);
    }

    /// Puts back saved variables, newest first.
    pub fn restore_vars(&mut self, saved: Vec<(String, Option<Var>)>) {
        for (name, var) in saved.into_iter().rev() {
            match var {
                Some(var) => {
                    self.vars.insert(name, var);
                }
                None => {
                    self.vars.remove(&name);
                }
            }
        }
    }

    /// Returns the environment for a new process.
    pub fn env(&self) -> Vec<CString> {
        let mut env = Vec::new();
        for (name, var) in &self.vars {
            if !var.exported {
                continue;
            }

            let Some(value) = &var.value else {
                continue;
            };

            let mut entry = name.as_bytes().to_vec();
            entry.push(b'=');
            entry.extend_from_slice(value);
            if let Ok(entry) = CString::new(entry) {
                env.push(entry);
            }
        }

        env
    }

    /// Returns the value of a parameter: a variable, a positional parameter,
    /// or a special parameter.
    pub fn get_param(&self, name: &str) -> Option<Cow<'_, [u8]>> {
        let value: Cow<'_, [u8]> = match name {
            "?" => Cow::Owned(self.status.to_string().into_bytes()),
            "$" => Cow::Owned(self.pid.to_string().into_bytes()),
            "#" => Cow::Owned(self.args.len().to_string().into_bytes()),
            "-" => Cow::Owned(self.flags().into_bytes()),
            "!" => Cow::Owned(self.last_bg?.to_string().into_bytes()),
            "0" => Cow::Borrowed(self.arg0.as_slice()),
            "LINENO" => Cow::Owned(self.line.to_string().into_bytes()),
            "@" | "*" => {
                if self.args.is_empty() {
                    return None;
                }

                Cow::Owned(self.args.join(&b' '))
            }
            _ if name.as_bytes()[0].is_ascii_digit() => {
                let Ok(index) = name.parse::<usize>() else {
                    return None;
                };

                if index == 0 {
                    return Some(Cow::Borrowed(self.arg0.as_slice()));
                }

                Cow::Borrowed(self.args.get(index - 1)?.as_slice())
            }
            _ => Cow::Borrowed(self.get_var(name)?),
        };

        Some(value)
    }

    /// `$-`
    pub fn flags(&self) -> String {
        let mut flags = String::new();
        let pairs = [
            (self.opts.allexport, 'a'),
            (self.opts.notify, 'b'),
            (self.opts.noclobber, 'C'),
            (self.opts.errexit, 'e'),
            (self.opts.noglob, 'f'),
            (self.opts.hashall, 'h'),
            (self.interactive, 'i'),
            (self.opts.monitor, 'm'),
            (self.opts.noexec, 'n'),
            (self.opts.nounset, 'u'),
            (self.opts.verbose, 'v'),
            (self.opts.xtrace, 'x'),
        ];

        for (enabled, flag) in pairs {
            if enabled {
                flags.push(flag);
            }
        }

        flags
    }

    pub fn ifs(&self) -> &[u8] {
        match self.get_var("IFS") {
            Some(ifs) => ifs,
            None => b" \t\n",
        }
    }
}
