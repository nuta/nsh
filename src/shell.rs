//! The shell state: variables, functions, aliases, options, and so on.
use std::collections::BTreeMap;
use std::ffi::CString;
use std::rc::Rc;

use crate::ast::Command;
use crate::lexer::Aliases;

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
}

pub type Res = Result<(), Unwind>;

#[derive(Debug, Clone, Default)]
pub struct Var {
    /// `None` if declared (e.g. by `export x`) but not set.
    pub value: Option<Vec<u8>>,
    pub exported: bool,
    pub readonly: bool,
}

#[derive(Debug, Default, Clone, Copy)]
pub struct Options {
    pub allexport: bool,
    pub errexit: bool,
    pub noglob: bool,
    pub noexec: bool,
    pub noclobber: bool,
    pub nounset: bool,
    pub verbose: bool,
    pub xtrace: bool,
    pub monitor: bool,
    pub notify: bool,
    pub ignoreeof: bool,
    pub nolog: bool,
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
    ("monitor", Some('m')),
    ("noexec", Some('n')),
    ("nounset", Some('u')),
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
            "monitor" => &mut self.monitor,
            "noexec" => &mut self.noexec,
            "nounset" => &mut self.nounset,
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

/// A background job.
#[derive(Debug)]
pub struct Job {
    pub id: usize,
    pub pids: Vec<i32>,
    /// The exit status once the last process has terminated.
    pub status: Option<i32>,
    pub command: String,
}

pub struct Shell {
    pub vars: BTreeMap<String, Var>,
    pub functions: BTreeMap<String, Rc<Command>>,
    pub aliases: Aliases,
    /// Positional parameters (`$1`, `$2`, ...).
    pub args: Vec<Vec<u8>>,
    pub arg0: Vec<u8>,
    pub opts: Options,
    /// `$?`
    pub status: i32,
    /// The exit status of the last command substitution.
    pub subst_status: i32,
    /// `$!`
    pub last_bg: Option<i32>,
    /// `$$`
    pub pid: i32,
    pub interactive: bool,
    /// Trap actions by signal number (0 is EXIT).
    pub traps: BTreeMap<i32, Vec<u8>>,
    pub jobs: Vec<Job>,
    /// Variables saved by `local` (and by assignments before a function
    /// call), restored when the function returns.
    pub scopes: Vec<Vec<(String, Option<Var>)>>,
    pub loop_depth: usize,
    pub func_depth: usize,
    pub dot_depth: usize,
    /// While positive, `set -e` is ignored (e.g. in `if` conditions).
    pub errexit_suppressed: usize,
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
}

impl Shell {
    pub fn new() -> Shell {
        Shell {
            vars: BTreeMap::new(),
            functions: BTreeMap::new(),
            aliases: Rc::new(BTreeMap::new()),
            args: Vec::new(),
            arg0: b"nsh".to_vec(),
            opts: Options::default(),
            status: 0,
            subst_status: 0,
            last_bg: None,
            pid: std::process::id() as i32,
            interactive: false,
            traps: BTreeMap::new(),
            jobs: Vec::new(),
            scopes: Vec::new(),
            loop_depth: 0,
            func_depth: 0,
            dot_depth: 0,
            errexit_suppressed: 0,
            exec_in_place: false,
            in_subshell: false,
            getopts_pos: 0,
            getopts_optind: String::new(),
            self_exe: b"nsh".to_vec(),
        }
    }

    /// Imports environment variables and sets the default variables.
    pub fn init_vars(&mut self) {
        use std::os::unix::ffi::OsStrExt;

        for (name, value) in std::env::vars_os() {
            let name = String::from_utf8_lossy(name.as_bytes()).into_owned();
            if !crate::word::is_name(name.as_bytes()) {
                continue;
            }

            self.vars.insert(
                name,
                Var {
                    value: Some(value.as_bytes().to_vec()),
                    exported: true,
                    readonly: false,
                },
            );
        }

        // IFS is always reset to the default (POSIX 2.5.3).
        self.set_var_unchecked("IFS", b" \t\n".to_vec());
        self.set_default("PS1", b"$ ");
        self.set_default("PS2", b"> ");
        self.set_default("PS4", b"+ ");
        self.set_var_unchecked("OPTIND", b"1".to_vec());

        let ppid = unsafe { libc::getppid() };
        self.set_var_unchecked("PPID", ppid.to_string().into_bytes());

        // Keep PWD only if it's correct.
        let mut pwd_ok = false;
        if let Some(pwd) = self.get_var("PWD") {
            pwd_ok = crate::builtins::cd::is_same_dir(pwd, b".");
        }

        if !pwd_ok {
            if let Ok(cwd) = std::env::current_dir() {
                let cwd = cwd.as_os_str().as_bytes().to_vec();
                self.set_var_unchecked("PWD", cwd);
                self.export_var("PWD");
            }
        }

        if let Ok(exe) = std::env::current_exe() {
            self.self_exe = exe.as_os_str().as_bytes().to_vec();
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
        Some(String::from_utf8_lossy(value).into_owned())
    }

    /// Sets a variable. Fails if it's read-only.
    pub fn set_var(&mut self, name: &str, value: Vec<u8>) -> Result<(), String> {
        if let Some(var) = self.vars.get(name)
            && var.readonly
        {
            return Err(format!("{}: is read only", name));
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

    pub fn unset_var(&mut self, name: &str) -> Result<(), String> {
        if let Some(var) = self.vars.get(name)
            && var.readonly
        {
            return Err(format!("{}: is read only", name));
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

        for (name, saved) in scope.into_iter().rev() {
            match saved {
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
    pub fn get_param(&self, name: &str) -> Option<Vec<u8>> {
        let value = match name {
            "?" => self.status.to_string().into_bytes(),
            "$" => self.pid.to_string().into_bytes(),
            "#" => self.args.len().to_string().into_bytes(),
            "-" => self.flags().into_bytes(),
            "!" => self.last_bg?.to_string().into_bytes(),
            "0" => self.arg0.clone(),
            "@" | "*" => {
                if self.args.is_empty() {
                    return None;
                }

                self.args.join(&b' ')
            }
            _ if name.as_bytes()[0].is_ascii_digit() => {
                let Ok(index) = name.parse::<usize>() else {
                    return None;
                };

                if index == 0 {
                    return Some(self.arg0.clone());
                }

                self.args.get(index - 1)?.clone()
            }
            _ => self.get_var(name)?.to_vec(),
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

    pub fn ifs(&self) -> Vec<u8> {
        match self.get_var("IFS") {
            Some(ifs) => ifs.to_vec(),
            None => b" \t\n".to_vec(),
        }
    }
}
