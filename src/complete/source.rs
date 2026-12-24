//! Candidate sources: where the candidate names come from, and which source
//! completes which word.
use std::ffi::OsStr;
use std::fs;
use std::os::unix::ffi::OsStrExt;
use std::path::PathBuf;

use crate::complete::Candidate;
use crate::complete::Env;
use crate::complete::Suffix;
use crate::complete::context::Context;
use crate::complete::context::Position;
use crate::io;
use crate::process;

/// A way to produce candidates.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Source {
    /// Builtins, functions, aliases and executables in PATH.
    Commands,
    /// Files and directories.
    Files,
    /// Directories only.
    Dirs,
    /// Shell variable names.
    Variables,
}

impl Source {
    /// Returns the source for the word being typed, or None if there is
    /// nothing to complete.
    pub fn new(ctx: &Context) -> Option<Source> {
        match ctx.position {
            // A name with a slash is a path, not something in PATH.
            Position::Command if ctx.dir.is_empty() => Some(Source::Commands),
            Position::Argument if ctx.is_cd_operand() => Some(Source::Dirs),
            Position::Command | Position::Argument | Position::RedirectTarget => Some(Source::Files),
            Position::Variable { .. } => Some(Source::Variables),
            Position::Unsupported => None,
        }
    }

    /// Returns the candidates, in no particular order.
    pub fn candidates(self, ctx: &Context, env: &Env) -> Vec<Candidate> {
        match self {
            Source::Commands => list_commands(ctx, env),
            Source::Files => list_files(ctx, env, false),
            Source::Dirs => list_files(ctx, env, true),
            Source::Variables => list_variables(ctx, env),
        }
    }
}

/// Builtins, functions, aliases and executables in PATH.
fn list_commands(ctx: &Context, env: &Env) -> Vec<Candidate> {
    let mut candidates = Vec::new();
    add_names(&mut candidates, &env.command_names(), &ctx.prefix, Suffix::Space);

    for dir in io::split(&env.path, b':') {
        for (name, path) in read_dir(dir, &ctx.prefix) {
            if process::is_executable_file(path.as_os_str().as_bytes()) {
                candidates.push(Candidate {
                    value: name,
                    suffix: Suffix::Space,
                });
            }
        }
    }

    candidates
}

/// Files and directories in the directory typed so far.
fn list_files(ctx: &Context, env: &Env, dirs_only: bool) -> Vec<Candidate> {
    // Expand the tilde.
    let mut dir = ctx.dir.clone().into_bytes();
    if ctx.tilde
        && let Some(home) = &env.home
    {
        dir.splice(..1, home.iter().copied());
    }

    let mut candidates = Vec::new();
    for (name, path) in read_dir(&dir, &ctx.prefix) {
        // Hidden files are listed only if the user asks for them.
        if name.starts_with('.') && !ctx.prefix.starts_with('.') {
            continue;
        }

        // This follows symlinks: a link to a directory is a directory.
        let is_dir = path.is_dir();
        if dirs_only && !is_dir {
            continue;
        }

        let suffix = if is_dir { Suffix::Slash } else { Suffix::Space };
        candidates.push(Candidate { value: name, suffix });
    }

    candidates
}

/// Variable names after `$` or `${`.
fn list_variables(ctx: &Context, env: &Env) -> Vec<Candidate> {
    let suffix = match ctx.position {
        Position::Variable { braced: true } => Suffix::Brace,
        _ => Suffix::None,
    };

    let mut candidates = Vec::new();
    add_names(&mut candidates, &env.vars, &ctx.prefix, suffix);
    candidates
}

/// Adds the names that start with `prefix` to `candidates`.
fn add_names(candidates: &mut Vec<Candidate>, names: &[String], prefix: &str, suffix: Suffix) {
    for name in names {
        if name.starts_with(prefix) {
            candidates.push(Candidate {
                value: name.clone(),
                suffix,
            });
        }
    }
}

/// Returns the names in the directory `dir` that start with `prefix`, with
/// their paths. An empty `dir` is the current directory.
fn read_dir(dir: &[u8], prefix: &str) -> Vec<(String, PathBuf)> {
    let dir = if dir.is_empty() { b"." } else { dir };
    let Ok(entries) = fs::read_dir(OsStr::from_bytes(dir)) else {
        return Vec::new();
    };

    let mut list = Vec::new();
    for entry in entries {
        let Ok(entry) = entry else {
            continue;
        };

        let file_name = entry.file_name();
        let Some(name) = file_name.to_str() else {
            continue;
        };

        if name.starts_with(prefix) && is_plain_name(name) {
            list.push((name.to_string(), entry.path()));
        }
    }

    list
}

/// Returns false for names we do not offer: those with control characters
/// (e.g. a newline) cannot be inserted into the line safely.
fn is_plain_name(name: &str) -> bool {
    for c in name.chars() {
        if c.is_control() {
            return false;
        }
    }

    true
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeMap;
    use std::fs;
    use std::os::unix::fs::PermissionsExt;
    use std::process;
    use std::rc::Rc;

    use super::*;
    use crate::lexer::Aliases;

    /// A directory removed on drop.
    struct TempDir(PathBuf);

    impl TempDir {
        fn new(name: &str) -> TempDir {
            let path = std::env::temp_dir().join(format!("nsh-complete-{}-{}", process::id(), name));
            let _ = fs::remove_dir_all(&path);
            fs::create_dir_all(&path).unwrap();
            TempDir(path)
        }

        fn file(&self, name: &str, mode: u32) {
            let path = self.0.join(name);
            fs::write(&path, b"").unwrap();
            fs::set_permissions(&path, fs::Permissions::from_mode(mode)).unwrap();
        }

        fn dir(&self, name: &str) {
            fs::create_dir_all(self.0.join(name)).unwrap();
        }

        fn text(&self) -> String {
            self.0.to_str().unwrap().to_string()
        }
    }

    impl Drop for TempDir {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    fn run_on(source: Source, line: &str, env: &Env) -> Vec<(String, Suffix)> {
        let chars: Vec<char> = line.chars().collect();
        let ctx = Context::new(&chars, chars.len(), &env.aliases);
        let mut out = source.candidates(&ctx, env);
        out.sort_by(|a, b| a.value.cmp(&b.value));

        let mut result = Vec::new();
        for c in out {
            result.push((c.value, c.suffix));
        }

        result
    }

    #[test]
    fn files_and_directories() {
        let tmp = TempDir::new("files");
        tmp.file("alpha.txt", 0o644);
        tmp.file("beta.txt", 0o644);
        tmp.file(".hidden", 0o644);
        tmp.dir("alpine");

        let env = Env::default();
        let line = format!("ls {}/al", tmp.text());
        assert_eq!(
            run_on(Source::Files, &line, &env),
            [("alpha.txt".to_string(), Suffix::Space), ("alpine".to_string(), Suffix::Slash)]
        );

        let line = format!("ls {}/", tmp.text());
        let names = run_on(Source::Files, &line, &env);
        assert_eq!(names.len(), 3, "hidden files are not listed: {:?}", names);

        let line = format!("ls {}/.", tmp.text());
        assert_eq!(run_on(Source::Files, &line, &env), [(".hidden".to_string(), Suffix::Space)]);

        let line = format!("cd {}/", tmp.text());
        assert_eq!(run_on(Source::Dirs, &line, &env), [("alpine".to_string(), Suffix::Slash)]);
    }

    #[test]
    fn tilde_is_expanded_for_listing() {
        let tmp = TempDir::new("tilde");
        tmp.file("note", 0o644);

        let env = Env {
            home: Some(tmp.text().into_bytes()),
            ..Env::default()
        };
        assert_eq!(run_on(Source::Files, "cat ~/no", &env), [("note".to_string(), Suffix::Space)]);

        // A quoted tilde is an ordinary character.
        assert_eq!(run_on(Source::Files, "cat \"~/no", &env), []);
    }

    #[test]
    fn commands_come_from_every_source() {
        let tmp = TempDir::new("commands");
        tmp.file("mytool", 0o755);
        tmp.file("mydata", 0o644);
        tmp.dir("mydir");

        let env = Env {
            path: format!("/nonexistent:{}", tmp.text()).into_bytes(),
            builtins: vec!["mybuiltin".to_string(), "other".to_string()],
            functions: vec!["myfunc".to_string()],
            aliases: Rc::new(BTreeMap::from([("myalias".to_string(), b"echo".to_vec())])),
            ..Env::default()
        };

        assert_eq!(
            run_on(Source::Commands, "my", &env),
            [
                ("myalias".to_string(), Suffix::Space),
                ("mybuiltin".to_string(), Suffix::Space),
                ("myfunc".to_string(), Suffix::Space),
                ("mytool".to_string(), Suffix::Space),
            ]
        );
    }

    #[test]
    fn variables_get_a_closing_brace_when_braced() {
        let env = Env {
            vars: vec!["HOME".to_string(), "HOSTNAME".to_string(), "PATH".to_string()],
            ..Env::default()
        };

        let chars: Vec<char> = "echo ${HO".chars().collect();
        let ctx = Context::new(&chars, chars.len(), &env.aliases);
        let out = Source::Variables.candidates(&ctx, &env);
        assert_eq!(out.len(), 2);
        assert_eq!(out[0].suffix, Suffix::Brace);

        let chars: Vec<char> = "echo $HO".chars().collect();
        let ctx = Context::new(&chars, chars.len(), &env.aliases);
        let out = Source::Variables.candidates(&ctx, &env);
        assert_eq!(out[0].suffix, Suffix::None);
    }

    fn source(text: &str) -> Option<Source> {
        let line: Vec<char> = text.chars().collect();
        Source::new(&Context::new(&line, line.len(), &Aliases::default()))
    }

    #[test]
    fn by_position() {
        assert_eq!(source("ec"), Some(Source::Commands));
        assert_eq!(source("./ec"), Some(Source::Files));
        assert_eq!(source("echo "), Some(Source::Files));
        assert_eq!(source("echo $HO"), Some(Source::Variables));
        assert_eq!(source("echo > "), Some(Source::Files));
        assert_eq!(source("echo \"a\"b"), None);
    }

    #[test]
    fn cd_takes_a_directory() {
        assert_eq!(source("cd "), Some(Source::Dirs));
        assert_eq!(source("cd src/"), Some(Source::Dirs));

        // Options come before the directory.
        assert_eq!(source("cd -P "), Some(Source::Dirs));

        // Only the first argument.
        assert_eq!(source("cd src "), Some(Source::Files));
    }
}
