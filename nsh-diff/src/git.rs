//! Reads from and writes to a Git repository by running `git`.
use std::collections::BTreeMap;
use std::collections::HashMap;
use std::ffi::OsStr;
use std::ffi::OsString;
use std::fmt;
use std::fs;
use std::io;
use std::io::BufReader;
use std::os::unix::ffi::OsStrExt;
use std::path::Path;
use std::path::PathBuf;
use std::process;
use std::process::Child;
use std::process::ChildStdin;
use std::process::ChildStdout;
use std::process::Command;
use std::process::Stdio;

use crate::file::Entry;
use crate::file::File;
use crate::file::Target;
use crate::file::Version;

/// The file mode of submodules.
const SUBMODULE_MODE: &str = "160000";

pub enum Error {
    Io(io::Error),
    /// Git failed with this message.
    Git(String),
    /// Git printed something we don't understand.
    UnexpectedOutput,
    /// Someone else has updated the index.
    IndexChanged,
}

impl From<io::Error> for Error {
    fn from(err: io::Error) -> Error {
        Error::Io(err)
    }
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::Io(err) => write!(f, "cannot run git: {}", err),
            Error::Git(message) => write!(f, "{}", message),
            Error::UnexpectedOutput => write!(f, "unexpected output from git"),
            Error::IndexChanged => write!(f, "The index was changed by others. Press R to reload"),
        }
    }
}

/// A line in the output of `git diff --raw`.
struct RawChange {
    old: Entry,
    new_mode: String,
    status: u8,
}

/// The result of loading a repository.
pub struct Changes {
    pub files: Vec<File>,
    /// The number of files with conflicts, which we don't show.
    pub num_unmerged: usize,
}

pub struct Git {
    root: PathBuf,
    index: PathBuf,
    pathspecs: Vec<OsString>,
}

impl Git {
    pub fn open(pathspecs: Vec<OsString>) -> Result<Git, Error> {
        let mut command = Command::new("git");
        command.args(["rev-parse", "--path-format=absolute"]);
        command.args(["--show-toplevel", "--git-path", "index"]);
        let output = run(command, b"")?;

        let lines = split(&output, b'\n');
        let (Some(root), Some(index)) = (lines.first(), lines.get(1)) else {
            return Err(Error::UnexpectedOutput);
        };

        Ok(Git {
            root: PathBuf::from(OsStr::from_bytes(root)),
            index: PathBuf::from(OsStr::from_bytes(index)),
            pathspecs,
        })
    }

    /// Prepares a command to run at the root of the repository.
    fn command(&self, args: &[&str]) -> Command {
        let mut command = Command::new("git");
        command.current_dir(&self.root).args(args);
        command
    }

    /// Reads all changes from HEAD to the working tree.
    pub fn load(&self) -> Result<Changes, Error> {
        let staged = self.raw_diff(true)?;
        let unstaged = self.raw_diff(false)?;

        // Look for files we don't support.
        let mut unmerged = BTreeMap::new();
        let mut paths = BTreeMap::new();
        for (path, change) in staged.iter().chain(&unstaged) {
            if change.status == b'U' {
                unmerged.insert(path, ());
            } else if change.old.mode != SUBMODULE_MODE && change.new_mode != SUBMODULE_MODE {
                paths.insert(path, ());
            }
        }

        for path in unmerged.keys() {
            paths.remove(path);
        }

        let mut changes = Changes {
            files: Vec::new(),
            num_unmerged: unmerged.len(),
        };

        if paths.is_empty() {
            return Ok(changes);
        }

        let mut unstaged_paths = Vec::new();
        for path in paths.keys() {
            if unstaged.contains_key(*path) {
                unstaged_paths.extend_from_slice(path);
                unstaged_paths.push(0);
            }
        }

        let index_entries = self.index_entries(&self.index, None)?;
        let work_entries = self.work_entries(&unstaged_paths)?;
        let mut objects = Objects::new(self.command(&["cat-file", "--batch"]))?;
        for path in paths.keys() {
            let index = index_entries.get(*path);
            let work = match unstaged.get(*path) {
                Some(_) => work_entries.get(*path),
                None => index,
            };

            let head = match (staged.get(*path), unstaged.get(*path)) {
                (Some(change), _) if change.status == b'A' => None,
                (Some(change), _) => Some(&change.old),
                // `git add -N` was used.
                (None, Some(change)) if change.status == b'A' => None,
                (None, _) => index,
            };

            changes.files.push(File::new(
                path.to_vec(),
                objects.version(head)?,
                objects.version(index)?,
                objects.version(work)?,
            ));
        }

        objects.finish()?;
        Ok(changes)
    }

    /// Lists the changed files, from HEAD to the index if `staged`, or from
    /// the index to the working tree.
    fn raw_diff(&self, staged: bool) -> Result<HashMap<Vec<u8>, RawChange>, Error> {
        // Run in the current directory because pathspecs are relative to it.
        let mut command = Command::new("git");
        command.args(["diff", "--raw", "-z", "--no-abbrev", "--no-renames"]);
        command.args(["--no-relative", "--no-ext-diff"]);
        if staged {
            command.arg("--cached");
        }

        command.arg("--").args(&self.pathspecs);
        let output = run(command, b"")?;

        // `:<old mode> <new mode> <old oid> <new oid> <status>\0<path>\0`
        let mut changes = HashMap::new();
        let mut fields = split(&output, 0).into_iter();
        while let (Some(info), Some(path)) = (fields.next(), fields.next()) {
            let info = String::from_utf8_lossy(info);
            let words: Vec<&str> = info.trim_start_matches(':').split(' ').collect();
            if words.len() != 5 || words[4].is_empty() {
                return Err(Error::UnexpectedOutput);
            }

            // Conflicted files may appear twice. Keep the `U` one.
            let status = words[4].as_bytes()[0];
            if changes.contains_key(path) && status != b'U' {
                continue;
            }

            let change = RawChange {
                old: Entry {
                    mode: words[0].to_string(),
                    oid: words[2].to_string(),
                },
                new_mode: words[1].to_string(),
                status,
            };
            changes.insert(path.to_vec(), change);
        }

        Ok(changes)
    }

    /// Lists the entries in an index file. Only for `path` if specified.
    fn index_entries(
        &self,
        index: &Path,
        path: Option<&[u8]>,
    ) -> Result<HashMap<Vec<u8>, Entry>, Error> {
        let mut command = self.command(&["--literal-pathspecs", "ls-files", "--stage", "-z"]);
        command.env("GIT_INDEX_FILE", index);
        if let Some(path) = path {
            command.arg("--").arg(OsStr::from_bytes(path));
        }

        // `<mode> <oid> <stage>\t<path>\0`
        let output = run(command, b"")?;
        let mut entries = HashMap::new();
        for line in split(&output, 0) {
            if line.is_empty() {
                continue;
            }

            // The path may have tabs too.
            let info = split(line, b'\t')[0];
            let path = &line[line.len().min(info.len() + 1)..];
            let info = String::from_utf8_lossy(info);
            let words: Vec<&str> = info.split(' ').collect();
            if words.len() != 3 {
                return Err(Error::UnexpectedOutput);
            }

            let entry = Entry {
                mode: words[0].to_string(),
                oid: words[1].to_string(),
            };
            entries.insert(path.to_vec(), entry);
        }

        Ok(entries)
    }

    /// Returns what the index would have if we stage the whole files.
    ///
    /// Let git do it in a copy of the index. Files may have to be converted
    /// (e.g. newlines), and it depends on the index too.
    fn work_entries(&self, paths: &[u8]) -> Result<HashMap<Vec<u8>, Entry>, Error> {
        if paths.is_empty() {
            return Ok(HashMap::new());
        }

        let mut path = self.index.clone().into_os_string();
        path.push(format!(".nsh-diff.{}", process::id()));
        let copy = TempFile {
            path: PathBuf::from(path),
        };
        fs::copy(&self.index, &copy.path)?;

        let mut command = self.command(&["update-index", "--remove", "-z", "--stdin"]);
        command.env("GIT_INDEX_FILE", &copy.path);
        run(command, paths)?;
        self.index_entries(&copy.path, None)
    }

    /// Updates the index to have the staged changes in the file.
    pub fn write(&self, file: &mut File) -> Result<(), Error> {
        // Do not discard changes made by others.
        let entries = self.index_entries(&self.index, Some(&file.path))?;
        if entries.get(&file.path) != file.index.as_ref() {
            return Err(Error::IndexChanged);
        }

        let entry = match file.target() {
            Target::Base => file.base.clone(),
            Target::Work => file.work.clone(),
            Target::Partial { mode, content } => {
                let command = self.command(&["hash-object", "-w", "--stdin"]);
                let output = run(command, &content)?;
                Some(Entry {
                    mode,
                    oid: String::from_utf8_lossy(output.trim_ascii()).into_owned(),
                })
            }
        };

        // Mode 0 removes the entry.
        let mut input = match (&entry, &file.index) {
            (Some(entry), _) => format!("{} {} 0\t", entry.mode, entry.oid).into_bytes(),
            (None, Some(index)) => format!("0 {} 0\t", "0".repeat(index.oid.len())).into_bytes(),
            (None, None) => return Ok(()),
        };
        input.extend_from_slice(&file.path);
        input.push(0);
        run(
            self.command(&["update-index", "-z", "--index-info"]),
            &input,
        )?;
        file.index = entry;

        // Keep a new file in the list of changes even if nothing is staged.
        if file.base.is_none() && file.index.is_none() {
            let mut command = self.command(&["--literal-pathspecs", "add", "-N", "-f", "--"]);
            command.arg(OsStr::from_bytes(&file.path));
            run(command, b"")?;
            let mut entries = self.index_entries(&self.index, Some(&file.path))?;
            file.index = entries.remove(&file.path);
        }

        Ok(())
    }
}

/// A file deleted when it is dropped.
struct TempFile {
    path: PathBuf,
}

impl Drop for TempFile {
    fn drop(&mut self) {
        let _ = fs::remove_file(&self.path);
    }
}

/// Reads objects with `git cat-file --batch`.
struct Objects {
    child: Child,
    stdin: ChildStdin,
    stdout: BufReader<ChildStdout>,
}

impl Objects {
    fn new(mut command: Command) -> Result<Objects, Error> {
        let mut child = command
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()?;
        let (Some(stdin), Some(stdout)) = (child.stdin.take(), child.stdout.take()) else {
            return Err(Error::UnexpectedOutput);
        };

        Ok(Objects {
            child,
            stdin,
            stdout: BufReader::new(stdout),
        })
    }

    fn version(&mut self, entry: Option<&Entry>) -> Result<Option<Version>, Error> {
        use std::io::BufRead;
        use std::io::Read;
        use std::io::Write;

        let Some(entry) = entry else {
            return Ok(None);
        };

        writeln!(self.stdin, "{}", entry.oid)?;

        // `<oid> <type> <size>\n<content>\n`
        let mut header = String::new();
        self.stdout.read_line(&mut header)?;
        let Some(size) = header.trim_end().split(' ').nth(2) else {
            return Err(Error::Git(format!("cannot read {}", header.trim_end())));
        };

        let Ok(size) = size.parse::<usize>() else {
            return Err(Error::UnexpectedOutput);
        };

        let mut content = vec![0; size + 1];
        self.stdout.read_exact(&mut content)?;
        content.pop();
        Ok(Some(Version {
            entry: entry.clone(),
            content,
        }))
    }

    fn finish(mut self) -> Result<(), Error> {
        drop(self.stdin);
        self.child.wait()?;
        Ok(())
    }
}

/// Splits bytes by a separator.
fn split(bytes: &[u8], separator: u8) -> Vec<&[u8]> {
    let mut pieces = Vec::new();
    let mut start = 0;
    for (i, byte) in bytes.iter().enumerate() {
        if *byte == separator {
            pieces.push(&bytes[start..i]);
            start = i + 1;
        }
    }

    pieces.push(&bytes[start..]);
    pieces
}

/// Runs a command and returns its stdout.
fn run(mut command: Command, input: &[u8]) -> Result<Vec<u8>, Error> {
    use std::io::Write;

    let mut child = command
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()?;

    // Closes stdin at the end of the block.
    let mut written = Ok(());
    if let Some(mut stdin) = child.stdin.take() {
        written = stdin.write_all(input);
    }

    // If git failed, its message is better than a broken pipe.
    let output = child.wait_with_output()?;
    if !output.status.success() {
        let message = String::from_utf8_lossy(&output.stderr);
        return Err(Error::Git(message.trim().to_string()));
    }

    written?;
    Ok(output.stdout)
}
