//! Command history shared by all nsh processes through a file.
//!
//! Each line of the file is an entry:
//! `time \t duration_ms \t exit \t cwd \t command`.
//! Backslashes, tabs, and newlines in the cwd and the command are escaped
//! as `\\`, `\t`, and `\n`.
//!
//! Entries are appended under an exclusive `flock` so that concurrent shells
//! never interleave them. Each process remembers how many bytes of the file
//! it has read, and reads only what other processes appended since then.
use std::fs::File;
use std::fs::OpenOptions;
use std::io;
use std::io::Read;
use std::io::Seek;
use std::io::SeekFrom;
use std::io::Write;
use std::os::fd::AsRawFd;
use std::os::unix::fs::OpenOptionsExt;
use std::path::PathBuf;
use std::str;
use std::time::SystemTime;
use std::time::UNIX_EPOCH;

#[derive(Debug, Clone, PartialEq)]
pub struct Entry {
    /// When the command started, in seconds since the Unix epoch.
    pub time: u64,
    pub duration_ms: u64,
    pub exit: i32,
    /// The directory the command started in.
    pub cwd: Vec<u8>,
    pub command: Vec<u8>,
}

impl Entry {
    /// The line editor can show only commands of one line.
    pub fn is_single_line(&self) -> bool {
        !self.command.contains(&b'\n')
    }
}

pub struct History {
    /// The history file. Without one, entries are kept only in memory.
    path: Option<PathBuf>,
    /// Entries from the oldest.
    entries: Vec<Entry>,
    /// How many bytes of the file have been read into `entries`.
    loaded: u64,
}

/// Returns the current time in seconds since the Unix epoch.
pub fn now() -> u64 {
    match SystemTime::now().duration_since(UNIX_EPOCH) {
        Ok(duration) => duration.as_secs(),
        Err(_) => 0,
    }
}

impl Default for History {
    fn default() -> History {
        History::new(None)
    }
}

impl History {
    pub fn new(path: Option<PathBuf>) -> History {
        History {
            path,
            entries: Vec::new(),
            loaded: 0,
        }
    }

    pub fn entries(&self) -> &[Entry] {
        &self.entries
    }

    /// Reads the entries other processes appended to the file.
    pub fn sync(&mut self) {
        let Some(path) = &self.path else {
            return;
        };

        // A missing or unreadable file just means no history yet.
        let Ok(mut file) = File::open(path) else {
            return;
        };

        let _ = self.read_new(&mut file);
    }

    /// Adds an entry to the end, and appends it to the file.
    pub fn add(&mut self, entry: Entry) {
        if self.append(&entry).is_err() {
            // Keep it at least in this process.
            self.entries.push(entry);
        }
    }

    fn append(&mut self, entry: &Entry) -> io::Result<()> {
        let Some(path) = &self.path else {
            return Err(io::ErrorKind::NotFound.into());
        };

        let mut file = OpenOptions::new()
            .read(true)
            .append(true)
            .create(true)
            .mode(0o600)
            .open(path)?;

        // Released when the file is closed.
        if unsafe { libc::flock(file.as_raw_fd(), libc::LOCK_EX) } != 0 {
            return Err(io::Error::last_os_error());
        }

        // Read others' entries first so that the order matches the file.
        let len = self.read_new(&mut file)?;

        // A process which died while writing may have left a partial line.
        let mut bytes = Vec::new();
        if len > self.loaded {
            bytes.push(b'\n');
        }

        serialize(&mut bytes, entry);
        file.write_all(&bytes)?;
        self.loaded = len + bytes.len() as u64;
        self.entries.push(entry.clone());
        Ok(())
    }

    /// Reads the complete lines after `loaded`. Returns the file size.
    fn read_new(&mut self, file: &mut File) -> io::Result<u64> {
        let len = file.metadata()?.len();

        // The file was truncated or replaced: start over.
        if len < self.loaded {
            self.entries.clear();
            self.loaded = 0;
        }

        if len == self.loaded {
            return Ok(len);
        }

        file.seek(SeekFrom::Start(self.loaded))?;
        let mut bytes = Vec::new();
        file.read_to_end(&mut bytes)?;

        // A partial last line is left for later: it is still being written.
        let mut start = 0;
        for i in 0..bytes.len() {
            if bytes[i] != b'\n' {
                continue;
            }

            if let Some(entry) = parse(&bytes[start..i]) {
                self.entries.push(entry);
            }

            start = i + 1;
        }

        self.loaded += start as u64;
        Ok(len)
    }
}

fn serialize(out: &mut Vec<u8>, entry: &Entry) {
    let head = format!("{}\t{}\t{}\t", entry.time, entry.duration_ms, entry.exit);
    out.extend_from_slice(head.as_bytes());
    escape(out, &entry.cwd);
    out.push(b'\t');
    escape(out, &entry.command);
    out.push(b'\n');
}

fn escape(out: &mut Vec<u8>, text: &[u8]) {
    for &byte in text {
        match byte {
            b'\\' => out.extend_from_slice(b"\\\\"),
            b'\t' => out.extend_from_slice(b"\\t"),
            b'\n' => out.extend_from_slice(b"\\n"),
            _ => out.push(byte),
        }
    }
}

fn unescape(text: &[u8]) -> Vec<u8> {
    let mut out = Vec::new();
    let mut i = 0;
    while i < text.len() {
        if text[i] != b'\\' || i + 1 == text.len() {
            out.push(text[i]);
            i += 1;
            continue;
        }

        match text[i + 1] {
            b't' => out.push(b'\t'),
            b'n' => out.push(b'\n'),
            other => out.push(other),
        }

        i += 2;
    }

    out
}

/// Parses a line without its newline. Returns None if it is malformed.
fn parse(line: &[u8]) -> Option<Entry> {
    // Split at the first four tabs. The escaped command has no tab.
    let mut fields: Vec<&[u8]> = Vec::new();
    let mut start = 0;
    for i in 0..line.len() {
        if line[i] == b'\t' && fields.len() < 4 {
            fields.push(&line[start..i]);
            start = i + 1;
        }
    }

    fields.push(&line[start..]);

    // A tab left in the command means the line has more fields than ours.
    if fields.len() != 5 || fields[4].contains(&b'\t') {
        return None;
    }

    Some(Entry {
        time: str::from_utf8(fields[0]).ok()?.parse().ok()?,
        duration_ms: str::from_utf8(fields[1]).ok()?.parse().ok()?,
        exit: str::from_utf8(fields[2]).ok()?.parse().ok()?,
        cwd: unescape(fields[3]),
        command: unescape(fields[4]),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn entry(command: &str) -> Entry {
        Entry {
            time: 100,
            duration_ms: 7,
            exit: 1,
            cwd: b"/tmp/a\tb".to_vec(),
            command: command.as_bytes().to_vec(),
        }
    }

    fn temp_path(name: &str) -> PathBuf {
        let path = std::env::temp_dir().join(format!("nsh-history-{}-{}", std::process::id(), name));
        let _ = std::fs::remove_file(&path);
        path
    }

    #[test]
    fn round_trips_special_characters() {
        let original = entry("echo 'a\tb'\\\nls\\");
        let mut bytes = Vec::new();
        serialize(&mut bytes, &original);
        assert_eq!(bytes.iter().filter(|b| **b == b'\n').count(), 1);
        assert_eq!(parse(&bytes[..bytes.len() - 1]), Some(original));
    }

    #[test]
    fn malformed_lines_are_rejected() {
        assert_eq!(parse(b"garbage"), None);
        assert_eq!(parse(b"x\t1\t0\t/\tls"), None);

        // A line with an extra field, e.g. of an older format.
        assert_eq!(parse(b"1\t2\t0\tid\t/\tls"), None);
    }

    #[test]
    fn shells_share_entries_through_the_file() {
        let path = temp_path("shared");
        let mut a = History::new(Some(path.clone()));
        let mut b = History::new(Some(path.clone()));
        a.add(entry("one"));
        b.add(entry("two"));
        a.add(entry("three"));

        // Each sees everything, in the order of the file.
        b.sync();
        a.sync();
        for history in [&a, &b] {
            let entries = history.entries();
            assert_eq!(entries.len(), 3);
            assert_eq!(entries[0].command, b"one");
            assert_eq!(entries[1].command, b"two");
            assert_eq!(entries[2].command, b"three");
        }

        let _ = std::fs::remove_file(&path);
    }

    #[test]
    fn a_partial_line_is_waited_for_and_survived() {
        let path = temp_path("partial");
        let mut a = History::new(Some(path.clone()));
        a.add(entry("one"));

        // Another process died after writing half a line.
        let mut file = OpenOptions::new().append(true).open(&path).unwrap();
        file.write_all(b"12\t3\t0\t/").unwrap();

        let mut b = History::new(Some(path.clone()));
        b.sync();
        assert_eq!(b.entries().len(), 1);

        b.add(entry("two"));
        let mut c = History::new(Some(path.clone()));
        c.sync();
        assert_eq!(c.entries().len(), 2);
        assert_eq!(c.entries()[1].command, b"two");

        let _ = std::fs::remove_file(&path);
    }

    #[test]
    fn without_a_file_entries_stay_in_memory() {
        let mut history = History::new(None);
        history.add(entry("one"));
        assert_eq!(history.entries().len(), 1);
    }
}
