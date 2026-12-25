//! A changed file, and which of its changes are staged.
//!
//! We show the changes from HEAD to the working tree. The content of the index
//! is HEAD plus the staged ones, so staging a line is just building the
//! content again. There are no patches to apply.
use std::collections::HashMap;
use std::ops::Range;

use crate::diff;
use crate::diff::Change;
use crate::text::Text;
use crate::words;

/// The number of unchanged lines to show around changes.
const CONTEXT_LINES: usize = 3;

/// Git looks for a NUL in this many bytes to tell if a file is binary.
const BINARY_CHECK_LEN: usize = 8000;

/// Larger files are handled as binary files.
const MAX_TEXT_LEN: usize = 32 * 1024 * 1024;

/// Give up finding staged lines if there are more possibilities than this.
const MAX_STATES: usize = 2000;

/// What the index has for a path.
#[derive(Debug, Clone, PartialEq)]
pub struct Entry {
    pub mode: String,
    pub oid: String,
}

/// A file in HEAD, in the index, or in the working tree.
#[derive(Clone)]
pub struct Version {
    pub entry: Entry,
    pub content: Vec<u8>,
}

impl Version {
    /// Whether we can show it line by line.
    fn is_text(&self) -> bool {
        let head = &self.content[..self.content.len().min(BINARY_CHECK_LEN)];
        self.content.len() <= MAX_TEXT_LEN && !head.contains(&0)
    }

    fn is_symlink(&self) -> bool {
        self.entry.mode == "120000"
    }
}

/// Lines in the order they appear in the index. Each has a line number.
#[derive(Debug, Clone, Copy, PartialEq)]
enum Item {
    Keep(usize),
    /// In the index unless it is staged.
    Delete(usize),
    /// In the index only if it is staged.
    Insert(usize),
}

/// A change which is not about lines.
#[derive(Debug, Clone, Copy, PartialEq)]
enum Special {
    None,
    /// The file became executable, or the opposite.
    Mode,
    /// The whole file, because it has no lines to show.
    Whole,
}

/// What to write into the index.
pub enum Target {
    /// Nothing is staged.
    Base,
    /// Everything is staged.
    Work,
    Partial {
        mode: String,
        content: Vec<u8>,
    },
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum RowKind {
    File,
    Special,
    /// Comes where unchanged lines are skipped.
    Heading,
    Context,
    Delete,
    Insert,
    /// Comes after each file.
    Separator,
}

/// A row on the screen.
#[derive(Debug, Clone, Copy)]
pub struct Row {
    pub kind: RowKind,
    /// The index of the file.
    pub file: usize,
    /// The old line number for `Delete`, or the new one otherwise.
    pub line: usize,
}

/// Which changes are staged.
#[derive(Clone)]
pub struct Staged {
    special: bool,
    /// For each line. Unchanged lines are always false.
    old: Vec<bool>,
    new: Vec<bool>,
}

pub struct File {
    pub path: Vec<u8>,
    /// What the changes are from: HEAD, or the index if `has_other_staged`.
    pub base: Option<Entry>,
    /// What we believe the index has now.
    pub index: Option<Entry>,
    pub work: Option<Entry>,
    /// The index has changes in neither HEAD nor the working tree.
    pub has_other_staged: bool,
    old: Text,
    new: Text,
    changes: Vec<Change>,
    items: Vec<Item>,
    special: Special,
    pub staged: Staged,
    /// The changed words in modified lines.
    old_words: HashMap<usize, Vec<Range<usize>>>,
    new_words: HashMap<usize, Vec<Range<usize>>>,
}

impl File {
    pub fn new(
        path: Vec<u8>,
        head: Option<Version>,
        index: Option<Version>,
        work: Option<Version>,
    ) -> File {
        let mut file = File::build(path, &head, &index, &work);
        if file.restore_staged(&index) {
            return file;
        }

        // The staged content was edited again. Show the changes since then.
        file = File::build(file.path, &index, &index, &work);
        file.has_other_staged = true;
        file
    }

    /// Compares two versions, with nothing staged.
    fn build(
        path: Vec<u8>,
        base: &Option<Version>,
        index: &Option<Version>,
        work: &Option<Version>,
    ) -> File {
        let mut old = Vec::new();
        let mut new = Vec::new();
        let mut is_text = true;
        let mut special = Special::None;
        for (version, content) in [(base, &mut old), (work, &mut new)] {
            if let Some(version) = version {
                is_text = is_text && version.is_text();
                content.extend_from_slice(&version.content);
            }
        }

        match (base, work) {
            (Some(base), Some(work)) => {
                if base.is_symlink() != work.is_symlink() {
                    is_text = false;
                } else if base.entry.mode != work.entry.mode {
                    special = Special::Mode;
                }
            }
            // An empty file was added or deleted.
            _ if old == new => is_text = false,
            _ => {}
        }

        if !is_text {
            special = Special::Whole;
            old.clear();
            new.clear();
        }

        let old = Text::new(old);
        let new = Text::new(new);
        let mut file = File {
            path,
            base: entry_of(base),
            index: entry_of(index),
            work: entry_of(work),
            has_other_staged: false,
            changes: diff::diff(&old, &new),
            items: Vec::new(),
            special,
            staged: Staged {
                special: false,
                old: vec![false; old.len()],
                new: vec![false; new.len()],
            },
            old_words: HashMap::new(),
            new_words: HashMap::new(),
            old,
            new,
        };
        file.build_items();
        file
    }

    /// Decides the order of lines in the index.
    ///
    /// Modified lines are kept in place: if only the first one of two modified
    /// lines is staged, the new line must come before the second old line.
    fn build_items(&mut self) {
        let mut pos = 0;
        for i in 0..self.changes.len() {
            let change = self.changes[i];
            for i in pos..change.old_start {
                self.items.push(Item::Keep(i));
            }

            let mut old = change.old_start;
            let mut new = change.new_start;
            for pair in words::pair_lines(&change, &self.old, &self.new) {
                self.push_changed_lines(old..pair.old, new..pair.new);
                self.items.push(Item::Delete(pair.old));
                self.items.push(Item::Insert(pair.new));
                old = pair.old + 1;
                new = pair.new + 1;
                self.old_words.insert(pair.old, pair.old_words);
                self.new_words.insert(pair.new, pair.new_words);
            }

            self.push_changed_lines(old..change.old_end, new..change.new_end);
            pos = change.old_end;
        }

        for i in pos..self.old.len() {
            self.items.push(Item::Keep(i));
        }
    }

    /// Appends lines which are not modified ones: old lines come first.
    fn push_changed_lines(&mut self, old: Range<usize>, new: Range<usize>) {
        for i in old {
            self.items.push(Item::Delete(i));
        }

        for i in new {
            self.items.push(Item::Insert(i));
        }
    }

    /// Finds which changes are staged from what the index has. Returns false
    /// if it is not explained by staged changes.
    fn restore_staged(&mut self, index: &Option<Version>) -> bool {
        if self.index == self.base {
            return true;
        }

        if self.index == self.work {
            self.set_all_staged(true);
            return true;
        }

        let Some(index) = index else {
            return false;
        };

        // An intent-to-add entry (`git add -N`) is an empty file.
        if self.special == Special::Whole {
            return self.base.is_none() && index.content.is_empty();
        }

        if index.is_symlink() != (self.partial_mode() == "120000") {
            return false;
        }

        if self.special == Special::Mode && Some(&index.entry.mode) == mode_of(&self.work) {
            self.staged.special = true;
        }

        // A line may have gotten a newline in `content`. Prefer exact matches.
        let text = Text::new(index.content.clone());
        for exact in [true, false] {
            if self.match_staged(&text, exact) && self.content() == index.content {
                return true;
            }
        }

        false
    }

    /// Finds the staged lines which make `text`.
    ///
    /// This runs like a regex engine: track all the positions in `text` we can
    /// be at after each item, and then go back from the end.
    fn match_staged(&mut self, text: &Text, exact: bool) -> bool {
        let mut positions = vec![0];
        let mut history = Vec::new();
        for item in &self.items {
            // Pairs of the next position, and whether the line is in `text`.
            let mut nexts: Vec<(usize, bool)> = Vec::new();
            for position in &positions {
                let position = *position;
                let line = self.item_line(*item);
                let matched = position < text.len() && same_line(line, text.line(position), exact);
                if !matches!(item, Item::Keep(_)) {
                    match nexts.last_mut() {
                        // Two ways to get here. Prefer the unstaged one.
                        Some(last) if last.0 == position => {
                            last.1 = matches!(item, Item::Delete(_));
                        }
                        _ => nexts.push((position, false)),
                    }
                }

                if matched {
                    nexts.push((position + 1, true));
                }
            }

            if nexts.is_empty() || nexts.len() > MAX_STATES {
                return false;
            }

            positions.clear();
            for next in &nexts {
                positions.push(next.0);
            }

            history.push(nexts);
        }

        if positions.last() != Some(&text.len()) {
            return false;
        }

        // Go back from the end of the text.
        let mut position = text.len();
        for (i, nexts) in history.iter().enumerate().rev() {
            let mut present = false;
            for next in nexts {
                if next.0 == position {
                    present = next.1;
                }
            }

            match self.items[i] {
                Item::Keep(_) => {}
                Item::Delete(line) => self.staged.old[line] = !present,
                Item::Insert(line) => self.staged.new[line] = present,
            }

            if present {
                position -= 1;
            }
        }

        true
    }

    fn item_line(&self, item: Item) -> &[u8] {
        match item {
            Item::Keep(line) | Item::Delete(line) => self.old.line(line),
            Item::Insert(line) => self.new.line(line),
        }
    }

    /// Builds the content with only the staged lines changed.
    fn content(&self) -> Vec<u8> {
        let mut content = Vec::new();
        for item in &self.items {
            let present = match item {
                Item::Keep(_) => true,
                Item::Delete(line) => !self.staged.old[*line],
                Item::Insert(line) => self.staged.new[*line],
            };

            if !present {
                continue;
            }

            // The last line of a file may come in the middle.
            if !content.is_empty() && !content.ends_with(b"\n") {
                content.push(b'\n');
            }

            content.extend_from_slice(self.item_line(*item));
        }

        content
    }

    /// The file mode when a part of the changes is staged.
    fn partial_mode(&self) -> &str {
        let (first, second) = if self.staged.special {
            (&self.work, &self.base)
        } else {
            (&self.base, &self.work)
        };

        match (first, second) {
            (Some(entry), _) | (None, Some(entry)) => &entry.mode,
            (None, None) => "100644",
        }
    }

    /// Returns what the index should have.
    pub fn target(&self) -> Target {
        let (staged, total) = self.count_staged();
        if staged == 0 {
            return Target::Base;
        }

        if staged == total {
            return Target::Work;
        }

        Target::Partial {
            mode: self.partial_mode().to_string(),
            content: self.content(),
        }
    }

    /// Returns the number of staged changes and all changes.
    pub fn count_staged(&self) -> (usize, usize) {
        let mut staged = 0;
        for value in self.staged.old.iter().chain(&self.staged.new) {
            staged += *value as usize;
        }

        let (inserted, deleted) = self.count_lines();
        let mut total = inserted + deleted;
        if self.special != Special::None {
            staged += self.staged.special as usize;
            total += 1;
        }

        (staged, total)
    }

    /// Returns the number of inserted and deleted lines.
    pub fn count_lines(&self) -> (usize, usize) {
        let mut inserted = 0;
        let mut deleted = 0;
        for change in &self.changes {
            inserted += change.new_end - change.new_start;
            deleted += change.old_end - change.old_start;
        }

        (inserted, deleted)
    }

    /// Returns whether the change is staged, or None if it is not a change.
    pub fn is_staged(&self, row: &Row) -> Option<bool> {
        match row.kind {
            RowKind::Special => Some(self.staged.special),
            RowKind::Delete => Some(self.staged.old[row.line]),
            RowKind::Insert => Some(self.staged.new[row.line]),
            _ => None,
        }
    }

    pub fn set_staged(&mut self, row: &Row, staged: bool) {
        match row.kind {
            RowKind::Special => self.staged.special = staged,
            RowKind::Delete => self.staged.old[row.line] = staged,
            RowKind::Insert => self.staged.new[row.line] = staged,
            _ => {}
        }
    }

    fn set_all_staged(&mut self, staged: bool) {
        self.staged.special = staged && self.special != Special::None;
        for change in &self.changes {
            self.staged.old[change.old_start..change.old_end].fill(staged);
            self.staged.new[change.new_start..change.new_end].fill(staged);
        }
    }

    /// Returns the line for `Context`, `Delete`, and `Insert`.
    pub fn line(&self, row: &Row) -> &[u8] {
        match row.kind {
            RowKind::Delete => self.old.line(row.line),
            _ => self.new.line(row.line),
        }
    }

    /// Returns the byte ranges to highlight in the line.
    pub fn changed_words(&self, row: &Row) -> &[Range<usize>] {
        let words = match row.kind {
            RowKind::Delete => self.old_words.get(&row.line),
            RowKind::Insert => self.new_words.get(&row.line),
            _ => None,
        };

        match words {
            Some(words) => words,
            None => &[],
        }
    }

    pub fn last_line_number(&self) -> usize {
        self.old.len().max(self.new.len())
    }

    /// Describes the file if it is not just modified.
    pub fn status(&self) -> Option<&'static str> {
        match (&self.base, &self.work) {
            (None, _) => Some("new file"),
            (_, None) => Some("deleted"),
            _ => None,
        }
    }

    /// Whether it has no lines to show.
    pub fn is_whole(&self) -> bool {
        self.special == Special::Whole
    }

    /// Describes the change in the `Special` row.
    pub fn describe_special(&self) -> String {
        match (self.special, mode_of(&self.base), mode_of(&self.work)) {
            (Special::Mode, Some(old), Some(new)) => format!("mode {} -> {}", old, new),
            (_, Some(_), Some(_)) => "whole file (binary or another file type)".to_string(),
            _ => "whole file (binary or empty)".to_string(),
        }
    }

    /// Finds the line which tells what the next lines are in, like `fn main() {`.
    pub fn heading(&self, row: &Row) -> &[u8] {
        // Stop at some point not to be slow in large data files.
        for i in (row.line.saturating_sub(1000)..row.line).rev() {
            let line = self.new.line(i);
            if line[0].is_ascii_alphabetic() || line[0] == b'_' || line[0] == b'$' {
                return line.trim_ascii_end();
            }
        }

        b""
    }

    /// Appends the rows to show this file.
    pub fn push_rows(&self, file: usize, rows: &mut Vec<Row>) {
        let mut lines = vec![(RowKind::File, 0)];
        if self.special != Special::None {
            lines.push((RowKind::Special, 0));
        }

        // `pos` is the next new line to show.
        let mut pos = 0;
        for (i, change) in self.changes.iter().enumerate() {
            let start = change.new_start.saturating_sub(CONTEXT_LINES).max(pos);
            if i == 0 || start > pos {
                lines.push((RowKind::Heading, start));
            }

            for line in start..change.new_start {
                lines.push((RowKind::Context, line));
            }

            for line in change.old_start..change.old_end {
                lines.push((RowKind::Delete, line));
            }

            for line in change.new_start..change.new_end {
                lines.push((RowKind::Insert, line));
            }

            // Leave the lines before the next change to it.
            let mut end = (change.new_end + CONTEXT_LINES).min(self.new.len());
            if let Some(next) = self.changes.get(i + 1) {
                end = end.min(next.new_start);
            }

            for line in change.new_end..end {
                lines.push((RowKind::Context, line));
            }

            pos = end;
        }

        lines.push((RowKind::Separator, 0));
        for (kind, line) in lines {
            rows.push(Row { kind, file, line });
        }
    }
}

fn entry_of(version: &Option<Version>) -> Option<Entry> {
    match version {
        Some(version) => Some(version.entry.clone()),
        None => None,
    }
}

fn mode_of(entry: &Option<Entry>) -> Option<&String> {
    match entry {
        Some(entry) => Some(&entry.mode),
        None => None,
    }
}

/// Compares lines. Unless `exact`, `actual` may have an extra newline.
fn same_line(line: &[u8], actual: &[u8], exact: bool) -> bool {
    line == actual || (!exact && actual.strip_suffix(b"\n") == Some(line))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn version(mode: &str, content: &str) -> Option<Version> {
        Some(Version {
            entry: Entry {
                mode: mode.to_string(),
                // Not a real hash, but it is unique.
                oid: content.to_string(),
            },
            content: content.as_bytes().to_vec(),
        })
    }

    fn file(head: &str, index: &str, work: &str) -> File {
        File::new(
            b"file".to_vec(),
            version("100644", head),
            version("100644", index),
            version("100644", work),
        )
    }

    fn rows(file: &File) -> Vec<Row> {
        let mut rows = Vec::new();
        file.push_rows(0, &mut rows);
        rows
    }

    /// Stages the lines and returns the content of the index.
    fn stage(file: &mut File, lines: &[&str]) -> String {
        for row in rows(file) {
            let sign = match row.kind {
                RowKind::Delete => "-",
                RowKind::Insert => "+",
                _ => continue,
            };

            let text = String::from_utf8_lossy(file.line(&row)).into_owned();
            let text = format!("{}{}", sign, text.trim_end());
            file.set_staged(&row, lines.contains(&text.as_str()));
        }

        String::from_utf8(file.content()).unwrap()
    }

    /// A deterministic random number generator.
    struct Random(u32);

    impl Random {
        fn next(&mut self, max: usize) -> usize {
            self.0 = self.0.wrapping_mul(1664525).wrapping_add(1013904223);
            (self.0 >> 16) as usize % max
        }
    }

    #[test]
    fn stages_single_lines() {
        let mut file = file("a\nb\nc\n", "a\nb\nc\n", "a\nx\ny\nc\n");
        assert_eq!(stage(&mut file, &[]), "a\nb\nc\n");
        assert_eq!(stage(&mut file, &["-b"]), "a\nc\n");
        assert_eq!(stage(&mut file, &["+y"]), "a\nb\ny\nc\n");
        assert_eq!(stage(&mut file, &["-b", "+x", "+y"]), "a\nx\ny\nc\n");
    }

    #[test]
    fn keeps_modified_lines_in_place() {
        let old = "one(1);\ntwo(2);\n";
        let mut file = file(old, old, "one(9);\ntwo(8);\n");
        assert_eq!(
            stage(&mut file, &["-one(1);", "+one(9);"]),
            "one(9);\ntwo(2);\n"
        );
        assert_eq!(
            stage(&mut file, &["-two(2);", "+two(8);"]),
            "one(1);\ntwo(8);\n"
        );
    }

    #[test]
    fn adds_a_missing_newline_in_the_middle() {
        let mut file = file("a", "a", "a\nb");
        assert_eq!(stage(&mut file, &["+b"]), "a\nb");
    }

    #[test]
    fn finds_what_is_staged() {
        let file = file("a\nb\nc\n", "a\nb\nx\nc\n", "a\nx\ny\nc\n");
        assert!(!file.has_other_staged);
        assert_eq!(file.staged.old, [false, false, false]);
        assert_eq!(file.staged.new, [false, true, false, false]);
    }

    #[test]
    fn shows_changes_since_the_index_if_edited_again() {
        let file = file("a\n", "b\n", "c\n");
        assert!(file.has_other_staged);
        assert_eq!(file.base, file.index);
        assert_eq!(file.count_staged(), (0, 2));
    }

    #[test]
    fn mode_change_is_separate() {
        let base = version("100644", "a\n");
        let mut file = File::new(b"f".to_vec(), base.clone(), base, version("100755", "b\n"));
        assert_eq!(file.count_staged(), (0, 3));

        file.staged.special = true;
        let Target::Partial { mode, content } = file.target() else {
            panic!("not partial");
        };
        assert_eq!(mode, "100755");
        assert_eq!(content, b"a\n");
    }

    #[test]
    fn binary_files_have_no_lines() {
        let file = file("a\0\n", "a\0\n", "b\0\n");
        assert_eq!(file.count_staged(), (0, 1));
        assert_eq!(rows(&file)[1].kind, RowKind::Special);
    }

    #[test]
    fn nearby_changes_share_a_heading() {
        let old = "a\n1\n2\n3\n4\n5\n6\nb\n1\n2\n3\n4\n5\n6\n7\nc\n";
        let new = old.replace('a', "x").replace('b', "y").replace('c', "z");
        let mut headings = 0;
        for row in rows(&file(old, old, &new)) {
            headings += (row.kind == RowKind::Heading) as usize;
        }

        assert_eq!(headings, 2);
    }

    #[test]
    fn random_staging_is_restored() {
        let mut random = Random(7);
        for _ in 0..3000 {
            // Make random files. Some of them have no newline at the end.
            let mut texts = [String::new(), String::new()];
            for text in &mut texts {
                for _ in 0..random.next(10) {
                    *text += ["a\n", "a b\n", "a c\n", "\n", "d\n"][random.next(5)];
                }

                if random.next(3) == 0 {
                    *text += "a";
                }
            }

            let [head, work] = texts;
            if head == work || head.is_empty() || work.is_empty() {
                continue;
            }

            // Stage random lines.
            let mut staged = file(&head, &head, &work);
            for row in rows(&staged) {
                staged.set_staged(&row, random.next(2) == 0);
            }

            // They must be found from the content.
            let index = String::from_utf8(staged.content()).unwrap();
            let restored = file(&head, &index, &work);
            assert!(
                !restored.has_other_staged,
                "{:?} {:?} {:?}",
                head, index, work
            );
            assert_eq!(restored.content(), index.as_bytes());

            // Staging everything makes it the same as the working tree.
            staged.set_all_staged(true);
            assert_eq!(staged.content(), work.as_bytes());
            staged.set_all_staged(false);
            assert_eq!(staged.content(), head.as_bytes());
        }
    }
}
