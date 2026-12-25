//! All changed files, and the rows to show them one after another.
use std::ops::Range;

use crate::file::File;
use crate::file::Row;
use crate::file::RowKind;
use crate::git::Error;
use crate::git::Git;

/// The result of `Document::toggle`.
pub struct Toggled {
    /// False if the changes were unstaged.
    pub staged: bool,
    /// The number of changes. It is 0 if there was nothing to stage.
    pub count: usize,
}

pub struct Document {
    pub files: Vec<File>,
    pub rows: Vec<Row>,
}

impl Document {
    pub fn new(files: Vec<File>) -> Document {
        let mut rows = Vec::new();
        for (i, file) in files.iter().enumerate() {
            file.push_rows(i, &mut rows);
        }

        Document { files, rows }
    }

    /// Whether the row can be staged.
    pub fn is_change(&self, row: usize) -> bool {
        match self.rows.get(row) {
            Some(row) => self.files[row.file].is_staged(row).is_some(),
            None => false,
        }
    }

    /// Returns the first change at the row or below it.
    pub fn next_change(&self, row: usize) -> Option<usize> {
        for i in row..self.rows.len() {
            if self.is_change(i) {
                return Some(i);
            }
        }

        None
    }

    /// Returns the last change above the row.
    pub fn prev_change(&self, row: usize) -> Option<usize> {
        for i in (0..row).rev() {
            if self.is_change(i) {
                return Some(i);
            }
        }

        None
    }

    /// Returns the rows of a file.
    pub fn file(&self, file: usize) -> Range<usize> {
        let mut start = 0;
        while start < self.rows.len() && self.rows[start].file < file {
            start += 1;
        }

        let mut end = start;
        while end < self.rows.len() && self.rows[end].kind != RowKind::Separator {
            end += 1;
        }

        start..end
    }

    /// Returns the rows of the block at the row: changes next to each other,
    /// with no other rows between them. It is empty if the row is not a change.
    pub fn block_at(&self, row: usize) -> Range<usize> {
        let mut end = row;
        while self.is_change(end) {
            end += 1;
        }

        let mut start = row;
        while end > row && start > 0 && self.is_change(start - 1) {
            start -= 1;
        }

        start..end
    }

    /// Returns the number of staged changes and all changes in the rows.
    pub fn count_staged(&self, range: Range<usize>) -> (usize, usize) {
        let mut staged = 0;
        let mut total = 0;
        for row in &self.rows[range] {
            if let Some(is_staged) = self.files[row.file].is_staged(row) {
                staged += is_staged as usize;
                total += 1;
            }
        }

        (staged, total)
    }

    /// Stages the changes in the rows, which are in the same file. Unstages
    /// them if all of them are staged.
    pub fn toggle(&mut self, range: Range<usize>, git: &Git) -> Result<Toggled, Error> {
        let (staged, total) = self.count_staged(range.clone());
        let mut toggled = Toggled {
            staged: staged < total,
            count: total,
        };

        if total == 0 {
            return Ok(toggled);
        }

        if toggled.staged {
            toggled.count -= staged;
        }

        let rows = &self.rows[range];
        let file = &mut self.files[rows[0].file];
        let original = file.staged.clone();
        for row in rows {
            file.set_staged(row, toggled.staged);
        }

        // On failure, show what the index still has.
        if let Err(err) = git.write(file) {
            file.staged = original;
            return Err(err);
        }

        Ok(toggled)
    }
}
