//! The pager: shows changes and the list of files, and stages lines.
use std::ops::Range;
use std::time::Duration;
use std::time::Instant;

use crate::file::File;
use crate::file::Row;
use crate::file::RowKind;
use crate::git::Changes;
use crate::git::Error;
use crate::git::Git;
use crate::input::Event;
use crate::input::Parser;
use crate::paint::Painter;
use crate::paint::Style;
use crate::pane::Pane;
use crate::stat::Stat;
use crate::terminal;
use crate::terminal::Terminal;
use crate::terminal::Wake;

/// The interval of frames (60 Hz).
const FRAME: Duration = Duration::from_micros(16_667);

/// How long to wait for the rest of an escape sequence.
const ESCAPE_TIMEOUT_MS: i32 = 50;

/// The rows for the status line and the list of keys.
const FOOTER_ROWS: usize = 2;

/// The number of rows to show around a block when jumping to it. There are up
/// to 3 unchanged lines, a heading, and a file name above it.
const ROWS_ABOVE_BLOCK: usize = 5;
const ROWS_BELOW_BLOCK: usize = 3;

/// How many columns the left and right keys scroll.
const HORIZONTAL_STEP: usize = 8;

const DIFF_KEYS: [(&str, &str); 7] = [
    ("s", "Stage"),
    ("S", "Block"),
    ("a", "File"),
    ("n", "Skip file"),
    ("Shift+↑↓", "Blocks"),
    ("Tab", "Files"),
    ("q", "Quit"),
];

const LIST_KEYS: [(&str, &str); 5] = [
    ("s", "Stage/unstage"),
    ("Enter", "Open"),
    ("Tab", "Back to diff"),
    ("R", "Reload"),
    ("q", "Quit"),
];

/// What the screen shows.
#[derive(Clone, Copy, PartialEq)]
enum View {
    Diff,
    /// The list of files.
    List,
}

pub struct Viewer {
    git: Git,
    files: Vec<File>,
    /// The rows in the diff view.
    rows: Vec<Row>,
    view: View,
    diff: Pane,
    list: Pane,
    stat: Stat,
    /// The first column to show.
    left: usize,
    message: String,
    columns: usize,
    /// The number of rows to show changes.
    height: usize,
    /// The rows on the screen now, and what was the top row then.
    screen: Vec<String>,
    screen_top: usize,
    use_color: bool,
}

impl Viewer {
    pub fn new(git: Git, changes: Changes, use_color: bool) -> Viewer {
        let mut viewer = Viewer {
            git,
            files: Vec::new(),
            rows: Vec::new(),
            view: View::Diff,
            diff: Pane::new(),
            list: Pane::new(),
            stat: Stat::new(&[], 0),
            left: 0,
            message: String::new(),
            columns: 0,
            height: 1,
            screen: Vec::new(),
            screen_top: 0,
            use_color,
        };
        viewer.set_changes(changes);
        viewer.jump_to_block(true);

        // Start from the top. The window size is not known yet.
        viewer.diff.scroller.scroll_to(0);
        viewer
    }

    fn set_changes(&mut self, changes: Changes) {
        self.message.clear();
        if changes.num_unmerged > 0 {
            self.message = format!("Skipped {} files with conflicts", changes.num_unmerged);
        }

        self.files = changes.files;
        self.rows.clear();
        for (i, file) in self.files.iter().enumerate() {
            file.push_rows(i, &mut self.rows);
        }

        self.resize_panes();
    }

    fn resize_panes(&mut self) {
        self.diff.resize(self.rows.len(), self.height);
        self.list.resize(self.files.len(), self.height);
        self.stat = Stat::new(&self.files, self.columns);
    }

    /// Returns what the screen shows.
    fn pane(&self) -> &Pane {
        match self.view {
            View::Diff => &self.diff,
            View::List => &self.list,
        }
    }

    fn pane_mut(&mut self) -> &mut Pane {
        match self.view {
            View::Diff => &mut self.diff,
            View::List => &mut self.list,
        }
    }

    fn resize(&mut self, terminal: &Terminal) {
        let (columns, rows) = terminal.size();
        self.columns = columns;
        self.height = rows.saturating_sub(FOOTER_ROWS).max(1);
        self.resize_panes();

        // Draw everything again.
        terminal::write(b"\x1b[0m\x1b[2J");
        self.screen = vec![String::new(); self.height + FOOTER_ROWS];
        self.screen_top = self.pane().scroller.top();
    }

    /// Handles events until the user quits.
    pub fn run(&mut self, terminal: &Terminal) {
        let mut parser = Parser::new();
        let mut next_frame = Instant::now();
        let mut needs_draw = true;
        self.resize(terminal);
        loop {
            // Draw at most once per frame, no matter how many events we get.
            let is_animating = self.pane().scroller.is_moving();
            let now = Instant::now();
            if (needs_draw || is_animating) && now >= next_frame {
                self.pane_mut().scroller.tick();
                self.draw();
                needs_draw = false;
                next_frame = now + FRAME;
                continue;
            }

            let timeout_ms = if needs_draw || is_animating {
                (next_frame - now).as_millis() as i32 + 1
            } else if parser.is_pending() {
                ESCAPE_TIMEOUT_MS
            } else {
                -1
            };

            match terminal.wait(timeout_ms) {
                Wake::Input => {
                    let Some(input) = terminal.read() else {
                        return;
                    };

                    for byte in input {
                        let Some(event) = parser.push(byte) else {
                            continue;
                        };

                        if !self.handle_event(event) {
                            return;
                        }

                        needs_draw = true;
                    }
                }
                Wake::Timeout if timeout_ms == ESCAPE_TIMEOUT_MS => parser.reset(),
                Wake::Timeout | Wake::Signal => {}
            }

            // Signals may also arrive while reading input.
            if terminal.terminated_by().is_some() {
                return;
            }

            if terminal.take_resized() {
                self.resize(terminal);
                needs_draw = true;
            }
        }
    }

    /// Returns false to quit.
    fn handle_event(&mut self, event: Event) -> bool {
        self.message.clear();
        let page = self.height as i64;
        let len = self.pane().len() as i64;
        let view = self.view;
        let pane = self.pane_mut();
        match event {
            Event::WheelUp => pane.scroll(-1),
            Event::WheelDown => pane.scroll(1),
            Event::Enter if view == View::List => self.open_file(),
            Event::ShiftDown if view == View::Diff => {
                if !self.jump_to_block(true) {
                    self.message = "This is the last block".to_string();
                }
            }
            Event::ShiftUp if view == View::Diff => {
                if !self.jump_to_block(false) {
                    self.message = "This is the first block".to_string();
                }
            }
            Event::Char('n') if view == View::Diff => {
                if !self.jump_to_file(true) {
                    self.message = "This is the last file".to_string();
                }
            }
            Event::Char('N' | 'p') if view == View::Diff => {
                if !self.jump_to_file(false) {
                    self.message = "This is the first file".to_string();
                }
            }
            Event::Char('j') | Event::Down | Event::Enter if view == View::Diff => {
                self.move_to_change(true);
            }
            Event::Char('k') | Event::Up if view == View::Diff => self.move_to_change(false),
            Event::Char('j' | 'n') | Event::Down | Event::ShiftDown | Event::Enter => {
                pane.move_cursor(1);
            }
            Event::Char('k' | 'N' | 'p') | Event::Up | Event::ShiftUp => pane.move_cursor(-1),
            Event::Char(' ' | 'f') | Event::PageDown => pane.scroll_page(page),
            Event::Char('b') | Event::PageUp => pane.scroll_page(-page),
            Event::Char('d') => pane.scroll_page((page / 2).max(1)),
            Event::Char('u') => pane.scroll_page(-(page / 2).max(1)),
            Event::Char('g') | Event::Home => pane.scroll_page(-len),
            Event::Char('G') | Event::End => pane.scroll_page(len),
            _ => {
                // Show the result of other keys at once.
                pane.scroller.finish();
                return self.handle_command(event);
            }
        }

        self.snap_cursor();
        true
    }

    fn handle_command(&mut self, event: Event) -> bool {
        match (self.view, event) {
            (_, Event::Char('q') | Event::CtrlC) => return false,
            (_, Event::Char('R' | 'r')) => self.reload(),
            (_, Event::Tab) => self.switch_view(),
            (View::Diff, Event::Left) => self.left = self.left.saturating_sub(HORIZONTAL_STEP),
            (View::Diff, Event::Right) => self.left += HORIZONTAL_STEP,
            (View::Diff, Event::Char('s')) => {
                let line = self.line_at(self.diff.cursor);
                if self.toggle(line.clone())
                    && let Some(next) = self.next_change(line.end)
                {
                    self.diff.cursor = next;
                    self.diff.show_cursor();
                }
            }
            (View::Diff, Event::Char('S')) => {
                if self.toggle(self.block_at(self.diff.cursor)) {
                    self.jump_to_block(true);
                }
            }
            (View::Diff, Event::Char('a')) => {
                if self.toggle(self.file_at(self.diff.cursor)) {
                    self.jump_to_file(true);
                }
            }
            (View::List, Event::Char('s' | 'a')) => {
                if self.toggle(self.file_at(self.file_row(self.list.cursor))) {
                    self.list.move_cursor(1);
                }
            }
            _ => {}
        }

        true
    }

    /// Switches between the diff and the list of files.
    fn switch_view(&mut self) {
        if self.view == View::List {
            self.set_view(View::Diff);
            return;
        }

        // Start from the file we are looking at.
        if let Some(row) = self.rows.get(self.diff.cursor) {
            self.list.cursor = row.file;
            self.list.show_cursor();
            self.list.scroller.finish();
        }

        self.set_view(View::List);
    }

    fn set_view(&mut self, view: View) {
        self.view = view;

        // It is another list. Do not scroll the rows on the screen.
        self.screen_top = self.pane().scroller.top();
    }

    /// Shows the diff of the file selected in the list.
    fn open_file(&mut self) {
        if self.files.is_empty() {
            return;
        }

        self.show_file(self.list.cursor);
        self.diff.scroller.finish();
        self.set_view(View::Diff);
    }

    fn reload(&mut self) {
        match self.git.load() {
            Ok(changes) => {
                self.set_changes(changes);
                self.snap_cursor();
                if self.message.is_empty() {
                    self.message = "Reloaded".to_string();
                }
            }
            Err(err) => self.message = err.to_string(),
        }
    }

    /// Moves to the first change in the file, with the file name at the top.
    fn show_file(&mut self, file: usize) {
        let start = self.file_row(file);
        self.diff.cursor = start;
        if let Some(change) = self.next_change(start) {
            self.diff.cursor = change;
        }

        self.diff.scroller.scroll_to(start);
        if self.diff.cursor >= self.diff.scroller.target() + self.height {
            self.diff.show_cursor();
        }
    }

    /// Moves to the next or previous file. Returns false if there is none.
    fn jump_to_file(&mut self, forward: bool) -> bool {
        let Some(row) = self.rows.get(self.diff.cursor) else {
            return false;
        };

        let file = row.file;
        if forward {
            if file + 1 == self.files.len() {
                return false;
            }

            self.show_file(file + 1);
            return true;
        }

        // Go to the start of this file first if we are in the middle.
        if self.next_change(self.file_row(file)) != Some(self.diff.cursor) {
            self.show_file(file);
            return true;
        }

        if file == 0 {
            return false;
        }

        self.show_file(file - 1);
        true
    }

    /// Returns the first change at the row or below it.
    fn next_change(&self, row: usize) -> Option<usize> {
        for i in row..self.rows.len() {
            if self.is_change(i) {
                return Some(i);
            }
        }

        None
    }

    fn is_change(&self, row: usize) -> bool {
        match self.rows.get(row) {
            Some(row) => self.files[row.file].is_staged(row).is_some(),
            None => false,
        }
    }

    /// Moves the cursor to the next or previous line which can be staged.
    fn move_to_change(&mut self, forward: bool) {
        let mut row = self.diff.cursor;
        loop {
            // No more changes. Scroll to show what is around the last one.
            if row >= self.rows.len() || (row == 0 && !forward) {
                self.diff.scroll(if forward { 1 } else { -1 });
                return;
            }

            row = if forward { row + 1 } else { row - 1 };
            if self.is_change(row) {
                self.diff.cursor = row;
                self.diff.show_cursor();
                return;
            }
        }
    }

    /// Moves the cursor to the nearest line which can be staged, without
    /// scrolling. It stays if there is none on the screen.
    fn snap_cursor(&mut self) {
        let cursor = self.diff.cursor;
        let (first, last) = self.diff.cursor_range();
        for distance in 0..=last - first {
            for row in [cursor + distance, cursor.saturating_sub(distance)] {
                if row >= first && row <= last && self.is_change(row) {
                    self.diff.cursor = row;
                    return;
                }
            }
        }
    }

    /// Moves the cursor to the start of the next or previous block. Returns
    /// false if there is none.
    fn jump_to_block(&mut self, forward: bool) -> bool {
        let current = self.block_at(self.diff.cursor);
        let mut target = current.start;
        if forward {
            let Some(next) = self.next_change(current.end) else {
                return false;
            };

            target = next;
        } else if self.diff.cursor == current.start {
            while target > 0 {
                target -= 1;
                if self.is_change(target) {
                    break;
                }
            }

            if !self.is_change(target) || target == current.start {
                return false;
            }
        }

        // Show the whole block if possible, with what comes above and below.
        let block = self.block_at(target);
        self.diff.cursor = block.start;
        let start = block.start.saturating_sub(ROWS_ABOVE_BLOCK);
        let end = (block.end + ROWS_BELOW_BLOCK).min(self.rows.len());
        if end > self.diff.scroller.target() + self.height {
            self.diff.scroller.scroll_to((end - self.height).min(start));
        }

        if start < self.diff.scroller.target() {
            self.diff.scroller.scroll_to(start);
        }

        self.diff.show_cursor();
        true
    }

    /// Returns the row where the file starts.
    fn file_row(&self, file: usize) -> usize {
        for (i, row) in self.rows.iter().enumerate() {
            if row.file == file {
                return i;
            }
        }

        0
    }

    /// Returns the rows of the file at the row.
    fn file_at(&self, row: usize) -> Range<usize> {
        if self.rows.is_empty() {
            return 0..0;
        }

        let mut start = row;
        while start > 0 && self.rows[start].kind != RowKind::File {
            start -= 1;
        }

        let mut end = start;
        while end < self.rows.len() && self.rows[end].kind != RowKind::Separator {
            end += 1;
        }

        start..end
    }

    /// Returns the rows of the block at the row: changes next to each other,
    /// with no other rows between them. It is empty if the row is not a change.
    fn block_at(&self, row: usize) -> Range<usize> {
        let mut start = row;
        while start > 0 && self.is_change(row) && self.is_change(start - 1) {
            start -= 1;
        }

        let mut end = row;
        while self.is_change(end) {
            end += 1;
        }

        start..end
    }

    fn line_at(&self, row: usize) -> Range<usize> {
        row..(row + 1).min(self.rows.len())
    }

    /// Returns the number of staged changes and all changes in the rows.
    fn count_staged(&self, range: Range<usize>) -> (usize, usize) {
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
    /// them if all of them are staged. Returns false on failure.
    fn toggle(&mut self, range: Range<usize>) -> bool {
        let (staged, total) = self.count_staged(range.clone());
        if total == 0 {
            self.message = "No changes here to stage".to_string();
            return false;
        }

        let stage = staged < total;
        let rows = &self.rows[range];
        let file = &mut self.files[rows[0].file];
        let mut originals = Vec::new();
        for row in rows {
            originals.push(file.is_staged(row));
            file.set_staged(row, stage);
        }

        let Err(err) = self.git.write(file) else {
            let count = if stage { total - staged } else { total };
            let plural = if count == 1 { "" } else { "s" };
            let action = if stage { "Staged" } else { "Unstaged" };
            self.message = format!("{} {} change{}", action, count, plural);
            return true;
        };

        // The index is not updated. Show what it has.
        for (row, original) in rows.iter().zip(originals) {
            if let Some(original) = original {
                file.set_staged(row, original);
            }
        }

        self.message = match err {
            Error::Git(message) => format!("git: {}", message),
            err => err.to_string(),
        };
        false
    }

    /// Updates the screen, only where it has changed.
    fn draw(&mut self) {
        let top = self.pane().scroller.top();
        let mut rows = Vec::new();
        for i in top..top + self.height {
            rows.push(match self.view {
                View::Diff => self.paint_diff_row(i),
                View::List => self.paint_list_row(i),
            });
        }

        rows.push(self.paint_status());
        rows.push(self.paint_keys());

        // Let the terminal move the rows which are still visible.
        let mut out = String::new();
        let distance = top.abs_diff(self.screen_top);
        if distance > 0 && distance < self.height {
            out += &format!("\x1b[1;{}r", self.height);
            let body = &mut self.screen[..self.height];
            if top > self.screen_top {
                out += &format!("\x1b[{}S", distance);
                body.rotate_left(distance);
                body[self.height - distance..].fill(String::new());
            } else {
                out += &format!("\x1b[{}T", distance);
                body.rotate_right(distance);
                body[..distance].fill(String::new());
            }

            out += "\x1b[r";
        }

        for (i, row) in rows.iter().enumerate() {
            if *row != self.screen[i] {
                out += &format!("\x1b[{};1H{}\x1b[K", i + 1, row);
            }
        }

        self.screen = rows;
        self.screen_top = top;
        if !out.is_empty() {
            // Show the whole frame at once (synchronized output).
            terminal::write(format!("\x1b[?2026h{}\x1b[?2026l", out).as_bytes());
        }
    }

    /// Paints a checkbox, or spaces if there is nothing to stage.
    fn paint_checkbox(&self, painter: &mut Painter, staged: usize, total: usize, selected: bool) {
        let checkbox = match (staged, total) {
            (_, 0) => "   ",
            (0, _) => "[ ]",
            _ if staged == total => "[+]",
            _ => "[-]",
        };

        let style = if selected {
            Style::Cursor
        } else if staged > 0 {
            Style::Staged
        } else {
            Style::Dim
        };
        painter.text(checkbox.as_bytes(), style);
    }

    fn paint_list_row(&self, index: usize) -> String {
        let mut painter = Painter::new(self.columns, self.use_color);
        let Some(file) = self.files.get(index) else {
            return painter.finish();
        };

        let selected = index == self.list.cursor;
        let (staged, total) = file.count_staged();
        self.paint_checkbox(&mut painter, staged, total, selected);

        // The path and the number of lines.
        let path_style = if selected { Style::Bold } else { Style::Plain };
        let (inserted, deleted) = file.count_lines();
        let count = if file.is_whole() {
            "-".to_string()
        } else {
            (inserted + deleted).to_string()
        };
        painter.text(b" ", Style::Plain);
        painter.column(&file.path, self.stat.path_width, path_style);
        painter.text(b" | ", Style::Dim);
        let count_width = self.stat.count_width;
        painter.text(format!("{:>count_width$} ", count).as_bytes(), Style::Plain);

        // The bar to compare the files with each other.
        let (inserted, deleted) = self.stat.bar(inserted, deleted);
        painter.text("+".repeat(inserted).as_bytes(), Style::Inserted);
        painter.text("-".repeat(deleted).as_bytes(), Style::Deleted);
        self.paint_file_status(&mut painter, file);
        painter.finish()
    }

    fn paint_diff_row(&self, index: usize) -> String {
        let mut painter = Painter::new(self.columns, self.use_color);
        let Some(row) = self.rows.get(index) else {
            return painter.finish();
        };

        let file = &self.files[row.file];
        let selected = index == self.diff.cursor;

        // Draw a line between files, but not after the last one.
        if row.kind == RowKind::Separator && !selected {
            if index + 1 < self.rows.len() {
                painter.rule(Style::Dim);
            }

            return painter.finish();
        }

        let (staged, total) = self.count_staged(self.line_at(index));
        self.paint_checkbox(&mut painter, staged, total, selected);

        // The line number.
        let has_number = !matches!(
            row.kind,
            RowKind::File | RowKind::Special | RowKind::Separator
        );
        let number = if has_number {
            (row.line + 1).to_string()
        } else {
            String::new()
        };

        let digits = file.last_line_number().to_string().len();
        let number_style = if selected { Style::Cursor } else { Style::Dim };
        painter.text(format!(" {:>digits$} ", number).as_bytes(), number_style);

        let words = file.changed_words(row);
        match row.kind {
            RowKind::Separator => painter.rule(Style::Dim),
            RowKind::File => self.paint_file(&mut painter, file),
            RowKind::Special => {
                painter.text(file.describe_special().as_bytes(), Style::Plain);
            }
            RowKind::Heading => {
                painter.text(b"@@ ", Style::Heading);
                painter.text(file.heading(row), Style::Heading);
            }
            RowKind::Context => {
                painter.text(b"  ", Style::Plain);
                self.paint_line(
                    &mut painter,
                    file.line(row),
                    Style::Plain,
                    &[],
                    Style::Plain,
                );
            }
            RowKind::Delete => {
                painter.text(b"- ", Style::Deleted);
                let line = file.line(row);
                self.paint_line(
                    &mut painter,
                    line,
                    Style::Deleted,
                    words,
                    Style::DeletedWord,
                );
            }
            RowKind::Insert => {
                painter.text(b"+ ", Style::Inserted);
                let line = file.line(row);
                self.paint_line(
                    &mut painter,
                    line,
                    Style::Inserted,
                    words,
                    Style::InsertedWord,
                );
            }
        }

        painter.finish()
    }

    fn paint_line(
        &self,
        painter: &mut Painter,
        line: &[u8],
        style: Style,
        words: &[Range<usize>],
        word_style: Style,
    ) {
        match line.strip_suffix(b"\n") {
            Some(line) => painter.line(line, self.left, style, words, word_style),
            None => {
                painter.line(line, self.left, style, words, word_style);
                painter.text(b" (no newline at end of file)", Style::Dim);
            }
        }
    }

    fn paint_file(&self, painter: &mut Painter, file: &File) {
        painter.text(&file.path, Style::Bold);
        let (inserted, deleted) = file.count_lines();
        painter.text(format!("  +{}", inserted).as_bytes(), Style::Inserted);
        painter.text(format!(" -{}", deleted).as_bytes(), Style::Deleted);
        self.paint_file_status(painter, file);
        if file.has_other_staged {
            painter.text(
                b"  (edited after staging: older staged changes are hidden)",
                Style::Dim,
            );
        }
    }

    /// Paints whether the file is new or deleted. Most files are neither.
    fn paint_file_status(&self, painter: &mut Painter, file: &File) {
        if let Some(status) = file.status() {
            painter.text(format!("  {}", status).as_bytes(), Style::Dim);
        }
    }

    fn paint_status(&self) -> String {
        let mut painter = Painter::new(self.columns, self.use_color);

        // The right half: the staged changes and the position.
        let (staged, total) = self.count_staged(0..self.rows.len());
        let pane = self.pane();
        let bottom = (pane.scroller.target() + pane.height()).min(pane.len());
        let percent = (bottom * 100).checked_div(pane.len()).unwrap_or(100);
        let right = format!(
            " {}/{} staged  {}/{}  {}% ",
            staged,
            total,
            (pane.cursor + 1).min(pane.len()),
            pane.len(),
            percent
        );

        // The left half: the message or the file name.
        painter.text(b" ", Style::Bar);
        let file = match (self.view, self.rows.get(self.diff.cursor)) {
            (View::Diff, Some(row)) => self.files.get(row.file),
            (View::Diff, None) => None,
            (View::List, _) => self.files.get(self.list.cursor),
        };

        match (self.message.lines().next(), file) {
            (Some(message), _) => painter.text(message.as_bytes(), Style::Bar),
            (None, Some(file)) => painter.text(&file.path, Style::Bar),
            (None, None) => painter.text(b"No changes", Style::Bar),
        }

        painter.fill(self.columns.saturating_sub(right.len()), Style::Bar);
        painter.text(right.as_bytes(), Style::Bar);
        painter.fill(self.columns, Style::Bar);
        painter.finish()
    }

    fn paint_keys(&self) -> String {
        let mut painter = Painter::new(self.columns, self.use_color);
        let keys: &[(&str, &str)] = match self.view {
            View::Diff => &DIFF_KEYS,
            View::List => &LIST_KEYS,
        };

        for (key, description) in keys {
            painter.text(key.as_bytes(), Style::Bar);
            painter.text(format!(" {}  ", description).as_bytes(), Style::Plain);
        }

        painter.finish()
    }
}
