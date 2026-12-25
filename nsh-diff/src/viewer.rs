//! The pager: shows changes and the list of files, and stages lines.
use std::ops::Range;
use std::time::Duration;
use std::time::Instant;

use crate::document::Document;
use crate::file::File;
use crate::file::Row;
use crate::file::RowKind;
use crate::git::Changes;
use crate::git::Git;
use crate::input::Event;
use crate::input::Parser;
use crate::paint::Painter;
use crate::paint::Style;
use crate::pane::Pane;
use crate::screen::Screen;
use crate::stat::Stat;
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
    document: Document,
    view: View,
    diff: Pane,
    list: Pane,
    stat: Stat,
    /// The first column to show.
    left: usize,
    message: String,
    columns: usize,
    screen: Screen,
    use_color: bool,
}

impl Viewer {
    pub fn new(git: Git, changes: Changes, use_color: bool) -> Viewer {
        let mut viewer = Viewer {
            git,
            document: Document::new(Vec::new()),
            view: View::Diff,
            diff: Pane::new(),
            list: Pane::new(),
            stat: Stat::new(&[], 0),
            left: 0,
            message: String::new(),
            columns: 0,
            screen: Screen::new(),
            use_color,
        };
        viewer.set_changes(changes);
        viewer.show_file(0);

        // Start from the top. The window size is not known yet.
        viewer.diff.scroller.scroll_to(0);
        viewer
    }

    fn set_changes(&mut self, changes: Changes) {
        self.message.clear();
        if changes.num_unmerged > 0 {
            self.message = format!("Skipped {} files with conflicts", changes.num_unmerged);
        }

        self.document = Document::new(changes.files);
        self.update_layout(self.diff.height());
    }

    fn update_layout(&mut self, height: usize) {
        self.diff.resize(self.document.rows.len(), height);
        self.list.resize(self.document.files.len(), height);
        self.stat = Stat::new(&self.document.files, self.columns);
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
        let height = rows.saturating_sub(FOOTER_ROWS).max(1);
        self.columns = columns;
        self.update_layout(height);
        self.screen.clear(height + FOOTER_ROWS);
        self.screen.set_top(self.pane().scroller.top());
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
        if self.handle_motion(event) {
            return true;
        }

        // Show the result of other keys at once.
        self.pane_mut().scroller.finish();
        match (self.view, event) {
            (_, Event::Char('q') | Event::CtrlC) => return false,
            (_, Event::Char('R' | 'r')) => self.reload(),
            (View::Diff, Event::Tab) => self.show_list(),
            (View::List, Event::Tab) => self.set_view(View::Diff),
            (View::List, Event::Enter) => self.open_file(),
            (View::List, Event::Char('s' | 'a')) => {
                if self.toggle(self.document.file(self.list.cursor)) {
                    self.list.move_cursor(1);
                }
            }
            (View::Diff, Event::Left) => self.left = self.left.saturating_sub(HORIZONTAL_STEP),
            (View::Diff, Event::Right) => self.left += HORIZONTAL_STEP,
            (View::Diff, Event::Char('s')) => self.toggle_line(),
            (View::Diff, Event::Char('S')) => {
                if self.toggle(self.document.block_at(self.diff.cursor)) {
                    self.jump_to_block(true);
                }
            }
            (View::Diff, Event::Char('a')) => {
                if self.toggle(self.document.file(self.current_file())) {
                    self.jump_to_file(true);
                }
            }
            _ => {}
        }

        true
    }

    /// Handles keys to move around. Returns false for other keys.
    fn handle_motion(&mut self, event: Event) -> bool {
        let pane = self.pane_mut();
        let len = pane.len() as i64;
        let page = pane.height() as i64;
        let half = (page / 2).max(1);
        match event {
            Event::WheelUp => pane.scroll(-1),
            Event::WheelDown => pane.scroll(1),
            Event::Char(' ' | 'f') | Event::PageDown => pane.scroll_page(page),
            Event::Char('b') | Event::PageUp => pane.scroll_page(-page),
            Event::Char('d') => pane.scroll_page(half),
            Event::Char('u') => pane.scroll_page(-half),
            Event::Char('g') | Event::Home => pane.scroll_page(-len),
            Event::Char('G') | Event::End => pane.scroll_page(len),
            _ if self.view == View::Diff => return self.handle_diff_motion(event),
            _ => return self.handle_list_motion(event),
        }

        if self.view == View::Diff {
            self.snap_cursor();
        }

        true
    }

    fn handle_list_motion(&mut self, event: Event) -> bool {
        match event {
            Event::Char('j' | 'n') | Event::Down | Event::ShiftDown => self.list.move_cursor(1),
            Event::Char('k' | 'N' | 'p') | Event::Up | Event::ShiftUp => self.list.move_cursor(-1),
            _ => return false,
        }

        true
    }

    fn handle_diff_motion(&mut self, event: Event) -> bool {
        let (moved, message) = match event {
            Event::Char('j') | Event::Down | Event::Enter => {
                self.move_to_change(true);
                return true;
            }
            Event::Char('k') | Event::Up => {
                self.move_to_change(false);
                return true;
            }
            Event::ShiftDown => (self.jump_to_block(true), "This is the last block"),
            Event::ShiftUp => (self.jump_to_block(false), "This is the first block"),
            Event::Char('n') => (self.jump_to_file(true), "This is the last file"),
            Event::Char('N' | 'p') => (self.jump_to_file(false), "This is the first file"),
            _ => return false,
        };

        if !moved {
            self.message = message.to_string();
        }

        true
    }

    fn set_view(&mut self, view: View) {
        self.view = view;

        // It is another list. Do not scroll the rows on the screen.
        self.screen.set_top(self.pane().scroller.top());
    }

    /// Shows the list of files, from the file we are looking at.
    fn show_list(&mut self) {
        self.list.set_cursor(self.current_file());
        self.list.scroller.finish();
        self.set_view(View::List);
    }

    /// Shows the diff of the file selected in the list.
    fn open_file(&mut self) {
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

    /// Returns the file at the cursor in the diff.
    fn current_file(&self) -> usize {
        match self.document.rows.get(self.diff.cursor) {
            Some(row) => row.file,
            None => 0,
        }
    }

    /// Moves to the first change in the file, with the file name at the top.
    fn show_file(&mut self, file: usize) {
        let start = self.document.file(file).start;
        if let Some(change) = self.document.next_change(start) {
            self.diff.show_from(start, change);
        }
    }

    /// Moves to the next or previous file. Returns false if there is none.
    fn jump_to_file(&mut self, forward: bool) -> bool {
        let file = self.current_file();
        let start = self.document.file(file).start;
        if forward {
            if file + 1 >= self.document.files.len() {
                return false;
            }

            self.show_file(file + 1);
        } else if self.document.next_change(start) != Some(self.diff.cursor) {
            // Go to the start of this file first if we are in the middle.
            self.show_file(file);
        } else if file > 0 {
            self.show_file(file - 1);
        } else {
            return false;
        }

        true
    }

    /// Moves to the start of the next or previous block. Returns false if there
    /// is none.
    fn jump_to_block(&mut self, forward: bool) -> bool {
        let current = self.document.block_at(self.diff.cursor);
        let target = if forward {
            self.document.next_change(current.end)
        } else if self.diff.cursor > current.start {
            // Go to the start of this block first if we are in the middle.
            Some(current.start)
        } else {
            self.document.prev_change(current.start)
        };

        let Some(target) = target else {
            return false;
        };

        let block = self.document.block_at(target);
        self.diff
            .show_rows(block, ROWS_ABOVE_BLOCK, ROWS_BELOW_BLOCK);
        true
    }

    /// Moves the cursor to the next or previous line which can be staged.
    fn move_to_change(&mut self, forward: bool) {
        let target = if forward {
            self.document.next_change(self.diff.cursor + 1)
        } else {
            self.document.prev_change(self.diff.cursor)
        };

        if let Some(row) = target {
            self.diff.set_cursor(row);
            return;
        }

        // No more changes. Scroll to show what is around the last one.
        self.diff.scroll(if forward { 1 } else { -1 });
        self.snap_cursor();
    }

    /// Moves the cursor to the nearest line which can be staged, without
    /// scrolling. It stays if there is none on the screen.
    fn snap_cursor(&mut self) {
        let cursor = self.diff.cursor;
        let (first, last) = self.diff.cursor_range();
        for distance in 0..=last - first {
            for row in [cursor + distance, cursor.saturating_sub(distance)] {
                if row >= first && row <= last && self.document.is_change(row) {
                    self.diff.cursor = row;
                    return;
                }
            }
        }
    }

    /// Stages or unstages the line at the cursor, and moves to the next one.
    fn toggle_line(&mut self) {
        let row = self.diff.cursor;
        let end = (row + 1).min(self.document.rows.len());
        if self.toggle(row..end)
            && let Some(next) = self.document.next_change(end)
        {
            self.diff.set_cursor(next);
        }
    }

    /// Stages or unstages the rows. Returns true if something has changed.
    fn toggle(&mut self, rows: Range<usize>) -> bool {
        let toggled = match self.document.toggle(rows, &self.git) {
            Ok(toggled) => toggled,
            Err(err) => {
                self.message = err.to_string();
                return false;
            }
        };

        if toggled.count == 0 {
            self.message = "No changes here to stage".to_string();
            return false;
        }

        let action = if toggled.staged { "Staged" } else { "Unstaged" };
        let plural = if toggled.count == 1 { "" } else { "s" };
        self.message = format!("{} {} change{}", action, toggled.count, plural);
        true
    }

    fn draw(&mut self) {
        let top = self.pane().scroller.top();
        let height = self.pane().height();
        let mut rows = Vec::new();
        for i in top..top + height {
            rows.push(match self.view {
                View::Diff => self.paint_diff_row(i),
                View::List => self.paint_list_row(i),
            });
        }

        rows.push(self.paint_status());
        rows.push(self.paint_keys());
        self.screen.draw(rows, height, top);
    }

    fn paint_list_row(&self, index: usize) -> String {
        let mut painter = Painter::new(self.columns, self.use_color);
        let Some(file) = self.document.files.get(index) else {
            return painter.finish();
        };

        let is_selected = index == self.list.cursor;
        let (staged, total) = file.count_staged();
        painter.checkbox(staged, total, is_selected);

        // The path and the number of lines.
        let path_style = if is_selected {
            Style::Bold
        } else {
            Style::Plain
        };
        let (inserted, deleted) = file.count_lines();
        let count = if file.is_whole() {
            "-".to_string()
        } else {
            (inserted + deleted).to_string()
        };
        let count_width = self.stat.count_width;
        painter.text(" ", Style::Plain);
        painter.column(&file.path, self.stat.path_width, path_style);
        painter.text(" | ", Style::Dim);
        painter.text(format!("{:>count_width$} ", count), Style::Plain);

        // The bar to compare the files with each other.
        let (inserted, deleted) = self.stat.bar(inserted, deleted);
        painter.text("+".repeat(inserted), Style::Inserted);
        painter.text("-".repeat(deleted), Style::Deleted);
        self.paint_file_status(&mut painter, file);
        painter.finish()
    }

    fn paint_diff_row(&self, index: usize) -> String {
        let mut painter = Painter::new(self.columns, self.use_color);
        let Some(row) = self.document.rows.get(index) else {
            return painter.finish();
        };

        let file = &self.document.files[row.file];
        let is_selected = index == self.diff.cursor;

        // Draw a line between files, but not after the last one.
        if row.kind == RowKind::Separator && !is_selected {
            if index + 1 < self.document.rows.len() {
                painter.rule(Style::Dim);
            }

            return painter.finish();
        }

        let (staged, total) = self.document.count_staged(index..index + 1);
        painter.checkbox(staged, total, is_selected);

        // The line number.
        let number = match row.kind {
            RowKind::File | RowKind::Special | RowKind::Separator => String::new(),
            _ => (row.line + 1).to_string(),
        };
        let digits = file.last_line_number().to_string().len();
        let number_style = if is_selected {
            Style::Cursor
        } else {
            Style::Dim
        };
        painter.text(format!(" {:>digits$} ", number), number_style);

        match row.kind {
            RowKind::Separator => painter.rule(Style::Dim),
            RowKind::File => self.paint_file(&mut painter, file),
            RowKind::Special => painter.text(file.describe_special(), Style::Plain),
            RowKind::Heading => {
                painter.text("@@ ", Style::Heading);
                painter.text(file.heading(row), Style::Heading);
            }
            RowKind::Context => self.paint_line(&mut painter, row, "  ", Style::Plain),
            RowKind::Delete => self.paint_line(&mut painter, row, "- ", Style::Deleted),
            RowKind::Insert => self.paint_line(&mut painter, row, "+ ", Style::Inserted),
        }

        painter.finish()
    }

    fn paint_line(&self, painter: &mut Painter, row: &Row, sign: &str, style: Style) {
        let file = &self.document.files[row.file];
        let line = file.line(row);
        let text = line.strip_suffix(b"\n").unwrap_or(line);
        painter.text(sign, style);
        painter.line(text, self.left, style, file.changed_words(row));
        if text.len() == line.len() {
            painter.text(" (no newline at end of file)", Style::Dim);
        }
    }

    fn paint_file(&self, painter: &mut Painter, file: &File) {
        let (inserted, deleted) = file.count_lines();
        painter.text(&file.path, Style::Bold);
        painter.text(format!("  +{}", inserted), Style::Inserted);
        painter.text(format!(" -{}", deleted), Style::Deleted);
        self.paint_file_status(painter, file);
        if file.has_other_staged {
            let note = "  (edited after staging: older staged changes are hidden)";
            painter.text(note, Style::Dim);
        }
    }

    /// Paints whether the file is new or deleted. Most files are neither.
    fn paint_file_status(&self, painter: &mut Painter, file: &File) {
        if let Some(status) = file.status() {
            painter.text(format!("  {}", status), Style::Dim);
        }
    }

    fn paint_status(&self) -> String {
        let mut painter = Painter::new(self.columns, self.use_color);

        // The right half: the staged changes and the position.
        let pane = self.pane();
        let (staged, total) = self.document.count_staged(0..self.document.rows.len());
        let right = format!(
            " {}/{} staged  {}/{}  {}% ",
            staged,
            total,
            (pane.cursor + 1).min(pane.len()),
            pane.len(),
            pane.percent()
        );

        // The left half: the message or the file name.
        let file = match self.view {
            View::Diff => self.current_file(),
            View::List => self.list.cursor,
        };

        painter.text(" ", Style::Bar);
        match (self.message.lines().next(), self.document.files.get(file)) {
            (Some(message), _) => painter.text(message, Style::Bar),
            (None, Some(file)) => painter.text(&file.path, Style::Bar),
            (None, None) => painter.text("No changes", Style::Bar),
        }

        painter.fill(self.columns.saturating_sub(right.len()), Style::Bar);
        painter.text(right, Style::Bar);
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
            painter.text(key, Style::Bar);
            painter.text(format!(" {}  ", description), Style::Plain);
        }

        painter.finish()
    }
}
