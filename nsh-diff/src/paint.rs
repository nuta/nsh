//! Builds a row on the screen with colors.
use std::ops::Range;

use unicode_width::UnicodeWidthChar;

const TAB_WIDTH: usize = 8;

/// Shown in place of what we cannot or should not print.
const REPLACEMENT: char = '\u{fffd}';

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Style {
    Plain,
    Dim,
    Bold,
    Bar,
    Cursor,
    Heading,
    Staged,
    Deleted,
    DeletedWord,
    Inserted,
    InsertedWord,
}

impl Style {
    /// Returns the SGR parameters. Only use the 16 colors, which follow the
    /// theme of the terminal.
    fn sgr(self, use_color: bool) -> &'static str {
        match self {
            Style::Plain => "0",
            Style::Dim if use_color => "0;90",
            Style::Dim => "0",
            Style::Bold => "0;1",
            Style::Bar | Style::Cursor => "0;7",
            Style::Heading if use_color => "0;36",
            Style::Heading => "0",
            Style::Staged if use_color => "0;1;33",
            Style::Staged => "0;1",
            Style::Deleted if use_color => "0;31",
            Style::Inserted if use_color => "0;32",
            Style::Deleted | Style::Inserted => "0",
            Style::DeletedWord if use_color => "0;7;31",
            Style::InsertedWord if use_color => "0;7;32",
            Style::DeletedWord | Style::InsertedWord => "0;1;4",
        }
    }

    /// Returns the style for changed words in a line of this style.
    fn for_words(self) -> Style {
        match self {
            Style::Deleted => Style::DeletedWord,
            Style::Inserted => Style::InsertedWord,
            style => style,
        }
    }
}

/// A row being painted. What doesn't fit in the width is discarded.
pub struct Painter {
    out: String,
    column: usize,
    width: usize,
    style: Style,
    use_color: bool,
}

impl Painter {
    pub fn new(width: usize, use_color: bool) -> Painter {
        Painter {
            out: String::new(),
            column: 0,
            width,
            style: Style::Plain,
            use_color,
        }
    }

    fn set_style(&mut self, style: Style) {
        if self.style != style {
            self.out += &format!("\x1b[{}m", style.sgr(self.use_color));
            self.style = style;
        }
    }

    /// Appends a character. Returns false if it doesn't fit.
    fn push(&mut self, c: char, width: usize, style: Style) -> bool {
        if self.column + width > self.width {
            return false;
        }

        self.set_style(style);
        self.out.push(c);
        self.column += width;
        true
    }

    /// Appends text.
    pub fn text(&mut self, text: impl AsRef<[u8]>, style: Style) {
        for (c, width, _) in Cells::new(text.as_ref()) {
            if !self.push(c, width, style) {
                return;
            }
        }
    }

    /// Appends text in exactly `width` columns. Long text loses its start,
    /// because the end of a path is more important.
    pub fn column(&mut self, text: &[u8], width: usize, style: Style) {
        let end = self.column + width;
        let mut excess = 0;
        if text_width(text) > width {
            self.text(&b"..."[..width.min(3)], style);
            excess = text_width(text) + 3 - width;
        }

        for (c, width, _) in Cells::new(text) {
            if excess > 0 {
                excess = excess.saturating_sub(width);
            } else if self.column + width <= end {
                self.push(c, width, style);
            }
        }

        self.fill(end, style);
    }

    /// Appends a checkbox, or spaces if there is nothing to stage.
    pub fn checkbox(&mut self, staged: usize, total: usize, is_selected: bool) {
        let checkbox = match (staged, total) {
            (_, 0) => "   ",
            (0, _) => "[ ]",
            _ if staged == total => "[+]",
            _ => "[-]",
        };

        let style = match staged {
            _ if is_selected => Style::Cursor,
            0 => Style::Dim,
            _ => Style::Staged,
        };
        self.text(checkbox, style);
    }

    /// Appends a line of a file from the column `left`, highlighting some words.
    /// The last column is for `>`, which tells there is more.
    pub fn line(&mut self, line: &[u8], left: usize, style: Style, words: &[Range<usize>]) {
        let end = self.width.saturating_sub(1);
        let mut column = 0;
        let mut word = 0;
        for (c, width, offset) in Cells::new(line) {
            // Skip the columns on the left. A wide character may be cut.
            column += width;
            if column <= left && width > 0 {
                continue;
            }

            let is_cut = column - width < left;
            if self.column + width > end {
                self.push('>', 1, Style::Dim);
                return;
            }

            while word < words.len() && words[word].end <= offset {
                word += 1;
            }

            let in_word = word < words.len() && words[word].start <= offset;
            let style = if in_word { style.for_words() } else { style };
            if is_cut {
                self.push(' ', 1, style);
            } else {
                self.push(c, width, style);
            }
        }
    }

    /// Fills up to the column with spaces.
    pub fn fill(&mut self, column: usize, style: Style) {
        while self.column < column {
            if !self.push(' ', 1, style) {
                return;
            }
        }
    }

    /// Draws a horizontal line in the rest of the row.
    pub fn rule(&mut self, style: Style) {
        while self.push('─', 1, style) {}
    }

    pub fn finish(mut self) -> String {
        self.set_style(Style::Plain);
        self.out
    }
}

/// Returns the number of columns to show the text.
pub fn text_width(text: &[u8]) -> usize {
    let mut total = 0;
    for (_, width, _) in Cells::new(text) {
        total += width;
    }

    total
}

/// Splits text into printable characters. Each comes with its width and its
/// byte offset in the text.
struct Cells<'a> {
    text: &'a [u8],
    offset: usize,
    column: usize,
    /// The rest of characters for the last one, like `C` in `^C`.
    pending: Vec<char>,
    pending_offset: usize,
}

impl Cells<'_> {
    fn new(text: &[u8]) -> Cells<'_> {
        Cells {
            text,
            offset: 0,
            column: 0,
            pending: Vec::new(),
            pending_offset: 0,
        }
    }

    /// Decodes a character. Returns `REPLACEMENT` if it is invalid.
    fn decode(&self) -> Option<(char, usize)> {
        let rest = &self.text[self.offset..];
        let chunk = rest[..rest.len().min(4)].utf8_chunks().next()?;
        match chunk.valid().chars().next() {
            Some(c) => Some((c, c.len_utf8())),
            None => Some((REPLACEMENT, chunk.invalid().len())),
        }
    }
}

impl Iterator for Cells<'_> {
    type Item = (char, usize, usize);

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(c) = self.pending.pop() {
            self.column += 1;
            return Some((c, 1, self.pending_offset));
        }

        let (c, len) = self.decode()?;
        let offset = self.offset;
        self.offset += len;
        self.pending_offset = offset;

        let c = match c {
            '\t' => {
                // The first space is returned below.
                let spaces = TAB_WIDTH - self.column % TAB_WIDTH;
                self.pending = vec![' '; spaces - 1];
                ' '
            }
            '\0'..='\x1f' => {
                self.pending.push((c as u8 + b'@') as char);
                '^'
            }
            '\x7f' => {
                self.pending.push('?');
                '^'
            }
            // These could make the text look different from what it is.
            '\u{80}'..='\u{9f}'
            | '\u{200e}'..='\u{200f}'
            | '\u{202a}'..='\u{202e}'
            | '\u{2066}'..='\u{2069}' => REPLACEMENT,
            c => c,
        };

        let width = c.width().unwrap_or(0);
        self.column += width;
        Some((c, width, offset))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn paint(line: &[u8], width: usize, left: usize) -> String {
        let mut painter = Painter::new(width, true);
        painter.line(line, left, Style::Plain, &[]);
        painter.finish()
    }

    #[test]
    fn escapes_control_characters() {
        assert_eq!(paint(b"a\x1b[31m\r", 80, 0), "a^[[31m^M");
        assert_eq!(paint(b"\xff\x7f", 80, 0), "\u{fffd}^?");
        assert_eq!(paint("a\u{202e}b".as_bytes(), 80, 0), "a\u{fffd}b");
    }

    #[test]
    fn expands_tabs() {
        assert_eq!(paint(b"a\tb", 80, 0), "a       b");
        assert_eq!(paint(b"\tb", 80, 6), "  b");
    }

    #[test]
    fn cuts_long_lines() {
        assert_eq!(paint(b"abcdef", 5, 0), "abcd\x1b[0;90m>\x1b[0m");
        assert_eq!(paint(b"abcdef", 5, 2), "cdef");
        assert_eq!(paint("あいう".as_bytes(), 6, 1), " いう");
    }

    #[test]
    fn columns() {
        for (text, width, expected) in [
            ("a.rs", 6, "a.rs  "),
            ("src/main.rs", 11, "src/main.rs"),
            ("src/main.rs", 10, "...main.rs"),
            ("src/日本", 7, "...日本"),
            ("src/日本", 6, "...本 "),
            ("abcdef", 2, ".."),
        ] {
            let mut painter = Painter::new(80, true);
            painter.column(text.as_bytes(), width, Style::Plain);
            assert_eq!(painter.finish(), expected);
        }
    }

    #[test]
    fn highlights_words() {
        let mut painter = Painter::new(80, true);
        painter.line(b"a bc d", 0, Style::Inserted, &[2..4]);
        assert_eq!(
            painter.finish(),
            "\x1b[0;32ma \x1b[0;7;32mbc\x1b[0;32m d\x1b[0m"
        );
    }
}
