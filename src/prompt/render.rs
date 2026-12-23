//! Draws the prompt and the line being edited.
//!
//! Every update redraws everything from the start of the prompt. The text
//! of the line is drawn in the styles from `super::highlight`.
use std::iter::Peekable;
use std::str;

use super::highlight::Style;
use super::mark;

/// A position on the screen, relative to the start of the prompt.
#[derive(Clone, Copy, PartialEq, Debug)]
struct Pos {
    row: usize,
    col: usize,
    columns: usize,
}

impl Pos {
    fn new(columns: usize) -> Pos {
        Pos {
            row: 0,
            col: 0,
            columns,
        }
    }

    /// Wraps to the next row if a character of `width` does not fit.
    fn settle(&mut self, width: usize) {
        if self.col + width > self.columns {
            self.row += 1;
            self.col = 0;
        }
    }

    fn advance(&mut self, width: usize) {
        self.settle(width);
        self.col += width;
    }

    fn newline(&mut self) {
        self.row += 1;
        self.col = 0;
    }

    /// Returns how many columns `c` of the line occupies here. A tab goes to
    /// the next tab stop, but not beyond the end of the row.
    fn text_width(&self, c: char) -> usize {
        if c != '\t' {
            return char_width(c);
        }

        let col = if self.col == self.columns { 0 } else { self.col };
        (8 - col % 8).min(self.columns - col)
    }

    /// Moves past the prompt. The prompt may contain escape sequences
    /// (colors, etc.) which take no space.
    fn advance_prompt(&mut self, prompt: &[u8]) {
        let text = String::from_utf8_lossy(prompt);
        let mut chars = text.chars().peekable();
        while let Some(c) = chars.next() {
            match c {
                '\n' => self.newline(),
                '\r' => self.col = 0,
                '\t' => {
                    let width = 8 - self.col % 8;
                    self.advance(width);
                }
                '\x1b' => skip_escape(&mut chars),
                c if c.is_control() => {}
                c => self.advance(char_width(c)),
            }
        }
    }
}

/// What to draw: the prompt and the line, on a screen `columns` wide.
pub struct View<'a> {
    pub prompt: &'a [u8],
    /// The line continues a command (the prompt is PS2).
    pub continuation: bool,
    pub text: &'a [char],
    /// The style of each character of `text`, or empty to draw it plain.
    pub styles: &'a [Style],
    pub columns: usize,
}

impl View<'_> {
    /// Returns how many rows the prompt and the line occupy.
    pub fn rows(&self) -> usize {
        let mut pos = Pos::new(self.columns);
        pos.advance_prompt(self.prompt);
        for c in self.text {
            pos.advance(pos.text_width(*c));
        }

        // The cursor needs a place after the last character.
        pos.settle(1);
        pos.row + 1
    }
}

/// Returns how many columns `c` occupies (zero for combining marks).
fn char_width(c: char) -> usize {
    use unicode_width::UnicodeWidthChar;

    c.width().unwrap_or(0)
}

/// Skips the rest of an escape sequence (after ESC).
fn skip_escape(chars: &mut Peekable<str::Chars>) {
    let Some(kind) = chars.next() else {
        return;
    };

    match kind {
        // CSI: ends with a byte in `@`..=`~`.
        '[' => {
            for c in chars.by_ref() {
                if ('@'..='~').contains(&c) {
                    break;
                }
            }
        }
        // OSC: ends with BEL or ST (`ESC \`).
        ']' => {
            while let Some(c) = chars.next() {
                if c == '\x07' {
                    break;
                }

                if c == '\x1b' {
                    chars.next();
                    break;
                }
            }
        }
        _ => {}
    }
}

/// Starts a synchronized update so the terminal draws everything at once.
const BEGIN_SYNC: &[u8] = b"\x1b[?2026h";

/// Ends the synchronized update started by `BEGIN_SYNC`.
const END_SYNC: &[u8] = b"\x1b[?2026l";

/// Hides the cursor while drawing so that it does not appear to jump.
const HIDE_CURSOR: &[u8] = b"\x1b[?25l";

/// Shows the cursor again after drawing.
const SHOW_CURSOR: &[u8] = b"\x1b[?25h";

/// Returns the bytes which move to a new line unless the cursor is already at
/// the left edge, so that the prompt does not erase the end of the output of
/// a command (e.g. `printf abc`). This is the technique of zsh's `PROMPT_SP`
/// option.
///
/// It prints a mark followed by spaces to fill a whole row. From the left edge,
/// the cursor stays on the same row, and drawing the prompt erases the mark.
/// Otherwise, it wraps to the next row and the mark stays after the output.
pub fn fresh_line(columns: usize) -> Vec<u8> {
    let mut out = b"\x1b[7m%\x1b[0m".to_vec();
    out.resize(out.len() + columns.saturating_sub(1), b' ');
    out.push(b'\r');
    out
}

pub struct Renderer {
    /// The row the terminal cursor is on after the last draw.
    row: usize,
}

impl Renderer {
    pub fn new() -> Renderer {
        Renderer { row: 0 }
    }

    /// Forgets where the cursor was, e.g. after clearing the screen.
    pub fn reset(&mut self) {
        self.row = 0;
    }

    /// Returns the bytes which redraw the prompt and the line, and leave
    /// the terminal cursor at `cursor`. The cursor is hidden while drawing.
    ///
    /// `below` is drawn on the rows under the line. Each must fit in one
    /// row. They are erased by the next draw.
    pub fn draw(&mut self, view: &View, cursor: usize, below: &[String]) -> Vec<u8> {
        let mut out = Vec::new();
        out.extend_from_slice(BEGIN_SYNC);
        out.extend_from_slice(HIDE_CURSOR);
        self.draw_into(&mut out, view, cursor, below);
        out.extend_from_slice(SHOW_CURSOR);
        out.extend_from_slice(END_SYNC);
        out
    }

    /// Appends the bytes which redraw the prompt and the line to `out`.
    fn draw_into(&mut self, out: &mut Vec<u8>, view: &View, cursor: usize, below: &[String]) {
        // Go back to the start of the prompt and erase everything below.
        if self.row > 0 {
            out.extend_from_slice(format!("\x1b[{}A", self.row).as_bytes());
        }

        out.extend_from_slice(b"\r\x1b[J");

        // Mark the prompt again on every draw since it's drawn again.
        out.extend_from_slice(mark::prompt_start(view.continuation));
        out.extend_from_slice(view.prompt);
        out.extend_from_slice(mark::INPUT_START);
        let mut pos = Pos::new(view.columns);
        pos.advance_prompt(view.prompt);

        // Print the line, remembering where the cursor belongs.
        let mut cursor_pos = pos;
        let mut current = Style::Plain;
        for (i, c) in view.text.iter().enumerate() {
            let width = pos.text_width(*c);
            if i == cursor {
                cursor_pos = pos;
                cursor_pos.settle(width);
            }

            // Switch the style only where it changes.
            let style = view.styles.get(i).copied().unwrap_or(Style::Plain);
            if style != current {
                out.extend_from_slice(style.sgr());
                current = style;
            }

            Self::push_text(out, *c, width);
            pos.advance(width);
        }

        if current != Style::Plain {
            out.extend_from_slice(Style::Plain.sgr());
        }

        if cursor >= view.text.len() {
            cursor_pos = pos;
            cursor_pos.settle(1);
        }

        // The terminal delays wrapping at the last column: force it so
        // that the real cursor and our idea of it agree.
        if pos.col == pos.columns {
            out.extend_from_slice(b" \r");
            pos.newline();
        }

        // Draw the rows under the line.
        let mut last_row = pos.row;
        for row in below {
            out.extend_from_slice(b"\r\n");
            out.extend_from_slice(row.as_bytes());
            last_row += 1;
        }

        // Move the cursor from the end to where it belongs.
        let up = last_row - cursor_pos.row;
        if up > 0 {
            out.extend_from_slice(format!("\x1b[{}A", up).as_bytes());
        }

        out.push(b'\r');
        if cursor_pos.col > 0 {
            out.extend_from_slice(format!("\x1b[{}C", cursor_pos.col).as_bytes());
        }

        self.row = cursor_pos.row;
    }

    /// Returns the bytes which finish the line: the cursor goes to the end
    /// of the line, followed by `suffix` and a newline.
    pub fn finish(&mut self, view: &View, suffix: &[u8]) -> Vec<u8> {
        let mut out = Vec::new();
        out.extend_from_slice(BEGIN_SYNC);
        out.extend_from_slice(HIDE_CURSOR);
        self.draw_into(&mut out, view, view.text.len(), &[]);
        out.extend_from_slice(suffix);
        out.extend_from_slice(b"\r\n");
        out.extend_from_slice(SHOW_CURSOR);
        out.extend_from_slice(END_SYNC);
        self.row = 0;
        out
    }

    /// Emits one character of the line, which is `width` columns wide.
    fn push_text(out: &mut Vec<u8>, c: char, width: usize) {
        // Draw a tab as spaces, which wrap like other characters.
        if c == '\t' {
            out.resize(out.len() + width, b' ');
            return;
        }

        let mut buf = [0u8; 4];
        out.extend_from_slice(c.encode_utf8(&mut buf).as_bytes());
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn chars(text: &str) -> Vec<char> {
        text.chars().collect()
    }

    fn view<'a>(prompt: &'a [u8], text: &'a [char], columns: usize) -> View<'a> {
        View {
            prompt,
            continuation: false,
            text,
            styles: &[],
            columns,
        }
    }

    #[test]
    fn fresh_line_fills_a_row() {
        assert_eq!(fresh_line(4), b"\x1b[7m%\x1b[0m   \r");
    }

    #[test]
    fn simple_line() {
        let mut r = Renderer::new();
        let out = r.draw(&view(b"$ ", &chars("ab"), 80), 1, &[]);
        assert_eq!(
            out,
            b"\x1b[?2026h\x1b[?25l\r\x1b[J\x1b]133;A;cl=line;redraw=0\x1b\\$ \x1b]133;B\x1b\\ab\r\x1b[3C\x1b[?25h\x1b[?2026l"
        );
        assert_eq!(r.row, 0);
    }

    #[test]
    fn continuation_lines_are_secondary_prompts() {
        let mut r = Renderer::new();
        let mut view = view(b"> ", &[], 80);
        view.continuation = true;
        let text = String::from_utf8(r.draw(&view, 0, &[])).unwrap();
        assert!(text.contains("\x1b]133;A;k=s;cl=line;redraw=0\x1b\\> \x1b]133;B\x1b\\"));
    }

    #[test]
    fn prompt_escapes_have_no_width() {
        let mut pos = Pos::new(80);
        pos.advance_prompt(b"\x1b[1;32mok\x1b[0m> ");
        assert_eq!((pos.row, pos.col), (0, 4));

        let mut pos = Pos::new(80);
        pos.advance_prompt(b"\x1b]0;title\x07abc\nd> ");
        assert_eq!((pos.row, pos.col), (1, 3));
    }

    #[test]
    fn wraps_at_the_last_column() {
        let mut r = Renderer::new();
        // 2 + 8 characters fill a 10-column terminal exactly.
        let out = r.draw(&view(b"$ ", &chars("12345678"), 10), 8, &[]);
        assert_eq!(
            out,
            b"\x1b[?2026h\x1b[?25l\r\x1b[J\x1b]133;A;cl=line;redraw=0\x1b\\$ \x1b]133;B\x1b\\12345678 \r\r\x1b[?25h\x1b[?2026l"
        );
        assert_eq!(r.row, 1);

        // The next draw starts by going up one row.
        let out = r.draw(&view(b"$ ", &chars("123456789"), 10), 9, &[]);
        assert!(out.starts_with(b"\x1b[?2026h\x1b[?25l\x1b[1A\r\x1b[J"));
        assert!(out.ends_with(b"\r\x1b[1C\x1b[?25h\x1b[?2026l"));
    }

    #[test]
    fn cursor_in_the_middle_of_wrapped_line() {
        let mut r = Renderer::new();
        let out = r.draw(&view(b"$ ", &chars("123456789ab"), 10), 1, &[]);
        // The cursor is on the first row, two rows above the end.
        assert!(out.ends_with(b"\x1b[1A\r\x1b[3C\x1b[?25h\x1b[?2026l"));
        assert_eq!(r.row, 0);
    }

    #[test]
    fn wide_chars() {
        let mut r = Renderer::new();
        let out = r.draw(&view(b"$ ", &chars("あい"), 80), 2, &[]);
        assert!(out.ends_with(b"\r\x1b[6C\x1b[?25h\x1b[?2026l"));
    }

    #[test]
    fn tabs_are_drawn_as_spaces() {
        let mut r = Renderer::new();
        let out = r.draw(&view(b"$ ", &chars("a\tb"), 80), 3, &[]);
        let text = String::from_utf8(out).unwrap();
        assert!(text.contains("\\a     b\r\x1b[9C"), "{:?}", text);
    }

    #[test]
    fn styles_change_only_where_they_differ() {
        let mut r = Renderer::new();
        let text = chars("ls a");
        let mut view = view(b"$ ", &text, 80);
        let styles = [Style::Command, Style::Command, Style::Plain, Style::Plain];
        view.styles = &styles;
        let out = String::from_utf8(r.draw(&view, 4, &[])).unwrap();
        assert!(out.contains("\x1b\\\x1b[0;32mls\x1b[0m a\r"), "{:?}", out);

        // The style is reset after the line.
        let styles = [Style::Plain, Style::Plain, Style::Plain, Style::Missing];
        view.styles = &styles;
        let out = String::from_utf8(r.draw(&view, 4, &[])).unwrap();
        assert!(out.contains("ls \x1b[0;31ma\x1b[0m\r"), "{:?}", out);
    }

    #[test]
    fn counts_rows_of_the_line() {
        assert_eq!(view(b"$ ", &chars("ab"), 10).rows(), 1);
        assert_eq!(view(b"$ ", &chars("12345678"), 10).rows(), 2);
        assert_eq!(view(b"a\n$ ", &chars("123456789"), 10).rows(), 3);
    }

    #[test]
    fn rows_below_the_line() {
        let mut r = Renderer::new();
        let below = vec!["one".to_string(), "two".to_string()];
        let out = r.draw(&view(b"$ ", &chars("ab"), 80), 1, &below);
        let text = String::from_utf8(out).unwrap();

        // The rows follow the line, and the cursor goes back up two rows.
        assert!(text.contains("B\x1b\\ab\r\none\r\ntwo\x1b[2A\r\x1b[3C"), "{:?}", text);

        // The next draw starts at the cursor row and erases the rows.
        let out = r.draw(&view(b"$ ", &chars("ab"), 80), 1, &[]);
        let text = String::from_utf8(out).unwrap();
        assert!(text.contains("\r\x1b[J\x1b]133;A;cl=line;redraw=0\x1b\\$ \x1b]133;B\x1b\\ab"));
    }

    #[test]
    fn finish_shows_cursor_after_suffix() {
        let mut r = Renderer::new();
        let out = r.finish(&view(b"$ ", &chars("ab"), 80), b"^C");
        assert_eq!(
            out,
            b"\x1b[?2026h\x1b[?25l\r\x1b[J\x1b]133;A;cl=line;redraw=0\x1b\\$ \x1b]133;B\x1b\\ab\r\x1b[4C^C\r\n\x1b[?25h\x1b[?2026l"
        );
        assert_eq!(r.row, 0);
    }
}
