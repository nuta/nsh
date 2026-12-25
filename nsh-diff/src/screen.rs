//! What the terminal shows now, to update only what has changed.
use crate::terminal::Terminal;

pub struct Screen {
    rows: Vec<String>,
    /// The first row of the document on the screen.
    top: usize,
}

impl Screen {
    pub fn new() -> Screen {
        Screen {
            rows: Vec::new(),
            top: 0,
        }
    }

    /// Clears the terminal to draw everything again.
    pub fn clear(&mut self, height: usize) {
        Terminal::write(b"\x1b[0m\x1b[2J");
        self.rows = vec![String::new(); height];
    }

    /// Sets the top row without scrolling, to show something else.
    pub fn set_top(&mut self, top: usize) {
        self.top = top;
    }

    /// Updates the terminal. The first `body` rows are the ones which scroll.
    pub fn draw(&mut self, rows: Vec<String>, body: usize, top: usize) {
        let mut out = self.scroll(body, top);
        for (i, row) in rows.iter().enumerate() {
            if *row != self.rows[i] {
                out += &format!("\x1b[{};1H{}\x1b[K", i + 1, row);
            }
        }

        self.rows = rows;
        if !out.is_empty() {
            // Show the whole frame at once (synchronized output).
            Terminal::write(format!("\x1b[?2026h{}\x1b[?2026l", out).as_bytes());
        }
    }

    /// Lets the terminal move the rows which are still visible. Returns the
    /// control sequences to do so.
    fn scroll(&mut self, body: usize, top: usize) -> String {
        let is_down = top > self.top;
        let distance = top.abs_diff(self.top);
        self.top = top;
        if distance == 0 || distance >= body {
            return String::new();
        }

        let rows = &mut self.rows[..body];
        let command = if is_down {
            rows.rotate_left(distance);
            rows[body - distance..].fill(String::new());
            'S'
        } else {
            rows.rotate_right(distance);
            rows[..distance].fill(String::new());
            'T'
        };

        // Only scroll the body, by setting the scroll region.
        format!("\x1b[1;{}r\x1b[{}{}\x1b[r", body, distance, command)
    }
}
