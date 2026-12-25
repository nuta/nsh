//! A scrollable list of rows with a cursor.
use crate::scroll::Scroller;

/// The number of rows to keep above and below the cursor.
const CURSOR_MARGIN: usize = 3;

pub struct Pane {
    /// The selected row.
    pub cursor: usize,
    pub scroller: Scroller,
    /// The number of rows.
    len: usize,
    /// The number of rows visible at once.
    height: usize,
}

impl Pane {
    pub fn new() -> Pane {
        Pane {
            cursor: 0,
            scroller: Scroller::new(),
            len: 0,
            height: 1,
        }
    }

    pub fn len(&self) -> usize {
        self.len
    }

    pub fn height(&self) -> usize {
        self.height
    }

    /// Updates the sizes, keeping the cursor visible.
    pub fn resize(&mut self, len: usize, height: usize) {
        self.len = len;
        self.height = height;
        self.cursor = self.cursor.min(self.last());
        self.scroller.set_max(len.saturating_sub(height));
        self.show_cursor();
        self.scroller.finish();
    }

    fn last(&self) -> usize {
        self.len.saturating_sub(1)
    }

    fn margin(&self) -> usize {
        CURSOR_MARGIN.min((self.height - 1) / 2)
    }

    /// Returns the first and the last rows where the cursor can be without
    /// scrolling the screen.
    pub fn cursor_range(&self) -> (usize, usize) {
        let top = self.scroller.target();
        let mut first = top;
        if top > 0 {
            first += self.margin();
        }

        let mut last = self.last();
        if top + self.height <= last {
            last = top + self.height - 1 - self.margin();
        }

        (first, last)
    }

    /// Scrolls the screen, taking the cursor along if it goes out.
    pub fn scroll(&mut self, rows: i64) {
        self.scroller.scroll_by(rows);
        let (first, last) = self.cursor_range();
        self.cursor = self.cursor.clamp(first, last);
    }

    /// Scrolls the screen and the cursor together.
    pub fn scroll_page(&mut self, rows: i64) {
        self.cursor = (self.cursor as i64 + rows).clamp(0, self.last() as i64) as usize;
        self.scroll(rows);
    }

    pub fn move_cursor(&mut self, rows: i64) {
        self.cursor = (self.cursor as i64 + rows).clamp(0, self.last() as i64) as usize;
        self.show_cursor();
    }

    /// Scrolls to where the cursor is visible.
    pub fn show_cursor(&mut self) {
        let margin = self.margin();
        let top = self.scroller.target();
        if self.cursor < top + margin {
            self.scroller.scroll_to(self.cursor.saturating_sub(margin));
        } else if self.cursor + margin >= top + self.height {
            self.scroller
                .scroll_to(self.cursor + margin + 1 - self.height);
        }
    }
}
