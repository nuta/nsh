//! The line being edited: characters and a cursor.

pub struct Buffer {
    chars: Vec<char>,
    /// The cursor position as an index into `chars` (`0..=len`).
    cursor: usize,
}

fn is_word_char(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

impl Buffer {
    pub fn new() -> Buffer {
        Buffer {
            chars: Vec::new(),
            cursor: 0,
        }
    }

    pub fn chars(&self) -> &[char] {
        &self.chars
    }

    pub fn cursor(&self) -> usize {
        self.cursor
    }

    pub fn is_empty(&self) -> bool {
        self.chars.is_empty()
    }

    pub fn to_bytes(&self) -> Vec<u8> {
        let text: String = self.chars.iter().collect();
        text.into_bytes()
    }

    pub fn insert(&mut self, c: char) {
        self.chars.insert(self.cursor, c);
        self.cursor += 1;
    }

    /// Replaces the whole text, leaving the cursor at the end.
    pub fn set(&mut self, text: &str) {
        self.chars = text.chars().collect();
        self.cursor = self.chars.len();
    }

    /// Replaces the text from `start` to the cursor, leaving the cursor
    /// after the new text.
    pub fn replace_to_cursor(&mut self, start: usize, text: &str) {
        let start = start.min(self.cursor);
        let new: Vec<char> = text.chars().collect();
        let len = new.len();
        self.chars.splice(start..self.cursor, new);
        self.cursor = start + len;
    }

    /// Deletes the character before the cursor.
    pub fn backspace(&mut self) {
        if self.cursor > 0 {
            self.cursor -= 1;
            self.chars.remove(self.cursor);
        }
    }

    /// Deletes the character under the cursor.
    pub fn delete(&mut self) {
        if self.cursor < self.chars.len() {
            self.chars.remove(self.cursor);
        }
    }

    pub fn move_left(&mut self) {
        if self.cursor > 0 {
            self.cursor -= 1;
        }
    }

    pub fn move_right(&mut self) {
        if self.cursor < self.chars.len() {
            self.cursor += 1;
        }
    }

    pub fn move_home(&mut self) {
        self.cursor = 0;
    }

    pub fn move_end(&mut self) {
        self.cursor = self.chars.len();
    }

    /// Moves to the start of the previous word.
    pub fn move_word_left(&mut self) {
        while self.cursor > 0 && !is_word_char(self.chars[self.cursor - 1]) {
            self.cursor -= 1;
        }

        while self.cursor > 0 && is_word_char(self.chars[self.cursor - 1]) {
            self.cursor -= 1;
        }
    }

    /// Moves to the end of the next word.
    pub fn move_word_right(&mut self) {
        while self.cursor < self.chars.len() && !is_word_char(self.chars[self.cursor]) {
            self.cursor += 1;
        }

        while self.cursor < self.chars.len() && is_word_char(self.chars[self.cursor]) {
            self.cursor += 1;
        }
    }

    /// Deletes from the cursor to the end of the line.
    pub fn kill_to_end(&mut self) {
        self.chars.truncate(self.cursor);
    }

    /// Deletes from the start of the line to the cursor.
    pub fn kill_to_start(&mut self) {
        self.chars.drain(..self.cursor);
        self.cursor = 0;
    }

    /// Deletes the whitespace-delimited word before the cursor.
    pub fn kill_word_back(&mut self) {
        let end = self.cursor;
        while self.cursor > 0 && self.chars[self.cursor - 1].is_whitespace() {
            self.cursor -= 1;
        }

        while self.cursor > 0 && !self.chars[self.cursor - 1].is_whitespace() {
            self.cursor -= 1;
        }

        self.chars.drain(self.cursor..end);
    }

    /// Swaps the two characters around the cursor (at the end of the line,
    /// the last two).
    pub fn transpose(&mut self) {
        if self.chars.len() < 2 || self.cursor == 0 {
            return;
        }

        if self.cursor == self.chars.len() {
            self.cursor -= 1;
        }

        self.chars.swap(self.cursor - 1, self.cursor);
        self.cursor += 1;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn buffer(text: &str, cursor: usize) -> Buffer {
        Buffer {
            chars: text.chars().collect(),
            cursor,
        }
    }

    fn text(buffer: &Buffer) -> String {
        buffer.chars().iter().collect()
    }

    #[test]
    fn insert_and_delete() {
        let mut b = Buffer::new();
        b.insert('a');
        b.insert('c');
        b.move_left();
        b.insert('b');
        assert_eq!(text(&b), "abc");
        assert_eq!(b.cursor(), 2);

        b.backspace();
        assert_eq!(text(&b), "ac");
        b.delete();
        assert_eq!(text(&b), "a");
        b.delete();
        assert_eq!(text(&b), "a");
    }

    #[test]
    fn replace_to_cursor() {
        let mut b = buffer("ls fo bar", 5);
        b.replace_to_cursor(3, "foo ");
        assert_eq!(text(&b), "ls foo  bar");
        assert_eq!(b.cursor(), 7);

        let mut b = buffer("ls", 2);
        b.replace_to_cursor(2, "あ");
        assert_eq!(text(&b), "lsあ");
        assert_eq!(b.cursor(), 3);
    }

    #[test]
    fn edges_do_nothing() {
        let mut b = Buffer::new();
        b.backspace();
        b.delete();
        b.move_left();
        b.move_right();
        b.transpose();
        assert!(b.is_empty());
        assert_eq!(b.cursor(), 0);
    }

    #[test]
    fn multibyte() {
        let mut b = Buffer::new();
        for c in "aあb".chars() {
            b.insert(c);
        }

        b.move_left();
        b.backspace();
        assert_eq!(text(&b), "ab");
        assert_eq!(b.to_bytes(), b"ab");
    }

    #[test]
    fn word_motion() {
        let mut b = buffer("foo  bar_baz qux", 16);
        b.move_word_left();
        assert_eq!(b.cursor(), 13);
        b.move_word_left();
        assert_eq!(b.cursor(), 5);
        b.move_word_left();
        assert_eq!(b.cursor(), 0);
        b.move_word_right();
        assert_eq!(b.cursor(), 3);
        b.move_word_right();
        assert_eq!(b.cursor(), 12);
    }

    #[test]
    fn kill() {
        let mut b = buffer("echo foo bar", 8);
        b.kill_to_end();
        assert_eq!(text(&b), "echo foo");

        b.kill_word_back();
        assert_eq!(text(&b), "echo ");
        b.kill_word_back();
        assert_eq!(text(&b), "");

        let mut b = buffer("abc def", 4);
        b.kill_to_start();
        assert_eq!(text(&b), "def");
        assert_eq!(b.cursor(), 0);
    }

    #[test]
    fn transpose() {
        let mut b = buffer("abc", 3);
        b.transpose();
        assert_eq!(text(&b), "acb");
        assert_eq!(b.cursor(), 3);

        let mut b = buffer("abc", 1);
        b.transpose();
        assert_eq!(text(&b), "bac");
        assert_eq!(b.cursor(), 2);
    }
}
