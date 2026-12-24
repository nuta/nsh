//! Decodes bytes from the terminal into key presses.
use std::str;

use crate::prompt::terminal;
use crate::prompt::terminal::Byte;
use crate::prompt::terminal::Ready;

/// How long to wait for the rest of an escape sequence.
const ESCAPE_TIMEOUT_MS: i32 = 50;

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Key {
    Char(char),
    /// Ctrl plus a lowercase letter (e.g. `Ctrl('a')`).
    Ctrl(char),
    Enter,
    Tab,
    /// Shift-Tab.
    BackTab,
    Escape,
    Backspace,
    Delete,
    Left,
    Right,
    Up,
    Down,
    Home,
    End,
    WordLeft,
    WordRight,
    /// The terminal starts sending pasted text.
    PasteStart,
    PasteEnd,
    Unknown,
}

impl Key {
    /// Maps a control sequence to a key.
    fn from_csi(params: &str, final_byte: u8) -> Key {
        // Parameters are separated by `;`. The second one is the modifier
        // (3: Alt, 5: Ctrl) as in `ESC [ 1 ; 5 C`.
        let mut fields = params.split(';');
        let first = fields.next().unwrap_or("");
        let modifier = fields.next().unwrap_or("");
        let word = modifier == "3" || modifier == "5";

        match final_byte {
            b'C' if word => Key::WordRight,
            b'C' => Key::Right,
            b'D' if word => Key::WordLeft,
            b'D' => Key::Left,
            b'A' => Key::Up,
            b'B' => Key::Down,
            b'Z' => Key::BackTab,
            b'H' => Key::Home,
            b'F' => Key::End,
            b'~' => match first {
                "1" | "7" => Key::Home,
                "3" => Key::Delete,
                "4" | "8" => Key::End,
                "200" => Key::PasteStart,
                "201" => Key::PasteEnd,
                _ => Key::Unknown,
            },
            _ => Key::Unknown,
        }
    }
}

pub enum Event {
    Key(Key),
    /// The end of input.
    Eof,
    /// SIGINT (Ctrl-C) arrived.
    Interrupt,
}

/// Reads key presses from the terminal `fd`.
pub struct KeyReader {
    fd: i32,
}

impl KeyReader {
    pub fn new(fd: i32) -> KeyReader {
        KeyReader { fd }
    }

    /// Waits until there is input, for at most `timeout_ms` milliseconds.
    /// Returns false if there is none.
    pub fn wait(&self, timeout_ms: i32) -> bool {
        crate::io::wait_readable(self.fd, timeout_ms)
    }

    /// Waits until there is input or `other_fd` is readable, for at most
    /// `timeout_ms` milliseconds (forever if negative). A negative `other_fd`
    /// is ignored.
    pub fn wait_with(&self, other_fd: i32, timeout_ms: i32) -> Ready {
        terminal::wait_either(self.fd, other_fd, timeout_ms)
    }

    /// Reads the next key press.
    pub fn read(&self) -> Event {
        match self.key() {
            Ok(key) => Event::Key(key),
            Err(event) => event,
        }
    }

    /// Reads one byte in the middle of a key press.
    fn next_byte(&self) -> Result<u8, Event> {
        match terminal::read_byte(self.fd) {
            Byte::Byte(byte) => Ok(byte),
            Byte::Eof => Err(Event::Eof),
            Byte::Interrupted => Err(Event::Interrupt),
        }
    }

    fn key(&self) -> Result<Key, Event> {
        let byte = self.next_byte()?;
        match byte {
            b'\r' | b'\n' => Ok(Key::Enter),
            b'\t' => Ok(Key::Tab),
            0x08 | 0x7f => Ok(Key::Backspace),
            0x1b => self.escape(),
            // Ctrl-A is 0x01, and so on.
            0x01..=0x1a => Ok(Key::Ctrl((byte + b'a' - 1) as char)),
            0x20..=0x7e => Ok(Key::Char(byte as char)),
            0xc0..=0xf7 => self.utf8(byte),
            _ => Ok(Key::Unknown),
        }
    }

    /// Reads the rest of a multibyte UTF-8 character.
    fn utf8(&self, lead: u8) -> Result<Key, Event> {
        let len = match lead {
            0xc0..=0xdf => 2,
            0xe0..=0xef => 3,
            _ => 4,
        };

        let mut bytes = vec![lead];
        for _ in 1..len {
            bytes.push(self.next_byte()?);
        }

        let Ok(text) = str::from_utf8(&bytes) else {
            return Ok(Key::Unknown);
        };

        match text.chars().next() {
            Some(c) => Ok(Key::Char(c)),
            None => Ok(Key::Unknown),
        }
    }

    /// Reads what follows an ESC byte.
    fn escape(&self) -> Result<Key, Event> {
        // A lone ESC is not followed by anything.
        if !self.wait(ESCAPE_TIMEOUT_MS) {
            return Ok(Key::Escape);
        }

        let byte = self.next_byte()?;
        match byte {
            b'[' => self.csi(),
            b'O' => {
                let byte = self.next_byte()?;
                Ok(Key::from_csi("", byte))
            }
            // Alt-b, Alt-f
            b'b' => Ok(Key::WordLeft),
            b'f' => Ok(Key::WordRight),
            // Alt-Backspace deletes a word like Ctrl-W.
            0x7f => Ok(Key::Ctrl('w')),
            _ => Ok(Key::Unknown),
        }
    }

    /// Reads a control sequence (`ESC [ params final`).
    fn csi(&self) -> Result<Key, Event> {
        let mut params = String::new();
        loop {
            let byte = self.next_byte()?;
            match byte {
                // Parameter and intermediate bytes.
                0x20..=0x3f if params.len() < 32 => params.push(byte as char),
                0x40..=0x7e => return Ok(Key::from_csi(&params, byte)),
                _ => return Ok(Key::Unknown),
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn arrows() {
        assert_eq!(Key::from_csi("", b'C'), Key::Right);
        assert_eq!(Key::from_csi("", b'D'), Key::Left);
    }

    #[test]
    fn up_down_and_back_tab() {
        assert_eq!(Key::from_csi("", b'A'), Key::Up);
        assert_eq!(Key::from_csi("", b'B'), Key::Down);
        assert_eq!(Key::from_csi("", b'Z'), Key::BackTab);
    }

    #[test]
    fn modified_arrows() {
        assert_eq!(Key::from_csi("1;5", b'C'), Key::WordRight);
        assert_eq!(Key::from_csi("1;3", b'D'), Key::WordLeft);
        assert_eq!(Key::from_csi("1;2", b'C'), Key::Right);
    }

    #[test]
    fn tilde_keys() {
        assert_eq!(Key::from_csi("3", b'~'), Key::Delete);
        assert_eq!(Key::from_csi("1", b'~'), Key::Home);
        assert_eq!(Key::from_csi("4", b'~'), Key::End);
        assert_eq!(Key::from_csi("200", b'~'), Key::PasteStart);
        assert_eq!(Key::from_csi("201", b'~'), Key::PasteEnd);
        assert_eq!(Key::from_csi("99", b'~'), Key::Unknown);
    }
}
