//! Decodes bytes from the terminal into key presses.
use std::str;

use crate::prompt::terminal;
use crate::prompt::terminal::Byte;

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

pub enum Event {
    Key(Key),
    /// The end of input.
    Eof,
    /// SIGINT (Ctrl-C) arrived.
    Interrupt,
}

/// Reads the next key press.
pub fn read_key(fd: i32) -> Event {
    match read_key_inner(fd) {
        Ok(key) => Event::Key(key),
        Err(event) => event,
    }
}

/// Reads one byte in the middle of a key press.
fn next_byte(fd: i32) -> Result<u8, Event> {
    match terminal::read_byte(fd) {
        Byte::Byte(byte) => Ok(byte),
        Byte::Eof => Err(Event::Eof),
        Byte::Interrupted => Err(Event::Interrupt),
    }
}

fn read_key_inner(fd: i32) -> Result<Key, Event> {
    let byte = next_byte(fd)?;
    match byte {
        b'\r' | b'\n' => Ok(Key::Enter),
        b'\t' => Ok(Key::Tab),
        0x08 | 0x7f => Ok(Key::Backspace),
        0x1b => read_escape(fd),
        // Ctrl-A is 0x01, and so on.
        0x01..=0x1a => Ok(Key::Ctrl((byte + b'a' - 1) as char)),
        0x20..=0x7e => Ok(Key::Char(byte as char)),
        0xc0..=0xf7 => read_utf8(fd, byte),
        _ => Ok(Key::Unknown),
    }
}

/// Reads the rest of a multibyte UTF-8 character.
fn read_utf8(fd: i32, lead: u8) -> Result<Key, Event> {
    let len = match lead {
        0xc0..=0xdf => 2,
        0xe0..=0xef => 3,
        _ => 4,
    };

    let mut bytes = vec![lead];
    for _ in 1..len {
        bytes.push(next_byte(fd)?);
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
fn read_escape(fd: i32) -> Result<Key, Event> {
    // A lone ESC is not followed by anything.
    if !terminal::wait_readable(fd, ESCAPE_TIMEOUT_MS) {
        return Ok(Key::Escape);
    }

    let byte = next_byte(fd)?;
    match byte {
        b'[' => read_csi(fd),
        b'O' => {
            let byte = next_byte(fd)?;
            Ok(csi_key("", byte))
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
fn read_csi(fd: i32) -> Result<Key, Event> {
    let mut params = String::new();
    loop {
        let byte = next_byte(fd)?;
        match byte {
            // Parameter and intermediate bytes.
            0x20..=0x3f if params.len() < 32 => params.push(byte as char),
            0x40..=0x7e => return Ok(csi_key(&params, byte)),
            _ => return Ok(Key::Unknown),
        }
    }
}

/// Maps a control sequence to a key.
fn csi_key(params: &str, final_byte: u8) -> Key {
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn arrows() {
        assert_eq!(csi_key("", b'C'), Key::Right);
        assert_eq!(csi_key("", b'D'), Key::Left);
    }

    #[test]
    fn up_down_and_back_tab() {
        assert_eq!(csi_key("", b'A'), Key::Up);
        assert_eq!(csi_key("", b'B'), Key::Down);
        assert_eq!(csi_key("", b'Z'), Key::BackTab);
    }

    #[test]
    fn modified_arrows() {
        assert_eq!(csi_key("1;5", b'C'), Key::WordRight);
        assert_eq!(csi_key("1;3", b'D'), Key::WordLeft);
        assert_eq!(csi_key("1;2", b'C'), Key::Right);
    }

    #[test]
    fn tilde_keys() {
        assert_eq!(csi_key("3", b'~'), Key::Delete);
        assert_eq!(csi_key("1", b'~'), Key::Home);
        assert_eq!(csi_key("4", b'~'), Key::End);
        assert_eq!(csi_key("200", b'~'), Key::PasteStart);
        assert_eq!(csi_key("201", b'~'), Key::PasteEnd);
        assert_eq!(csi_key("99", b'~'), Key::Unknown);
    }
}
