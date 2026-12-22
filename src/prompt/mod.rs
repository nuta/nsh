//! Interactive line editing.
//!
//! `LineEditor::read_line` shows a prompt and lets the user edit one line
//! in raw mode. The pieces are kept apart so that they can grow
//! independently:
//!
//! - `buffer`: the text being edited and the cursor.
//! - `format`: prompt formats (`Vec<Span>`) and rendering them.
//! - `key`: decoding terminal input into key presses.
//! - `render`: drawing the prompt and the line.
//! - `terminal`: raw mode and other low-level terminal access.
mod buffer;
pub mod format;
mod key;
mod render;
mod terminal;

use std::mem;

use crate::job::JobWatch;
use crate::signal;
use buffer::Buffer;
use key::Event;
use key::Key;
use render::Renderer;
use terminal::RawMode;

/// The file descriptor the prompt and the line are drawn on.
const OUTPUT_FD: i32 = 2;

/// How often to check whether watched jobs have finished.
const JOB_POLL_MS: i32 = 200;

pub enum ReadLine {
    /// A line including the trailing newline.
    Line(Vec<u8>),
    Eof,
    /// Ctrl-C was pressed: the whole command being typed is abandoned.
    Interrupted,
    /// The input is not a terminal: the caller should read it as is.
    Unavailable,
}

/// What to do after handling a key.
enum Action {
    Continue,
    Accept,
    Eof,
}

#[derive(Default)]
pub struct LineEditor {
    /// Background jobs to report as soon as they finish (`set -b`).
    pub watches: Vec<JobWatch>,
    /// The numbers of the jobs reported so far.
    pub reported_jobs: Vec<usize>,
}

impl LineEditor {
    pub fn new() -> LineEditor {
        LineEditor::default()
    }

    /// Reads one line from the terminal `fd`.
    pub fn read_line(&mut self, fd: i32, prompt: &[u8]) -> ReadLine {
        let Some(_raw_mode) = RawMode::enter(fd) else {
            return ReadLine::Unavailable;
        };

        let mut buffer = Buffer::new();
        let mut renderer = Renderer::new();
        let columns = terminal::columns(OUTPUT_FD);
        crate::io::write_all(OUTPUT_FD, &render::fresh_line(columns));
        self.redraw(&mut renderer, prompt, &buffer);
        loop {
            let event = self.wait_event(fd, prompt, &buffer, &mut renderer);
            let key = match event {
                Event::Key(key) => key,
                Event::Eof => {
                    crate::io::write_all(OUTPUT_FD, b"\r\n");
                    return ReadLine::Eof;
                }
                Event::Interrupt => {
                    let columns = terminal::columns(OUTPUT_FD);
                    let out = renderer.finish(prompt, buffer.chars(), b"^C", columns);
                    crate::io::write_all(OUTPUT_FD, &out);
                    return ReadLine::Interrupted;
                }
            };

            match self.handle_key(key, &mut buffer, &mut renderer) {
                Action::Continue => {}
                Action::Accept => break,
                Action::Eof => {
                    let columns = terminal::columns(OUTPUT_FD);
                    let out = renderer.finish(prompt, buffer.chars(), b"", columns);
                    crate::io::write_all(OUTPUT_FD, &out);
                    return ReadLine::Eof;
                }
            }

            // While pasting, draw only after the last character.
            if !terminal::wait_readable(fd, 0) {
                self.redraw(&mut renderer, prompt, &buffer);
            }
        }

        let columns = terminal::columns(OUTPUT_FD);
        let out = renderer.finish(prompt, buffer.chars(), b"", columns);
        crate::io::write_all(OUTPUT_FD, &out);

        let mut line = buffer.to_bytes();
        line.push(b'\n');
        ReadLine::Line(line)
    }

    /// Waits for a key press, reporting jobs that finish meanwhile.
    fn wait_event(
        &mut self,
        fd: i32,
        prompt: &[u8],
        buffer: &Buffer,
        renderer: &mut Renderer,
    ) -> Event {
        while !self.watches.is_empty() && !terminal::wait_readable(fd, JOB_POLL_MS) {
            if signal::take(libc::SIGINT) {
                return Event::Interrupt;
            }

            let mut messages = String::new();
            for watch in mem::take(&mut self.watches) {
                match watch.poll() {
                    Some(message) => {
                        messages.push_str(&message);
                        self.reported_jobs.push(watch.id);
                    }
                    None => self.watches.push(watch),
                }
            }

            // Leave the line as is, and draw it again below the messages.
            if !messages.is_empty() {
                let columns = terminal::columns(OUTPUT_FD);
                let out = renderer.finish(prompt, buffer.chars(), b"", columns);
                crate::io::write_all(OUTPUT_FD, &out);
                crate::io::write_all(OUTPUT_FD, messages.as_bytes());
                renderer.reset();
                self.redraw(renderer, prompt, buffer);
            }
        }

        key::read_key(fd)
    }

    fn redraw(&self, renderer: &mut Renderer, prompt: &[u8], buffer: &Buffer) {
        let columns = terminal::columns(OUTPUT_FD);
        let out = renderer.draw(prompt, buffer.chars(), buffer.cursor(), columns);
        crate::io::write_all(OUTPUT_FD, &out);
    }

    fn handle_key(&self, key: Key, buffer: &mut Buffer, renderer: &mut Renderer) -> Action {
        match key {
            Key::Char(c) => buffer.insert(c),
            Key::Enter => return Action::Accept,
            Key::Backspace | Key::Ctrl('h') => buffer.backspace(),
            Key::Delete => buffer.delete(),
            Key::Left | Key::Ctrl('b') => buffer.move_left(),
            Key::Right | Key::Ctrl('f') => buffer.move_right(),
            Key::Home | Key::Ctrl('a') => buffer.move_home(),
            Key::End | Key::Ctrl('e') => buffer.move_end(),
            Key::WordLeft => buffer.move_word_left(),
            Key::WordRight => buffer.move_word_right(),
            Key::Ctrl('d') => {
                // Ctrl-D ends the input only on an empty line.
                if buffer.is_empty() {
                    return Action::Eof;
                }

                buffer.delete();
            }
            Key::Ctrl('k') => buffer.kill_to_end(),
            Key::Ctrl('u') => buffer.kill_to_start(),
            Key::Ctrl('w') => buffer.kill_word_back(),
            Key::Ctrl('t') => buffer.transpose(),
            Key::Ctrl('l') => {
                crate::io::write_all(OUTPUT_FD, b"\x1b[H\x1b[2J");
                renderer.reset();
            }
            // Not supported yet: completion, etc.
            _ => {}
        }

        Action::Continue
    }
}
