//! Interactive line editing.
//!
//! `LineEditor::read_line` shows a prompt and lets the user edit one line
//! in raw mode. The pieces are kept apart so that they can grow
//! independently:
//!
//! - `buffer`: the text being edited and the cursor.
//! - `format`: prompt formats and rendering them.
//! - `git`: the git status in the prompt.
//! - `watcher`: watching a directory for changes (here, the git directory).
//! - `key`: decoding terminal input into key presses.
//! - `render`: drawing the prompt and the line.
//! - `highlight`: syntax highlighting of the line.
//! - `mark`: semantic prompt marks for the terminal (OSC 133).
//! - `menu`: a generic menu to pick an item from, drawn under the line.
//! - `crate::complete`: Tab completion (the editor only applies its result).
//! - `terminal`: raw mode and other low-level terminal access.
mod buffer;
pub mod format;
mod git;
mod highlight;
mod key;
mod mark;
pub mod menu;
mod render;
mod terminal;
mod watcher;

use std::mem;

use crate::complete;
use crate::complete::Completion;
use crate::complete::Outcome;
use crate::job::JobWatch;
use crate::signal;
use buffer::Buffer;
use format::DefaultPrompt;
use highlight::Highlighter;
use highlight::Style;
use key::Event;
use key::Key;
use key::KeyReader;
use menu::Menu;
use menu::Step;
use render::Renderer;
use render::View;
use terminal::RawMode;
use terminal::Ready;
use watcher::Watcher;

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
    /// The shell state used for Tab completion.
    pub completion: complete::Env,
    /// The earlier lines of the command being typed, with their newlines.
    pub earlier: Vec<char>,
    /// The working directory reported to the terminal, if known.
    pub cwd: Option<Vec<u8>>,
    /// Draw the line without colors (`NO_COLOR` is set).
    pub no_color: bool,
    /// The built-in prompt if PS1 is not set. It is drawn again when the
    /// repository it shows changes.
    pub default_prompt: Option<DefaultPrompt>,
    /// Watches the git directory the default prompt shows.
    git_watcher: Watcher,
    /// The input is pasted text: a tab is just a character.
    pasting: bool,
    /// The last line was read by the editor, so the terminal has the marks
    /// of its prompt.
    marked: bool,
    /// The mark of the start of a command was sent, and its end wasn't.
    running: bool,
}

impl LineEditor {
    pub fn new() -> LineEditor {
        LineEditor::default()
    }

    /// Reads one line from the terminal `fd`.
    pub fn read_line(&mut self, fd: i32, prompt: &[u8]) -> ReadLine {
        let Some(_raw_mode) = RawMode::enter(fd) else {
            self.marked = false;
            return ReadLine::Unavailable;
        };

        self.marked = true;

        // Report the working directory once per command.
        if self.earlier.is_empty() {
            self.report_cwd();
        }

        // A paste may span lines, but a command may have read the rest of it.
        let keys = KeyReader::new(fd);
        if !keys.wait(0) {
            self.pasting = false;
        }

        // Watch the repository shown in the prompt, or stop watching.
        if self.earlier.is_empty() {
            let mut git_dir = None;
            if let Some(default_prompt) = &self.default_prompt {
                git_dir = default_prompt.git_dir();
            }

            self.git_watcher.watch(git_dir.as_deref());
        }

        let mut line = Line {
            prompt: prompt.to_vec(),
            continuation: !self.earlier.is_empty(),
            earlier: self.earlier.clone(),
            buffer: Buffer::new(),
            menu: None,
            renderer: Renderer::new(),
            highlighter: None,
        };

        // Highlight the line unless colors are turned off.
        if !self.no_color {
            line.highlighter = Some(Highlighter::new(&self.completion));
        }

        let columns = terminal::columns(OUTPUT_FD);
        crate::io::write_all(OUTPUT_FD, &render::fresh_line(columns));
        line.redraw();
        loop {
            let event = self.wait_event(&keys, &mut line);
            let key = match event {
                Event::Key(key) => key,
                Event::Eof => {
                    crate::io::write_all(OUTPUT_FD, b"\r\n");
                    return ReadLine::Eof;
                }
                Event::Interrupt => {
                    line.finish(b"^C");
                    return ReadLine::Interrupted;
                }
            };

            // While the menu is open, it takes the keys it knows.
            if line.menu_key(key) {
                line.redraw();
                continue;
            }

            match self.handle_key(key, &mut line) {
                Action::Continue => {}
                Action::Accept => break,
                Action::Eof => {
                    line.finish(b"");
                    return ReadLine::Eof;
                }
            }

            // While pasting, draw only after the last character.
            if !keys.wait(0) {
                line.redraw();
            }
        }

        line.finish(b"");

        self.earlier.extend_from_slice(line.buffer.chars());
        self.earlier.push('\n');

        let mut bytes = line.buffer.to_bytes();
        bytes.push(b'\n');
        ReadLine::Line(bytes)
    }

    /// Tells the terminal the working directory.
    fn report_cwd(&self) {
        use std::os::unix::ffi::OsStringExt;

        let Some(cwd) = &self.cwd else {
            return;
        };

        let host = match nix::unistd::gethostname() {
            Ok(host) => host.into_vec(),
            Err(_) => Vec::new(),
        };

        crate::io::write_all(OUTPUT_FD, &mark::working_directory(&host, cwd));
    }

    /// Tells the terminal that the command just read starts running.
    pub fn start_command(&mut self) {
        if self.marked {
            crate::io::write_all(OUTPUT_FD, mark::COMMAND_START);
            self.running = true;
        }
    }

    /// Tells the terminal that the command has finished with `status`.
    pub fn end_command(&mut self, status: i32) {
        if self.running {
            crate::io::write_all(OUTPUT_FD, &mark::command_end(status));
            self.running = false;
        }
    }

    /// Waits for a key press, reporting jobs that finish and redrawing the
    /// prompt when the repository changes meanwhile.
    fn wait_event(&mut self, keys: &KeyReader, line: &mut Line) -> Event {
        loop {
            // Wake up periodically only to check watched jobs.
            let mut timeout_ms = -1;
            if !self.watches.is_empty() {
                timeout_ms = JOB_POLL_MS;
            }

            match keys.wait_with(self.git_watcher.fd(), timeout_ms) {
                Ready::Input => return keys.read(),
                Ready::Other => self.refresh_prompt(line),
                Ready::None => {
                    // The wait may have been interrupted by Ctrl-C.
                    if signal::take(libc::SIGINT) {
                        return Event::Interrupt;
                    }

                    self.report_finished_jobs(line);
                }
            }
        }
    }

    /// Reports the watched jobs which have finished.
    fn report_finished_jobs(&mut self, line: &mut Line) {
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
            line.finish(b"");
            crate::io::write_all(OUTPUT_FD, messages.as_bytes());
            line.redraw();
        }
    }

    /// Draws the default prompt again if the repository it shows changed.
    fn refresh_prompt(&mut self, line: &mut Line) {
        // Consume the events even if the prompt is not redrawn.
        if !self.git_watcher.drain() || line.continuation {
            return;
        }

        let Some(default_prompt) = &self.default_prompt else {
            return;
        };

        // Most changes in the git directory do not change the prompt.
        let prompt = default_prompt.render();
        if prompt == line.prompt {
            return;
        }

        line.prompt = prompt;
        line.redraw();
    }

    fn handle_key(&mut self, key: Key, line: &mut Line) -> Action {
        let buffer = &mut line.buffer;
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
                line.renderer.reset();
            }
            Key::PasteStart => self.pasting = true,
            Key::PasteEnd => self.pasting = false,
            Key::Tab if self.pasting => buffer.insert('\t'),
            Key::Tab => self.complete(line),
            _ => {}
        }

        Action::Continue
    }

    /// Completes the word before the cursor, or opens the menu.
    fn complete(&self, line: &mut Line) {
        let buffer = &mut line.buffer;

        // Complete in the whole command, including its earlier lines.
        let offset = self.earlier.len();
        let mut text = self.earlier.clone();
        text.extend_from_slice(buffer.chars());
        let result = Completion::new(&text, offset + buffer.cursor(), &self.completion);

        // The earlier lines can no longer be changed.
        if result.start < offset {
            return;
        }

        let start = result.start - offset;
        match result.outcome {
            Outcome::None => {}
            Outcome::Insert(text) => buffer.replace_to_cursor(start, &text),
            Outcome::List(items) => {
                // Open the menu with the first item selected.
                let original: String = buffer.chars()[start..buffer.cursor()].iter().collect();
                let menu = Menu::new(items, start, original);
                buffer.replace_to_cursor(start, menu.insert_text());
                line.menu = Some(menu);
            }
        }
    }
}

/// The line being edited, and what is needed to draw it.
struct Line {
    prompt: Vec<u8>,
    /// The line continues a command (the prompt is PS2).
    continuation: bool,
    /// The earlier lines of the command, with their newlines.
    earlier: Vec<char>,
    buffer: Buffer,
    menu: Option<Menu>,
    renderer: Renderer,
    /// None if the line is drawn without colors.
    highlighter: Option<Highlighter>,
}

impl Line {
    /// Returns the style of each character of the line, or nothing to draw
    /// it plain.
    fn styles(&mut self) -> Vec<Style> {
        let Some(highlighter) = &mut self.highlighter else {
            return Vec::new();
        };

        // Highlight the whole command, as a quote may be open since an earlier line.
        let mut text = self.earlier.clone();
        text.extend_from_slice(self.buffer.chars());
        highlighter.styles(&text, self.earlier.len())
    }

    fn redraw(&mut self) {
        let styles = self.styles();
        let view = View {
            prompt: &self.prompt,
            continuation: self.continuation,
            text: self.buffer.chars(),
            styles: &styles,
            columns: terminal::columns(OUTPUT_FD),
        };

        let mut below = Vec::new();
        if let Some(menu) = &mut self.menu {
            below = menu.rows(view.columns, terminal::rows(OUTPUT_FD), view.rows());
        }

        let out = self.renderer.draw(&view, self.buffer.cursor(), &below);
        crate::io::write_all(OUTPUT_FD, &out);
    }

    /// Draws the line without the menu, and moves to the next row.
    fn finish(&mut self, suffix: &[u8]) {
        let styles = self.styles();
        let view = View {
            prompt: &self.prompt,
            continuation: self.continuation,
            text: self.buffer.chars(),
            styles: &styles,
            columns: terminal::columns(OUTPUT_FD),
        };

        let out = self.renderer.finish(&view, suffix);
        crate::io::write_all(OUTPUT_FD, &out);
    }

    /// Handles a key press for the open menu. Returns false if there is no
    /// menu or the key is for the line.
    fn menu_key(&mut self, key: Key) -> bool {
        let Some(menu) = &mut self.menu else {
            return false;
        };

        let step = menu.key(key, terminal::columns(OUTPUT_FD));
        match step {
            Step::Select => self.buffer.replace_to_cursor(menu.start(), menu.insert_text()),
            Step::Cancel => self.buffer.replace_to_cursor(menu.start(), menu.original()),
            Step::Stay | Step::Accept | Step::Pass => {}
        }

        if matches!(step, Step::Accept | Step::Cancel | Step::Pass) {
            self.menu = None;
        }

        step != Step::Pass
    }
}
