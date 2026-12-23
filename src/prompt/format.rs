//! Prompt formats: a prompt is a list of spans rendered into bytes.
//!
//! The format is hard-coded for now (`Format::default`). A PS1 parser can
//! produce the same `Format` later.
use std::path::PathBuf;

use crate::prompt::git;

/// A piece of a prompt format.
#[derive(Debug, Clone, PartialEq)]
pub enum Span {
    /// Literal text.
    Text(Vec<u8>),
    /// Switches the foreground color.
    Color(Color),
    /// Resets colors and other attributes.
    Reset,
    /// The current directory, with HOME shown as `~`.
    Cwd,
    /// `[branch|action] ` in green inside a git repository, nothing outside.
    Git,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Color {
    Cyan,
    Green,
}

impl Color {
    fn escape(self) -> &'static [u8] {
        match self {
            Color::Cyan => b"\x1b[36m",
            Color::Green => b"\x1b[32m",
        }
    }
}

/// The shell state a prompt can show.
pub struct Context<'a> {
    pub cwd: &'a [u8],
    pub home: Option<&'a [u8]>,
    /// The repository the current directory is in, if any.
    pub git: Option<&'a git::Info>,
}

impl Context<'_> {
    /// Appends `[branch|action] ` in green if in a git repository.
    fn push_git(&self, out: &mut Vec<u8>) {
        let Some(info) = self.git else {
            return;
        };

        out.extend_from_slice(Color::Green.escape());
        out.push(b'[');
        out.extend_from_slice(&info.branch);
        if let Some(action) = info.action {
            out.push(b'|');
            out.extend_from_slice(action.as_bytes());
        }

        out.extend_from_slice(b"]\x1b[0m ");
    }

    /// Appends the current directory, showing HOME as `~`.
    fn push_cwd(&self, out: &mut Vec<u8>) {
        match self.cwd_in_home() {
            Some(rest) => {
                out.push(b'~');
                out.extend_from_slice(rest);
            }
            None => out.extend_from_slice(self.cwd),
        }
    }

    /// Returns the rest of the current directory after HOME if it is inside
    /// HOME.
    fn cwd_in_home(&self) -> Option<&[u8]> {
        let home = self.home?;
        if home.is_empty() || home == b"/" || !self.cwd.starts_with(home) {
            return None;
        }

        // `/home/user2` is not inside `/home/user`.
        let rest = &self.cwd[home.len()..];
        if !rest.is_empty() && rest[0] != b'/' {
            return None;
        }

        Some(rest)
    }
}

/// A prompt format.
pub struct Format(Vec<Span>);

impl Default for Format {
    /// The built-in prompt used when PS1 is not set:
    /// `{cyan}{cwd}{reset} {git}$ `, like `~/src [main|rebase-i] $ `.
    fn default() -> Format {
        Format(vec![
            Span::Color(Color::Cyan),
            Span::Cwd,
            Span::Reset,
            Span::Text(b" ".to_vec()),
            Span::Git,
            Span::Text(b"$ ".to_vec()),
        ])
    }
}

impl Format {
    /// Renders the prompt into bytes.
    pub fn render(&self, context: &Context) -> Vec<u8> {
        let mut out = Vec::new();
        for span in &self.0 {
            match span {
                Span::Text(text) => out.extend_from_slice(text),
                Span::Color(color) => out.extend_from_slice(color.escape()),
                Span::Reset => out.extend_from_slice(b"\x1b[0m"),
                Span::Cwd => context.push_cwd(&mut out),
                Span::Git => context.push_git(&mut out),
            }
        }

        out
    }
}

/// The built-in prompt and what it shows. The line editor keeps it to draw
/// the prompt again when the repository changes.
pub struct DefaultPrompt {
    cwd: Vec<u8>,
    home: Option<Vec<u8>>,
}

impl DefaultPrompt {
    pub fn new(cwd: &[u8], home: Option<&[u8]>) -> DefaultPrompt {
        let mut owned_home = None;
        if let Some(home) = home {
            owned_home = Some(home.to_vec());
        }

        DefaultPrompt {
            cwd: cwd.to_vec(),
            home: owned_home,
        }
    }

    /// Returns the git directory of the repository the prompt shows.
    pub fn git_dir(&self) -> Option<PathBuf> {
        git::find_git_dir(&self.cwd)
    }

    /// Renders the prompt with the current state of the repository.
    pub fn render(&self) -> Vec<u8> {
        let mut info = None;
        if let Some(git_dir) = self.git_dir() {
            info = git::read_info(&git_dir);
        }

        let context = Context {
            cwd: &self.cwd,
            home: self.home.as_deref(),
            git: info.as_ref(),
        };
        Format::default().render(&context)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn render_default(cwd: &[u8], home: Option<&[u8]>) -> Vec<u8> {
        Format::default().render(&Context {
            cwd,
            home,
            git: None,
        })
    }

    #[test]
    fn home_is_shown_as_tilde() {
        let home = Some(&b"/home/u"[..]);
        assert_eq!(render_default(b"/home/u", home), b"\x1b[36m~\x1b[0m $ ");
        assert_eq!(render_default(b"/home/u/src", home), b"\x1b[36m~/src\x1b[0m $ ");
    }

    #[test]
    fn paths_outside_home_are_kept() {
        let home = Some(&b"/home/u"[..]);
        assert_eq!(render_default(b"/home/u2", home), b"\x1b[36m/home/u2\x1b[0m $ ");
        assert_eq!(render_default(b"/tmp", None), b"\x1b[36m/tmp\x1b[0m $ ");
        assert_eq!(render_default(b"/tmp", Some(b"/")), b"\x1b[36m/tmp\x1b[0m $ ");
    }

    #[test]
    fn spans_render_in_order() {
        let format = Format(vec![
            Span::Text(b"[".to_vec()),
            Span::Cwd,
            Span::Text(b"]> ".to_vec()),
        ]);
        let context = Context {
            cwd: b"/tmp",
            home: None,
            git: None,
        };
        assert_eq!(format.render(&context), b"[/tmp]> ");
    }

    #[test]
    fn git_shows_the_branch_and_action() {
        let info = git::Info {
            branch: b"main".to_vec(),
            action: Some("rebase-i"),
        };
        let context = Context {
            cwd: b"/tmp",
            home: None,
            git: Some(&info),
        };
        let rendered = Format::default().render(&context);
        assert_eq!(rendered, b"\x1b[36m/tmp\x1b[0m \x1b[32m[main|rebase-i]\x1b[0m $ ");
    }
}
