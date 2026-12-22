//! Prompt formats: a prompt is a list of spans rendered into bytes.
//!
//! The format is hard-coded for now (`default_format`). A PS1 parser can
//! produce the same `Vec<Span>` later.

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
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Color {
    Cyan,
}

impl Color {
    fn escape(self) -> &'static [u8] {
        match self {
            Color::Cyan => b"\x1b[36m",
        }
    }
}

/// The shell state a prompt can show.
pub struct Context<'a> {
    pub cwd: &'a [u8],
    pub home: Option<&'a [u8]>,
}

/// The built-in prompt used when PS1 is not set: `{cyan}{cwd}{reset} $ `.
pub fn default_format() -> Vec<Span> {
    vec![
        Span::Color(Color::Cyan),
        Span::Cwd,
        Span::Reset,
        Span::Text(b" $ ".to_vec()),
    ]
}

/// Renders a prompt format into bytes.
pub fn render(spans: &[Span], context: &Context) -> Vec<u8> {
    let mut out = Vec::new();
    for span in spans {
        match span {
            Span::Text(text) => out.extend_from_slice(text),
            Span::Color(color) => out.extend_from_slice(color.escape()),
            Span::Reset => out.extend_from_slice(b"\x1b[0m"),
            Span::Cwd => push_cwd(&mut out, context),
        }
    }

    out
}

/// Appends the current directory, showing HOME as `~`.
fn push_cwd(out: &mut Vec<u8>, context: &Context) {
    match home_relative(context.cwd, context.home) {
        Some(rest) => {
            out.push(b'~');
            out.extend_from_slice(rest);
        }
        None => out.extend_from_slice(context.cwd),
    }
}

/// Returns the rest of `path` after `home` if `path` is inside `home`.
fn home_relative<'a>(path: &'a [u8], home: Option<&[u8]>) -> Option<&'a [u8]> {
    let home = home?;
    if home.is_empty() || home == b"/" || !path.starts_with(home) {
        return None;
    }

    // `/home/user2` is not inside `/home/user`.
    let rest = &path[home.len()..];
    if !rest.is_empty() && rest[0] != b'/' {
        return None;
    }

    Some(rest)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn render_default(cwd: &[u8], home: Option<&[u8]>) -> Vec<u8> {
        render(&default_format(), &Context { cwd, home })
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
        let spans = vec![
            Span::Text(b"[".to_vec()),
            Span::Cwd,
            Span::Text(b"]> ".to_vec()),
        ];
        let context = Context {
            cwd: b"/tmp",
            home: None,
        };
        assert_eq!(render(&spans, &context), b"[/tmp]> ");
    }
}
