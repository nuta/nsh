//! Marks telling the terminal about the shell. Terminals that don't know
//! them ignore them.
//!
//! The working directory (OSC 7) lets the terminal open new tabs and splits
//! in the same directory.
//!
//! Semantic prompt marks (OSC 133) tell the terminal where the prompt, the
//! input, and the output of each command are, so that it can jump between
//! prompts, select the output of a command, or move the cursor by a click.
//!
//! - `A`: a prompt starts.
//! - `B`: the prompt ends, and the input starts.
//! - `C`: the command starts running: its output follows.
//! - `D;<status>`: the command has finished.

/// Starts the prompt of the first line of a command.
///
/// - `cl=line`: a click on the line can be sent as left/right arrow keys.
/// - `redraw=0`: the terminal should not erase the prompt on resize, since
///   we don't redraw it then.
const PROMPT_START: &[u8] = b"\x1b]133;A;cl=line;redraw=0\x1b\\";

/// Starts the prompt of a continuation line (PS2).
const SECONDARY_PROMPT_START: &[u8] = b"\x1b]133;A;k=s;cl=line;redraw=0\x1b\\";

/// Ends the prompt: the input starts.
pub const INPUT_START: &[u8] = b"\x1b]133;B\x1b\\";

/// The output of the command starts.
pub const COMMAND_START: &[u8] = b"\x1b]133;C\x1b\\";

/// Returns the mark that starts a prompt.
pub fn prompt_start(continuation: bool) -> &'static [u8] {
    if continuation {
        SECONDARY_PROMPT_START
    } else {
        PROMPT_START
    }
}

/// Returns the mark that ends a command with its exit status.
pub fn command_end(status: i32) -> Vec<u8> {
    format!("\x1b]133;D;{}\x1b\\", status).into_bytes()
}

/// Returns the mark that reports the working directory as a `file:` URL.
pub fn working_directory(host: &[u8], path: &[u8]) -> Vec<u8> {
    let mut out = b"\x1b]7;file://".to_vec();
    push_percent_encoded(&mut out, host);
    push_percent_encoded(&mut out, path);
    out.extend_from_slice(b"\x1b\\");
    out
}

/// Appends `text` with bytes other than unreserved URL characters and `/`
/// encoded as `%XX`.
fn push_percent_encoded(out: &mut Vec<u8>, text: &[u8]) {
    const HEX: &[u8] = b"0123456789ABCDEF";
    for byte in text {
        let keep = byte.is_ascii_alphanumeric() || b"-._~/".contains(byte);
        if keep {
            out.push(*byte);
        } else {
            out.push(b'%');
            out.push(HEX[(byte >> 4) as usize]);
            out.push(HEX[(byte & 0xf) as usize]);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn working_directory_is_a_file_url() {
        assert_eq!(
            working_directory(b"host", b"/home/u"),
            b"\x1b]7;file://host/home/u\x1b\\"
        );
    }

    #[test]
    fn working_directory_is_percent_encoded() {
        let out = working_directory(b"host", "/a b/%/日".as_bytes());
        assert_eq!(out, b"\x1b]7;file://host/a%20b/%25/%E6%97%A5\x1b\\");
    }
}
