//! Semantic prompt marks (OSC 133).
//!
//! They tell the terminal where the prompt, the input, and the output of
//! each command are, so that it can jump between prompts, select the output
//! of a command, or move the cursor by a click. Terminals that don't know
//! them ignore them.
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
