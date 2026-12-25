//! Decodes bytes from the terminal into key presses and wheel events.

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Event {
    Char(char),
    CtrlC,
    Enter,
    Tab,
    Up,
    Down,
    ShiftUp,
    ShiftDown,
    Left,
    Right,
    PageUp,
    PageDown,
    Home,
    End,
    WheelUp,
    WheelDown,
}

enum State {
    Ground,
    /// After ESC.
    Escape,
    /// After `ESC O`.
    Ss3,
    /// After `ESC [`, with the parameters so far.
    Csi(Vec<u8>),
}

/// A state machine, because a sequence may be split across reads.
pub struct Parser {
    state: State,
}

impl Parser {
    pub fn new() -> Parser {
        Parser {
            state: State::Ground,
        }
    }

    /// Whether we are in the middle of a sequence.
    pub fn is_pending(&self) -> bool {
        !matches!(self.state, State::Ground)
    }

    /// Forgets an incomplete sequence, such as a lone ESC key.
    pub fn reset(&mut self) {
        self.state = State::Ground;
    }

    /// Handles a byte. Returns an event if it completes one.
    pub fn push(&mut self, byte: u8) -> Option<Event> {
        match &mut self.state {
            State::Ground => match byte {
                0x1b => {
                    self.state = State::Escape;
                    None
                }
                0x03 => Some(Event::CtrlC),
                b'\r' | b'\n' => Some(Event::Enter),
                b'\t' => Some(Event::Tab),
                0x20..=0x7e => Some(Event::Char(byte as char)),
                _ => None,
            },
            State::Escape => {
                self.state = match byte {
                    b'[' => State::Csi(Vec::new()),
                    b'O' => State::Ss3,
                    0x1b => State::Escape,
                    _ => State::Ground,
                };
                None
            }
            State::Ss3 => {
                self.state = State::Ground;
                Parser::parse_csi(b"", byte)
            }
            State::Csi(params) => match byte {
                0x20..=0x3f => {
                    params.push(byte);
                    None
                }
                _ => {
                    let event = Parser::parse_csi(params, byte);
                    self.state = State::Ground;
                    event
                }
            },
        }
    }

    fn parse_csi(params: &[u8], final_byte: u8) -> Option<Event> {
        match (params, final_byte) {
            // The mouse: `ESC [ < button ; x ; y M`
            (_, b'M') if params.starts_with(b"<64;") => Some(Event::WheelUp),
            (_, b'M') if params.starts_with(b"<65;") => Some(Event::WheelDown),
            // The second parameter is the modifier. 2 is Shift.
            (b"1;2", b'A') => Some(Event::ShiftUp),
            (b"1;2", b'B') => Some(Event::ShiftDown),
            (_, b'A') => Some(Event::Up),
            (_, b'B') => Some(Event::Down),
            (_, b'C') => Some(Event::Right),
            (_, b'D') => Some(Event::Left),
            (_, b'H') | (b"1" | b"7", b'~') => Some(Event::Home),
            (_, b'F') | (b"4" | b"8", b'~') => Some(Event::End),
            (b"5", b'~') => Some(Event::PageUp),
            (b"6", b'~') => Some(Event::PageDown),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(parser: &mut Parser, bytes: &[u8]) -> Vec<Event> {
        let mut events = Vec::new();
        for byte in bytes {
            if let Some(event) = parser.push(*byte) {
                events.push(event);
            }
        }

        events
    }

    #[test]
    fn keys() {
        let mut parser = Parser::new();
        assert_eq!(
            parse(
                &mut parser,
                b"j\x1b[A\x1bOB\r\x1b[5~\x1b[6~\x1b[H\x1b[4~\x03"
            ),
            [
                Event::Char('j'),
                Event::Up,
                Event::Down,
                Event::Enter,
                Event::PageUp,
                Event::PageDown,
                Event::Home,
                Event::End,
                Event::CtrlC,
            ]
        );
    }

    #[test]
    fn shift() {
        let mut parser = Parser::new();
        assert_eq!(
            parse(&mut parser, b"\x1b[1;2A\x1b[1;2B\x1b[1;5B"),
            [Event::ShiftUp, Event::ShiftDown, Event::Down]
        );
    }

    #[test]
    fn wheel() {
        let mut parser = Parser::new();
        assert_eq!(
            parse(&mut parser, b"\x1b[<64;10;5M\x1b[<65;10;5M\x1b[<65;120;50M"),
            [Event::WheelUp, Event::WheelDown, Event::WheelDown]
        );
    }

    #[test]
    fn ignores_other_mouse_events() {
        // Clicks, releases, and horizontal scrolling.
        let mut parser = Parser::new();
        let input = b"\x1b[<0;1;1M\x1b[<0;1;1m\x1b[<66;1;1M\x1b[<67;1;1M\x1b[<6;45;1Mq";
        assert_eq!(parse(&mut parser, input), [Event::Char('q')]);
    }

    #[test]
    fn split_across_reads() {
        let sequence = b"\x1b[<65;10;5M";
        for i in 1..sequence.len() {
            let mut parser = Parser::new();
            assert_eq!(parse(&mut parser, &sequence[..i]), []);
            assert!(parser.is_pending());
            assert_eq!(parse(&mut parser, &sequence[i..]), [Event::WheelDown]);
            assert!(!parser.is_pending());
        }
    }

    #[test]
    fn lone_escape() {
        let mut parser = Parser::new();
        assert_eq!(parse(&mut parser, b"\x1b"), []);
        parser.reset();
        assert_eq!(parse(&mut parser, b"q"), [Event::Char('q')]);
    }
}
