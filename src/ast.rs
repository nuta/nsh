use std::cell::OnceCell;
use std::rc::Rc;

use crate::word::Word;

/// Commands separated by `;`, `&`, or newlines.
pub type List = Vec<Item>;

#[derive(Debug, Clone, PartialEq)]
pub struct Item {
    pub and_or: AndOr,
    /// Terminated by `&`.
    pub background: bool,
}

/// Pipelines joined by `&&` and `||`.
#[derive(Debug, Clone, PartialEq)]
pub struct AndOr {
    pub first: Pipeline,
    pub rest: Vec<(Connector, Pipeline)>,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Connector {
    And,
    Or,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Pipeline {
    /// Prefixed by `time` (Bash): how to print the times taken.
    pub time: Option<TimeFormat>,
    /// Prefixed by `!`.
    pub bang: bool,
    pub commands: Vec<Command>,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum TimeFormat {
    /// `time`: our own one-line format. POSIX leaves it unspecified.
    Default,
    /// `time -p`: the format POSIX requires.
    Posix,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Command {
    Simple(SimpleCommand),
    /// The last field is the line number for `$LINENO`.
    Compound(Compound, Vec<Redirect>, usize),
    FuncDef(String, Rc<Command>),
}

#[derive(Debug, Clone, PartialEq, Default)]
pub struct SimpleCommand {
    pub assigns: Vec<Assign>,
    pub words: Vec<Word>,
    pub redirects: Vec<Redirect>,
    /// The line number for `$LINENO`.
    pub line: usize,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Assign {
    pub name: String,
    pub value: Word,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Compound {
    /// `{ list; }`
    Brace(List),
    /// `( list )`
    Subshell(List),
    For {
        var: String,
        /// `None` if `in` is omitted (iterates over `"$@"`).
        words: Option<Vec<Word>>,
        body: List,
    },
    Case {
        word: Word,
        items: Vec<CaseItem>,
    },
    If {
        /// `if`/`elif` conditions and their bodies.
        branches: Vec<(List, List)>,
        else_body: Option<List>,
    },
    While {
        cond: List,
        body: List,
        /// `until` loop: runs while the condition fails.
        until: bool,
    },
}

#[derive(Debug, Clone, PartialEq)]
pub struct CaseItem {
    pub patterns: Vec<Word>,
    pub body: List,
    /// Terminated by `;&`: also runs the body of the next item.
    pub fallthrough: bool,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Redirect {
    /// The explicit fd number like `2` in `2>file`.
    pub fd: Option<i32>,
    pub op: RedirOp,
    pub target: RedirTarget,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum RedirOp {
    /// `<`
    Input,
    /// `>`
    Output,
    /// `>>`
    Append,
    /// `>|`
    Clobber,
    /// `<>`
    ReadWrite,
    /// `<&`
    DupInput,
    /// `>&`
    DupOutput,
    /// `<<` and `<<-`
    HereDoc,
    /// `<<< word` (Bash): the expanded word and a newline as the input.
    HereString,
}

#[derive(Debug, Clone, PartialEq)]
pub enum RedirTarget {
    Word(Word),
    /// Filled in once the lexer reads the body after the next newline.
    HereDoc(Rc<OnceCell<Word>>),
}
