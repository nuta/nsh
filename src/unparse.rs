//! Turns parsed commands back into text, to be shown by `jobs`.
use crate::ast::AndOr;
use crate::ast::Command;
use crate::ast::Compound;
use crate::ast::Connector;
use crate::ast::List;
use crate::ast::Pipeline;
use crate::ast::RedirOp;
use crate::ast::RedirTarget;
use crate::ast::Redirect;
use crate::ast::TimeFormat;
use crate::word::Word;

pub fn and_or(and_or: &AndOr) -> String {
    let mut out = String::new();
    push_and_or(&mut out, and_or);
    out
}

pub fn commands(commands: &[Command]) -> String {
    let mut out = String::new();
    push_commands(&mut out, commands);
    out
}

pub fn subshell(list: &List) -> String {
    let mut out = String::new();
    push_subshell(&mut out, list);
    out
}

fn push_word(out: &mut String, word: &Word) {
    out.push_str(&String::from_utf8_lossy(&word.raw));
}

/// Each command is terminated, as in `a; b &`.
fn push_list(out: &mut String, list: &List) {
    for (i, item) in list.iter().enumerate() {
        if i > 0 {
            out.push(' ');
        }

        push_and_or(out, &item.and_or);
        out.push_str(if item.background { " &" } else { ";" });
    }
}

fn push_and_or(out: &mut String, and_or: &AndOr) {
    push_pipeline(out, &and_or.first);
    for (connector, pipeline) in &and_or.rest {
        out.push_str(match connector {
            Connector::And => " && ",
            Connector::Or => " || ",
        });
        push_pipeline(out, pipeline);
    }
}

fn push_pipeline(out: &mut String, pipeline: &Pipeline) {
    match pipeline.time {
        Some(TimeFormat::Default) => out.push_str("time "),
        Some(TimeFormat::Posix) => out.push_str("time -p "),
        None => {}
    }

    if pipeline.bang {
        out.push_str("! ");
    }

    push_commands(out, &pipeline.commands);
}

fn push_commands(out: &mut String, commands: &[Command]) {
    for (i, command) in commands.iter().enumerate() {
        if i > 0 {
            out.push_str(" | ");
        }

        push_command(out, command);
    }
}

fn push_command(out: &mut String, command: &Command) {
    match command {
        Command::Simple(cmd) => {
            let start = out.len();
            for assign in &cmd.assigns {
                push_separator(out, start);
                out.push_str(&assign.name);
                out.push('=');
                push_word(out, &assign.value);
            }

            for word in &cmd.words {
                push_separator(out, start);
                push_word(out, word);
            }

            for redirect in &cmd.redirects {
                push_separator(out, start);
                push_redirect(out, redirect);
            }
        }
        Command::Compound(compound, redirects, _) => {
            push_compound(out, compound);
            for redirect in redirects {
                out.push(' ');
                push_redirect(out, redirect);
            }
        }
        Command::FuncDef(name, body) => {
            out.push_str(name);
            out.push_str("() ");
            push_command(out, body);
        }
    }
}

/// Adds a space unless nothing has been written since `start`.
fn push_separator(out: &mut String, start: usize) {
    if out.len() > start {
        out.push(' ');
    }
}

fn push_subshell(out: &mut String, list: &List) {
    out.push_str("( ");
    push_list(out, list);
    out.push_str(" )");
}

fn push_compound(out: &mut String, compound: &Compound) {
    match compound {
        Compound::Brace(list) => {
            out.push_str("{ ");
            push_list(out, list);
            out.push_str(" }");
        }
        Compound::Subshell(list) => push_subshell(out, list),
        Compound::For { var, words, body } => {
            out.push_str("for ");
            out.push_str(var);
            if let Some(words) = words {
                out.push_str(" in");
                for word in words {
                    out.push(' ');
                    push_word(out, word);
                }
            }

            out.push_str("; do ");
            push_list(out, body);
            out.push_str(" done");
        }
        Compound::Case { word, items } => {
            out.push_str("case ");
            push_word(out, word);
            out.push_str(" in");
            for item in items {
                out.push(' ');
                for (i, pattern) in item.patterns.iter().enumerate() {
                    if i > 0 {
                        out.push('|');
                    }

                    push_word(out, pattern);
                }

                out.push_str(") ");
                push_list(out, &item.body);
                out.push_str(if item.fallthrough { " ;&" } else { " ;;" });
            }

            out.push_str(" esac");
        }
        Compound::If {
            branches,
            else_body,
        } => {
            for (i, (cond, body)) in branches.iter().enumerate() {
                out.push_str(if i == 0 { "if " } else { " elif " });
                push_list(out, cond);
                out.push_str(" then ");
                push_list(out, body);
            }

            if let Some(body) = else_body {
                out.push_str(" else ");
                push_list(out, body);
            }

            out.push_str(" fi");
        }
        Compound::While { cond, body, until } => {
            out.push_str(if *until { "until " } else { "while " });
            push_list(out, cond);
            out.push_str(" do ");
            push_list(out, body);
            out.push_str(" done");
        }
    }
}

fn push_redirect(out: &mut String, redirect: &Redirect) {
    if let Some(fd) = redirect.fd {
        out.push_str(&fd.to_string());
    }

    out.push_str(match redirect.op {
        RedirOp::Input => "<",
        RedirOp::Output => ">",
        RedirOp::Append => ">>",
        RedirOp::Clobber => ">|",
        RedirOp::ReadWrite => "<>",
        RedirOp::DupInput => "<&",
        RedirOp::DupOutput => ">&",
        RedirOp::HereDoc => "<<",
        RedirOp::HereString => "<<<",
    });

    match &redirect.target {
        RedirTarget::Word(word) => push_word(out, word),
        RedirTarget::HereDoc(_) => out.push_str("..."),
    }
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeMap;
    use std::rc::Rc;

    use super::*;
    use crate::parser::parse_program;

    /// Checks that a command is turned back into the same text.
    fn check(text: &str) {
        let aliases = Rc::new(BTreeMap::new());
        let list = parse_program(text.as_bytes().to_vec(), aliases, 1).unwrap();
        assert_eq!(and_or(&list[0].and_or), text);
    }

    #[test]
    fn simple_commands() {
        check("a=1 b=\"$x y\" cmd 'a b' $(c | d) 2>&1 >>f");
        check("! a | b && c || d");
        check("x=1 y=");
    }

    #[test]
    fn compound_commands() {
        check("{ a; b & c; } >f");
        check("( a; )");
        check("for i in 1 \"$x\"; do a; done");
        check("for i; do a; done");
        check("case $x in a|b) c; ;; *) d; ;& esac");
        check("if a; then b; elif c; then d; else e; fi");
        check("while a; do b; done | until c; do d; done");
        check("f() { a; }");
    }
}
