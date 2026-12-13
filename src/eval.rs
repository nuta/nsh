//! The evaluator: runs parsed commands (POSIX 2.9).
use std::rc::Rc;

use crate::ast::AndOr;
use crate::ast::CaseItem;
use crate::ast::Command;
use crate::ast::Compound;
use crate::ast::Connector;
use crate::ast::List;
use crate::ast::Pipeline;
use crate::ast::Redirect;
use crate::ast::SimpleCommand;
use crate::builtins;
use crate::builtins::Builtin;
use crate::expand;
use crate::io;
use crate::lexer::Lexer;
use crate::lexer::ParseError;
use crate::parser::Parser;
use crate::pattern;
use crate::process;
use crate::process::Fork;
use crate::shell::Job;
use crate::shell::Res;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::signal;
use crate::word::Word;

/// What a loop does after running its body.
enum LoopAction {
    Next,
    Stop,
    Propagate(Unwind),
}

fn loop_action(result: Res) -> LoopAction {
    match result {
        Ok(()) => LoopAction::Next,
        Err(Unwind::Break(1)) => LoopAction::Stop,
        Err(Unwind::Break(n)) => LoopAction::Propagate(Unwind::Break(n - 1)),
        Err(Unwind::Continue(1)) => LoopAction::Next,
        Err(Unwind::Continue(n)) => LoopAction::Propagate(Unwind::Continue(n - 1)),
        Err(unwind) => LoopAction::Propagate(unwind),
    }
}

fn report_parse_error(err: ParseError, lexer: &Lexer) {
    match err {
        ParseError::Incomplete => {
            let message = format!("line {}: syntax error: unexpected end of file", lexer.line);
            io::error(&message);
        }
        ParseError::Syntax(message) => io::error(&message),
    }
}

/// Returns true if the list is just one simple command, which can be
/// `exec`ed directly in a child process.
fn is_single_simple(list: &List) -> bool {
    list.len() == 1 && !list[0].background && is_simple_and_or(&list[0].and_or)
}

fn is_simple_and_or(and_or: &AndOr) -> bool {
    let pipeline = &and_or.first;
    and_or.rest.is_empty()
        && !pipeline.bang
        && pipeline.commands.len() == 1
        && matches!(pipeline.commands[0], Command::Simple(_))
}

impl Shell {
    /// Parses and runs commands one by one until the end of input.
    pub fn run_source(&mut self, lexer: &mut Lexer) -> Res {
        loop {
            // Aliases defined by the previous command take effect here.
            lexer.aliases = self.aliases.clone();
            lexer.verbose = self.opts.verbose;
            if self.interactive && lexer.prompt.is_some() {
                self.prepare_prompt(lexer);
            }

            let list = match Parser::new(lexer).complete_command() {
                Ok(Some(list)) => list,
                Ok(None) => return Ok(()),
                Err(err) => {
                    report_parse_error(err, lexer);
                    self.status = 2;
                    if self.interactive {
                        lexer.discard_line();
                        continue;
                    }

                    return Err(Unwind::Error);
                }
            };

            match self.run_list(&list) {
                Ok(()) => {}
                Err(Unwind::Error) if self.interactive => {}
                Err(Unwind::Break(_) | Unwind::Continue(_)) if self.loop_depth == 0 => {}
                Err(unwind) => return Err(unwind),
            }
        }
    }

    /// Parses and runs a string (`eval`, traps).
    pub fn run_string(&mut self, text: &[u8]) -> Res {
        let mut lexer = Lexer::from_bytes(text.to_vec());
        let interactive = self.interactive;
        self.interactive = false;
        let result = self.run_source(&mut lexer);
        self.interactive = interactive;
        result
    }

    fn prepare_prompt(&mut self, lexer: &mut Lexer) {
        self.reap_jobs();
        self.report_jobs();

        let ps1 = self.expand_prompt("PS1");
        let ps2 = self.expand_prompt("PS2");
        if let Some(prompt) = &mut lexer.prompt {
            prompt.ps1 = ps1;
            prompt.ps2 = ps2;
            prompt.first = true;
        }
    }

    /// Prompts undergo parameter expansion.
    fn expand_prompt(&mut self, name: &str) -> Vec<u8> {
        let text = self.get_var(name).unwrap_or_default().to_vec();
        let Ok(word) = crate::lexer::parse_quoted_text(text.clone(), self.aliases.clone()) else {
            return text;
        };

        let status = self.status;
        let result = expand::expand_quoted(self, &word);
        self.status = status;
        match result {
            Ok(prompt) => prompt,
            Err(_) => text,
        }
    }

    /// Prints finished background jobs (interactive only).
    fn report_jobs(&mut self) {
        let mut remaining = Vec::new();
        for job in std::mem::take(&mut self.jobs) {
            if job.status.is_some() {
                let line = format!("[{}]+  Done\t{}\n", job.id, job.command);
                io::write_all(2, line.as_bytes());
                continue;
            }

            remaining.push(job);
        }

        self.jobs = remaining;
    }

    pub fn run_list(&mut self, list: &List) -> Res {
        for item in list {
            // `set -n`: read commands but don't execute them.
            if self.opts.noexec && !self.interactive {
                return Ok(());
            }

            if item.background {
                self.run_background(&item.and_or)?;
            } else {
                self.run_and_or(&item.and_or)?;
            }
        }

        Ok(())
    }

    fn run_and_or(&mut self, and_or: &AndOr) -> Res {
        self.run_pipeline_checked(&and_or.first, !and_or.rest.is_empty())?;
        for (i, (connector, pipeline)) in and_or.rest.iter().enumerate() {
            let run = match connector {
                Connector::And => self.status == 0,
                Connector::Or => self.status != 0,
            };

            if run {
                let last = i + 1 == and_or.rest.len();
                self.run_pipeline_checked(pipeline, !last)?;
            }
        }

        Ok(())
    }

    /// Runs a pipeline and then handles traps and `set -e`.
    fn run_pipeline_checked(&mut self, pipeline: &Pipeline, not_last: bool) -> Res {
        // `set -e` is ignored for all but the last pipeline of an AND-OR
        // list, and for pipelines starting with `!`.
        let suppress = not_last || pipeline.bang;
        if suppress {
            self.errexit_suppressed += 1;
        }

        let result = self.run_pipeline(pipeline);
        if suppress {
            self.errexit_suppressed -= 1;
        }

        result?;
        self.run_pending_traps()?;

        if !suppress && self.status != 0 && self.opts.errexit && self.errexit_suppressed == 0 {
            return Err(Unwind::Exit);
        }

        Ok(())
    }

    fn run_pipeline(&mut self, pipeline: &Pipeline) -> Res {
        if pipeline.commands.len() == 1 {
            self.run_command(&pipeline.commands[0])?;
        } else {
            self.run_multi_pipeline(&pipeline.commands)?;
        }

        if pipeline.bang {
            self.status = if self.status == 0 { 1 } else { 0 };
        }

        Ok(())
    }

    /// Runs each command of `a | b | c` in a child process.
    fn run_multi_pipeline(&mut self, commands: &[Command]) -> Res {
        let mut pids = Vec::new();
        let mut stdin_fd = None;
        for (i, command) in commands.iter().enumerate() {
            let last = i + 1 == commands.len();
            let mut pipe_fds = None;
            if !last {
                pipe_fds = Some(process::pipe()?);
            }

            let pid = match process::fork()? {
                Fork::Child => self.run_pipeline_child(command, stdin_fd, pipe_fds),
                Fork::Parent(pid) => pid,
            };

            // The next command reads from this command's pipe.
            pids.push(pid);
            if let Some(fd) = stdin_fd {
                process::close(fd);
            }

            stdin_fd = None;
            if let Some((read_fd, write_fd)) = pipe_fds {
                process::close(write_fd);
                stdin_fd = Some(read_fd);
            }
        }

        // The exit status is the status of the last command.
        let mut status = 0;
        for pid in pids {
            status = self.wait_pid(pid);
        }

        self.status = status;
        Ok(())
    }

    /// Runs a command of a pipeline in the child process.
    fn run_pipeline_child(
        &mut self,
        command: &Command,
        stdin_fd: Option<i32>,
        pipe_fds: Option<(i32, i32)>,
    ) -> ! {
        // Connect the previous pipe to stdin and the next one to stdout.
        if let Some(fd) = stdin_fd {
            process::move_fd(fd, 0);
        }

        if let Some((read_fd, write_fd)) = pipe_fds {
            process::close(read_fd);
            process::move_fd(write_fd, 1);
        }

        self.enter_subshell();
        self.exec_in_place = matches!(command, Command::Simple(_));
        let result = self.run_command(command);
        self.exit_child(result);
    }

    /// Runs `command &`.
    fn run_background(&mut self, and_or: &AndOr) -> Res {
        match process::fork()? {
            Fork::Child => {
                self.enter_subshell();

                // Without job control, async commands ignore SIGINT and
                // SIGQUIT, and read from /dev/null (POSIX 2.9.3.1).
                if !self.opts.monitor {
                    signal::set_ignore(libc::SIGINT);
                    signal::set_ignore(libc::SIGQUIT);
                    let null = unsafe { libc::open(c"/dev/null".as_ptr(), libc::O_RDONLY) };
                    if null >= 0 {
                        process::move_fd(null, 0);
                    }
                }

                self.exec_in_place = is_simple_and_or(and_or);
                let result = self.run_and_or(and_or);
                self.exit_child(result);
            }
            Fork::Parent(pid) => {
                let id = self.jobs.len() + 1;
                self.jobs.push(Job {
                    id,
                    pids: vec![pid],
                    status: None,
                    command: String::new(),
                });

                if self.interactive {
                    io::write_all(2, format!("[{}] {}\n", id, pid).as_bytes());
                }

                self.last_bg = Some(pid);
                self.status = 0;
                Ok(())
            }
        }
    }

    pub fn run_command(&mut self, command: &Command) -> Res {
        match command {
            Command::Simple(cmd) => self.run_simple(cmd),
            Command::Compound(compound, redirects) => {
                self.exec_in_place = false;
                let Ok(undo) = self.apply_redirects(redirects, true) else {
                    self.status = 1;
                    return Ok(());
                };

                let result = self.run_compound(compound);
                self.restore_redirects(undo);
                result
            }
            Command::FuncDef(name, body) => {
                self.functions.insert(name.clone(), body.clone());
                self.status = 0;
                Ok(())
            }
        }
    }

    fn run_compound(&mut self, compound: &Compound) -> Res {
        match compound {
            Compound::Brace(list) => self.run_list(list),
            Compound::Subshell(list) => self.run_subshell(list),
            Compound::If {
                branches,
                else_body,
            } => self.run_if(branches, else_body.as_ref()),
            Compound::While { cond, body, until } => self.run_while(cond, body, *until),
            Compound::For { var, words, body } => self.run_for(var, words.as_deref(), body),
            Compound::Case { word, items } => self.run_case(word, items),
        }
    }

    fn run_if(&mut self, branches: &[(List, List)], else_body: Option<&List>) -> Res {
        for (cond, body) in branches {
            self.run_condition(cond)?;
            if self.status == 0 {
                return self.run_list(body);
            }
        }

        // No branch matched and there's no `else`.
        let Some(body) = else_body else {
            self.status = 0;
            return Ok(());
        };

        self.run_list(body)
    }

    fn run_case(&mut self, word: &Word, items: &[CaseItem]) -> Res {
        let subject = expand::expand_word(self, word)?;
        self.status = 0;
        for item in items {
            for pattern in &item.patterns {
                let pattern = expand::expand_pattern(self, pattern)?;
                if pattern::matches(&pattern, &subject) {
                    return self.run_list(&item.body);
                }
            }
        }

        Ok(())
    }

    /// Runs a condition of `if`, `while`, or `until`, where `set -e` is
    /// ignored.
    fn run_condition(&mut self, cond: &List) -> Res {
        self.errexit_suppressed += 1;
        let result = self.run_list(cond);
        self.errexit_suppressed -= 1;
        result
    }

    fn run_while(&mut self, cond: &List, body: &List, until: bool) -> Res {
        self.loop_depth += 1;
        let result = self.run_while_loop(cond, body, until);
        self.loop_depth -= 1;
        result
    }

    fn run_while_loop(&mut self, cond: &List, body: &List, until: bool) -> Res {
        // The status is the last body's status, or 0 if it never ran.
        let mut status = 0;
        loop {
            // `continue` in the condition starts the next iteration.
            let cond_result = self.run_condition(cond);
            let continued = cond_result.is_err();
            match loop_action(cond_result) {
                LoopAction::Next if continued => continue,
                LoopAction::Next => {}
                LoopAction::Stop => break,
                LoopAction::Propagate(unwind) => return Err(unwind),
            }

            if (self.status == 0) == until {
                break;
            }

            match loop_action(self.run_list(body)) {
                LoopAction::Next => status = self.status,
                LoopAction::Stop => {
                    status = 0;
                    break;
                }
                LoopAction::Propagate(unwind) => return Err(unwind),
            }
        }

        self.status = status;
        Ok(())
    }

    fn run_for(&mut self, var: &str, words: Option<&[Word]>, body: &List) -> Res {
        let items = match words {
            Some(words) => expand::expand_words(self, words)?,
            None => self.args.clone(),
        };

        self.status = 0;
        self.loop_depth += 1;
        let result = self.run_for_loop(var, items, body);
        self.loop_depth -= 1;
        result
    }

    fn run_for_loop(&mut self, var: &str, items: Vec<Vec<u8>>, body: &List) -> Res {
        for item in items {
            if let Err(message) = self.set_var(var, item) {
                io::error(&message);
                self.status = 1;
                return Err(Unwind::Error);
            }

            match loop_action(self.run_list(body)) {
                LoopAction::Next => {}
                LoopAction::Stop => break,
                LoopAction::Propagate(unwind) => return Err(unwind),
            }
        }

        Ok(())
    }

    /// Runs `( list )` in a child process.
    fn run_subshell(&mut self, list: &List) -> Res {
        match process::fork()? {
            Fork::Child => {
                self.enter_subshell();
                self.exec_in_place = is_single_simple(list);
                let result = self.run_list(list);
                self.exit_child(result);
            }
            Fork::Parent(pid) => {
                self.status = self.wait_pid(pid);
                Ok(())
            }
        }
    }

    /// Runs `$(list)` and returns its output without trailing newlines.
    pub fn command_subst(&mut self, list: &List) -> Result<Vec<u8>, Unwind> {
        let (read_fd, write_fd) = process::pipe()?;
        match process::fork()? {
            Fork::Child => {
                process::close(read_fd);
                process::move_fd(write_fd, 1);
                self.enter_subshell();
                self.exec_in_place = is_single_simple(list);
                let result = self.run_list(list);
                self.exit_child(result);
            }
            Fork::Parent(pid) => {
                process::close(write_fd);
                let mut output = process::read_all(read_fd);
                process::close(read_fd);

                let status = self.wait_pid(pid);
                self.subst_status = status;
                self.status = status;

                while output.last() == Some(&b'\n') {
                    output.pop();
                }

                Ok(output)
            }
        }
    }

    fn run_simple(&mut self, cmd: &SimpleCommand) -> Res {
        // Only `exec` directly if there's no EXIT trap to run afterwards.
        let in_place = std::mem::take(&mut self.exec_in_place) && self.traps.is_empty();

        self.subst_status = 0;
        let argv = expand::expand_words(self, &cmd.words)?;

        let mut assigns = Vec::new();
        for assign in &cmd.assigns {
            let value = expand::expand_word(self, &assign.value)?;
            assigns.push((assign.name.clone(), value));
        }

        if self.opts.xtrace {
            self.trace(&assigns, &argv);
        }

        if argv.is_empty() {
            return self.run_assignments(&assigns, &cmd.redirects);
        }

        self.run_argv(&argv, &assigns, &cmd.redirects, false, in_place)
    }

    /// Runs a command without a command name: `a=1 b=2 >file`.
    fn run_assignments(&mut self, assigns: &[(String, Vec<u8>)], redirects: &[Redirect]) -> Res {
        // Redirections are performed (e.g. to create a file) and undone.
        let Ok(undo) = self.apply_redirects(redirects, true) else {
            self.status = 1;
            return Ok(());
        };

        for (name, value) in assigns {
            if let Err(message) = self.set_var(name, value.clone()) {
                io::error(&message);
                self.restore_redirects(undo);
                self.status = 2;
                return Err(Unwind::Error);
            }
        }

        self.restore_redirects(undo);
        self.status = self.subst_status;
        Ok(())
    }

    /// Looks up and runs a command. `via_command` is set by the `command`
    /// builtin, which skips functions and the special builtin semantics.
    pub fn run_argv(
        &mut self,
        argv: &[Vec<u8>],
        assigns: &[(String, Vec<u8>)],
        redirects: &[Redirect],
        via_command: bool,
        in_place: bool,
    ) -> Res {
        let name = String::from_utf8_lossy(&argv[0]).into_owned();

        if let Some(builtin) = builtins::find_special(&name) {
            if !via_command {
                return self.run_special_builtin(builtin, argv, assigns, redirects);
            }

            return self.run_builtin(builtin, argv, assigns, redirects);
        }

        if !via_command {
            if let Some(body) = self.functions.get(&name).cloned() {
                return self.run_function(body, argv, assigns, redirects);
            }
        }

        if let Some(builtin) = builtins::find_regular(&name) {
            return self.run_builtin(builtin, argv, assigns, redirects);
        }

        self.run_external(argv, assigns, redirects, in_place)
    }

    /// Special builtins: assignments persist and errors exit the shell.
    fn run_special_builtin(
        &mut self,
        builtin: Builtin,
        argv: &[Vec<u8>],
        assigns: &[(String, Vec<u8>)],
        redirects: &[Redirect],
    ) -> Res {
        let Ok(undo) = self.apply_redirects(redirects, true) else {
            self.status = 1;
            return Err(Unwind::Error);
        };

        for (name, value) in assigns {
            if let Err(message) = self.set_var(name, value.clone()) {
                io::error(&message);
                self.status = 2;
                self.restore_redirects(undo);
                return Err(Unwind::Error);
            }
        }

        let result = builtin(self, argv);

        // `exec` without a command makes its redirections permanent.
        if argv[0] == b"exec" && argv.len() == 1 {
            self.keep_redirects(undo);
        } else {
            self.restore_redirects(undo);
        }

        let status = result?;
        self.status = status;
        Ok(())
    }

    fn run_builtin(
        &mut self,
        builtin: Builtin,
        argv: &[Vec<u8>],
        assigns: &[(String, Vec<u8>)],
        redirects: &[Redirect],
    ) -> Res {
        let Ok(undo) = self.apply_redirects(redirects, true) else {
            self.status = 1;
            return Ok(());
        };

        // Assignments are only visible to the builtin.
        let mut saved_vars = Vec::new();
        for (name, value) in assigns {
            saved_vars.push((name.clone(), self.vars.get(name).cloned()));
            if let Err(message) = self.set_var(name, value.clone()) {
                io::error(&message);
            }

            self.export_var(name);
        }

        let result = builtin(self, argv);

        for (name, var) in saved_vars.into_iter().rev() {
            match var {
                Some(var) => {
                    self.vars.insert(name, var);
                }
                None => {
                    self.vars.remove(&name);
                }
            }
        }

        self.restore_redirects(undo);
        let status = result?;
        self.status = status;
        Ok(())
    }

    fn run_function(
        &mut self,
        body: Rc<Command>,
        argv: &[Vec<u8>],
        assigns: &[(String, Vec<u8>)],
        redirects: &[Redirect],
    ) -> Res {
        let Ok(undo) = self.apply_redirects(redirects, true) else {
            self.status = 1;
            return Ok(());
        };

        // Assignments are local to the function call.
        self.scopes.push(Vec::new());
        for (name, value) in assigns {
            self.make_local(name);
            if let Err(message) = self.set_var(name, value.clone()) {
                io::error(&message);
            }

            self.export_var(name);
        }

        let saved_args = std::mem::replace(&mut self.args, argv[1..].to_vec());
        let saved_loop_depth = std::mem::replace(&mut self.loop_depth, 0);
        self.func_depth += 1;

        let result = self.run_command(&body);

        self.func_depth -= 1;
        self.loop_depth = saved_loop_depth;
        self.args = saved_args;
        self.pop_scope();
        self.restore_redirects(undo);

        match result {
            Err(Unwind::Return) => Ok(()),
            other => other,
        }
    }

    fn run_external(
        &mut self,
        argv: &[Vec<u8>],
        assigns: &[(String, Vec<u8>)],
        redirects: &[Redirect],
        in_place: bool,
    ) -> Res {
        if in_place {
            self.exec_child(argv, assigns, redirects);
        }

        match process::fork()? {
            Fork::Child => {
                self.enter_subshell();
                self.exec_child(argv, assigns, redirects);
            }
            Fork::Parent(pid) => {
                self.status = self.wait_pid(pid);
                Ok(())
            }
        }
    }

    /// Sets up a child process and `exec`s the command.
    fn exec_child(
        &mut self,
        argv: &[Vec<u8>],
        assigns: &[(String, Vec<u8>)],
        redirects: &[Redirect],
    ) -> ! {
        if self.apply_redirects(redirects, false).is_err() {
            unsafe { libc::_exit(1) }
        }

        for (name, value) in assigns {
            let _ = self.set_var(name, value.clone());
            self.export_var(name);
        }

        self.exec_external(argv)
    }

    /// Prints a command for `set -x`.
    fn trace(&mut self, assigns: &[(String, Vec<u8>)], argv: &[Vec<u8>]) {
        let mut words = Vec::new();
        for (name, value) in assigns {
            let mut word = name.as_bytes().to_vec();
            word.push(b'=');
            word.extend_from_slice(&builtins::quote_if_needed(value));
            words.push(word);
        }

        for arg in argv {
            words.push(builtins::quote_if_needed(arg));
        }

        let mut line = self.expand_prompt("PS4");
        line.extend_from_slice(&words.join(&b' '));
        line.push(b'\n');
        io::write_all(2, &line);
    }

    /// Runs trap actions for signals that have arrived.
    pub fn run_pending_traps(&mut self) -> Res {
        for sig in signal::take_pending() {
            let Some(action) = self.traps.get(&sig).cloned() else {
                continue;
            };

            // `$?` is preserved across a trap action.
            let status = self.status;
            let result = self.run_string(&action);
            if let Err(Unwind::Exit) = result {
                return result;
            }

            self.status = status;
        }

        Ok(())
    }

    /// Runs the EXIT trap (once).
    pub fn run_exit_trap(&mut self) {
        let Some(action) = self.traps.remove(&0) else {
            return;
        };

        let status = self.status;
        let result = self.run_string(&action);
        if result != Err(Unwind::Exit) {
            self.status = status;
        }
    }
}
