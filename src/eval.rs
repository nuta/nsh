//! The evaluator: runs parsed commands (POSIX 2.9).
use std::mem;
use std::rc::Rc;
use std::str;

use crate::ast::AndOr;
use crate::ast::Assign;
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
use crate::builtins::times::Timer;
use crate::complete;
use crate::expand;
use crate::io;
use crate::job::Job;
use crate::job::Launch;
use crate::lexer::Lexer;
use crate::lexer::ParseError;
use crate::parser::Parser;
use crate::pattern;
use crate::process;
use crate::prompt::format;
use crate::process::Fork;
use crate::shell::DEFAULT_PATH;
use crate::shell::Res;
use crate::shell::Shell;
use crate::shell::Unwind;
use crate::signal;
use crate::unparse;
use crate::word::Word;

/// The number of consecutive ends of input `set -o ignoreeof` ignores.
const MAX_IGNORED_EOFS: usize = 50;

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
            let message = format!("line {}: syntax error: unexpected end of input", lexer.line);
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
        // `$?` keeps the previous status until a command runs, but the
        // status of running no commands at all is 0.
        let mut ran_any = false;
        let mut num_eofs = 0;
        loop {
            // Aliases defined by the previous command take effect here.
            lexer.aliases = self.aliases.clone();
            lexer.verbose = self.opts.verbose;
            if self.interactive && lexer.prompt.is_some() {
                self.prepare_prompt(lexer);
            }

            let parsed = Parser::new(lexer).complete_command();

            // Ctrl-C at a prompt abandons the command, even if what was typed
            // so far is complete (e.g. in a here-document).
            if lexer.take_interrupted() {
                self.status = 128 + libc::SIGINT;
                continue;
            }

            let list = match parsed {
                Ok(Some(list)) => list,
                Ok(None) => {
                    // `set -o ignoreeof`: only `exit` leaves the shell. Give up
                    // at some point in case the terminal is gone.
                    num_eofs += 1;
                    if self.interactive && self.opts.ignoreeof && num_eofs < MAX_IGNORED_EOFS {
                        io::write_all(2, b"Ctrl-D is ignored. Type \"exit\" to quit.\n");
                        lexer.clear_eof();
                        continue;
                    }

                    if self.interactive && self.warn_stopped_jobs() {
                        lexer.clear_eof();
                        continue;
                    }

                    if !ran_any {
                        self.status = 0;
                    }

                    return Ok(());
                }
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

            num_eofs = 0;

            // A line without commands keeps `$?`.
            if list.is_empty() {
                continue;
            }

            ran_any = true;
            let warned = self.exit_warned;
            if let Some(prompt) = &mut lexer.prompt {
                prompt.editor.start_command();
            }

            let result = self.run_list(&list);
            if let Some(prompt) = &mut lexer.prompt {
                prompt.editor.end_command(self.status);
            }

            // The warning about stopped jobs is only for the next command.
            if warned && self.interactive && result != Err(Unwind::Exit) {
                self.exit_warned = false;
            }

            match result {
                Ok(()) => {}
                Err(Unwind::Error) if self.interactive => {}
                Err(Unwind::Interrupt) if self.interactive => {
                    // Move past the `^C` echoed by the terminal.
                    io::write_all(2, b"\n");
                }
                Err(Unwind::Break(_) | Unwind::Continue(_)) if self.loop_depth == 0 => {}
                Err(unwind) => return Err(unwind),
            }
        }
    }

    /// Parses and runs a string (`eval`, traps).
    pub fn run_string(&mut self, text: Vec<u8>) -> Res {
        let mut lexer = Lexer::from_bytes(text);
        lexer.line = self.line;
        let interactive = self.interactive;
        self.interactive = false;
        let result = self.run_source(&mut lexer);
        self.interactive = interactive;
        result
    }

    fn prepare_prompt(&mut self, lexer: &mut Lexer) {
        // The line editor may have reported some jobs.
        if let Some(prompt) = &mut lexer.prompt {
            for id in mem::take(&mut prompt.editor.reported_jobs) {
                self.mark_job_reported(id);
            }
        }

        self.report_jobs();

        // Without PS1, show the built-in default prompt.
        let mut default_prompt = None;
        let ps1 = match self.get_var("PS1") {
            Some(_) => self.expand_value("PS1"),
            None => {
                let cwd = self.get_var("PWD").unwrap_or_default();
                let prompt = format::DefaultPrompt::new(cwd, self.get_var("HOME"));
                let rendered = prompt.render();
                default_prompt = Some(prompt);
                rendered
            }
        };

        let ps2 = self.expand_value("PS2");
        let completion_env = self.completion_env();
        // https://no-color.org: an empty value does not count.
        let no_color = !self.get_var("NO_COLOR").unwrap_or_default().is_empty();
        let mut cwd = None;
        if let Some(pwd) = self.get_var("PWD") {
            cwd = Some(pwd.to_vec());
        }
        if let Some(prompt) = &mut lexer.prompt {
            prompt.ps1 = ps1;
            prompt.ps2 = ps2;
            prompt.editor.default_prompt = default_prompt;
            prompt.first = true;
            prompt.editor.completion = completion_env;
            prompt.editor.cwd = cwd;
            prompt.editor.no_color = no_color;
            prompt.editor.earlier.clear();
            prompt.editor.watches = Vec::new();
            if self.opts.notify {
                prompt.editor.watches = self.watch_jobs();
            }
        }
    }

    /// Copies the state Tab completion needs.
    fn completion_env(&self) -> complete::Env {
        let mut env = complete::Env::default();
        if let Some(home) = self.get_var("HOME") {
            env.home = Some(home.to_vec());
        }

        // Search the same directories as when running a command.
        let path = self.get_var("PATH").unwrap_or(DEFAULT_PATH);
        env.path = path.to_vec();
        env.builtins = builtins::names();
        env.aliases = self.aliases.clone();

        for name in self.functions.keys() {
            env.functions.push(name.clone());
        }

        for name in self.vars.keys() {
            env.vars.push(name.clone());
        }

        env
    }

    /// Returns the value of a variable after parameter expansion (prompts and
    /// `ENV`).
    pub fn expand_value(&mut self, name: &str) -> Vec<u8> {
        let text = match self.get_var(name) {
            Some(value) => value.to_vec(),
            None => Vec::new(),
        };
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

        // Commands inside a compound command update `errexit_ignored`.
        self.errexit_ignored = false;
        let result = self.run_pipeline(pipeline);
        if suppress {
            self.errexit_suppressed -= 1;
        }

        result?;
        self.run_pending_traps()?;

        // A compound command (other than a subshell) whose status comes
        // from a command where `set -e` was ignored doesn't exit.
        let inherited = self.errexit_ignored && is_compound(pipeline);
        self.errexit_ignored = suppress || inherited;
        if !suppress
            && !inherited
            && self.status != 0
            && self.opts.errexit
            && self.errexit_suppressed == 0
        {
            return Err(Unwind::Exit);
        }

        Ok(())
    }

    fn run_pipeline(&mut self, pipeline: &Pipeline) -> Res {
        let Some(format) = pipeline.time else {
            return self.run_untimed_pipeline(pipeline);
        };

        // The times are printed even if the pipeline is aborted by an error.
        let timer = Timer::start(self);
        let result = self.run_untimed_pipeline(pipeline);
        timer.report(self, format);
        result
    }

    fn run_untimed_pipeline(&mut self, pipeline: &Pipeline) -> Res {
        // The pipefail setting when the pipeline starts is the one that
        // determines its exit status.
        let pipefail = self.opts.pipefail;
        if pipeline.commands.len() == 1 {
            self.run_command(&pipeline.commands[0])?;
        } else {
            self.run_multi_pipeline(&pipeline.commands, pipefail)?;
        }

        if pipeline.bang {
            self.status = if self.status == 0 { 1 } else { 0 };
        }

        Ok(())
    }

    /// Runs each command of `a | b | c` in a child process.
    fn run_multi_pipeline(&mut self, commands: &[Command], pipefail: bool) -> Res {
        // Show the current states to `jobs | cmd`.
        if !self.jobs.is_empty() {
            self.reap_jobs();
        }

        let mut launch = self.launch(true);
        let mut pids = Vec::new();
        if let Err(unwind) = self.start_pipeline(commands, &mut launch, &mut pids) {
            self.end_foreground(&launch, false);
            return Err(unwind);
        }

        // The exit status is the last command's, or with pipefail the
        // status of the last command that failed.
        let mut job = Job::new(&pids, launch.pgid, String::new());
        job.pipefail = pipefail;
        if self.is_job_control_active() {
            job.command = unparse::commands(commands);
        }

        self.wait_foreground(&launch, job)
    }

    /// Starts the commands of a pipeline.
    fn start_pipeline(
        &mut self,
        commands: &[Command],
        launch: &mut Launch,
        pids: &mut Vec<i32>,
    ) -> Res {
        let mut stdin_fd = None;
        for (i, command) in commands.iter().enumerate() {
            let last = i + 1 == commands.len();
            let mut pipe_fds = None;
            if !last {
                pipe_fds = Some(process::pipe()?);
            }

            let pid = match self.fork_in_job(launch)? {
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
        let job_control = self.is_job_control_active();
        let mut launch = self.launch(false);
        match self.fork_in_job(&mut launch)? {
            Fork::Child => {
                self.enter_subshell();

                // Without job control, async commands ignore SIGINT and
                // SIGQUIT, and read from /dev/null (POSIX 2.9.3.1).
                if !job_control {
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
                let job = Job::new(&[pid], launch.pgid, unparse::and_or(and_or));
                let id = self.add_job(job);
                if self.interactive {
                    io::write_fmt(format_args!("[{}] {}\n", id, pid));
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
            Command::Compound(compound, redirects, line) => {
                self.line = *line;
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
        for (index, item) in items.iter().enumerate() {
            for pattern in &item.patterns {
                let pattern = expand::expand_pattern(self, pattern)?;
                // An empty body (e.g. `x) ;;`) has status 0.
                if pattern::matches(&pattern, &subject) {
                    if item.body.is_empty() {
                        self.status = 0;
                    }

                    return self.run_case_bodies(&items[index..]);
                }
            }
        }

        // No pattern matched.
        self.status = 0;
        Ok(())
    }

    /// Runs the body of the first item, and the following ones as long as
    /// they are terminated by `;&`.
    fn run_case_bodies(&mut self, items: &[CaseItem]) -> Res {
        for item in items {
            self.run_list(&item.body)?;
            if !item.fallthrough {
                break;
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

        // Without items the status is 0; otherwise `$?` in the body is
        // the status before the loop.
        if items.is_empty() {
            self.status = 0;
        }

        self.loop_depth += 1;
        let result = self.run_for_loop(var, items, body);
        self.loop_depth -= 1;
        result
    }

    fn run_for_loop(&mut self, var: &str, items: Vec<Vec<u8>>, body: &List) -> Res {
        for item in items {
            if let Err(err) = self.set_var(var, item) {
                io::error(err);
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
        let mut launch = self.launch(true);
        match self.fork_in_job(&mut launch)? {
            Fork::Child => {
                self.enter_subshell();
                self.exec_in_place = is_single_simple(list);
                let result = self.run_list(list);
                self.exit_child(result);
            }
            Fork::Parent(pid) => {
                let mut job = Job::new(&[pid], launch.pgid, String::new());
                if self.is_job_control_active() {
                    job.command = unparse::subshell(list);
                }

                self.wait_foreground(&launch, job)
            }
        }
    }

    /// Runs `$(list)` and returns its output without trailing newlines.
    pub fn command_subst(&mut self, list: &List) -> Result<Vec<u8>, Unwind> {
        // Show the current states to `$(jobs)`.
        if !self.jobs.is_empty() {
            self.reap_jobs();
        }

        // It runs in the process group of the shell, which nothing would
        // continue if it was stopped by Ctrl-Z.
        let ignore_stop = self.is_job_control_active()
            && self.interactive_signals
            && !self.traps.contains_key(&libc::SIGTSTP);

        let (read_fd, write_fd) = process::pipe()?;
        match process::fork()? {
            Fork::Child => {
                process::close(read_fd);
                process::move_fd(write_fd, 1);
                self.enter_subshell();
                if ignore_stop {
                    signal::set_ignore(libc::SIGTSTP);
                }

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
        self.line = cmd.line;

        // Only `exec` directly if there's no EXIT trap to run afterwards.
        let in_place = mem::take(&mut self.exec_in_place) && self.traps.is_empty();

        self.subst_status = 0;
        let argv = expand::expand_command_words(self, &cmd.words)?;

        // Without a command name, each assignment is visible to the next one.
        if argv.is_empty() {
            return self.run_assignments(&cmd.assigns, &cmd.redirects);
        }

        let assigns = self.expand_assigns(&cmd.assigns)?;

        if self.opts.xtrace {
            self.trace(&assigns, &argv);
        }

        self.run_argv(&argv, &assigns, &cmd.redirects, false, in_place)
    }

    /// Expands the assignments before a command name. Each one is visible to
    /// the next ones (`a=1 b=$a cmd`), but not set in the shell afterwards.
    fn expand_assigns(&mut self, assigns: &[Assign]) -> Result<Vec<(String, Vec<u8>)>, Unwind> {
        let mut expanded = Vec::new();
        let mut saved_vars = Vec::new();
        for assign in assigns {
            let value = match expand::expand_assignment(self, &assign.value) {
                Ok(value) => value,
                Err(unwind) => {
                    self.restore_vars(saved_vars);
                    return Err(unwind);
                }
            };

            // Errors (read-only variables) are reported when running the
            // command.
            let saved = self.vars.get(&assign.name).cloned();
            if self.set_var(&assign.name, value.clone()).is_ok() {
                saved_vars.push((assign.name.clone(), saved));
            }

            expanded.push((assign.name.clone(), value));
        }

        self.restore_vars(saved_vars);
        Ok(expanded)
    }

    /// Runs a command without a command name: `a=1 b=2 >file`.
    fn run_assignments(&mut self, assigns: &[Assign], redirects: &[Redirect]) -> Res {
        // Redirections are performed first (POSIX 2.9.1), so that they
        // apply to command substitutions: `x=$(cmd) 2>/dev/null`.
        let Ok(undo) = self.apply_redirects(redirects, true) else {
            self.status = 1;
            return Ok(());
        };

        let result = self.assign_all(assigns);
        self.restore_redirects(undo);
        result?;

        self.status = self.subst_status;
        Ok(())
    }

    /// Expands and assigns one by one: `a=1 b=$a` sets `b` to 1.
    fn assign_all(&mut self, assigns: &[Assign]) -> Res {
        for assign in assigns {
            let value = expand::expand_assignment(self, &assign.value)?;
            if self.opts.xtrace {
                self.trace(&[(assign.name.clone(), value.clone())], &[]);
            }

            if let Err(err) = self.set_var(&assign.name, value) {
                io::error(err);
                self.status = 2;
                return Err(Unwind::Error);
            }
        }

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
        let Ok(name) = str::from_utf8(&argv[0]) else {
            return self.run_external(argv, assigns, redirects, in_place);
        };

        // Assigning to a read-only variable exits a non-interactive shell.
        for (assign_name, _) in assigns {
            if let Some(var) = self.vars.get(assign_name)
                && var.readonly
            {
                io::error(format_args!(
                    "{}: cannot change read-only variable",
                    assign_name
                ));
                self.status = 2;
                return Err(Unwind::Error);
            }
        }

        if let Some(builtin) = builtins::find_special(name) {
            if !via_command {
                return self.run_special_builtin(builtin, argv, assigns, redirects);
            }

            // `command` suppresses the special properties: errors don't exit.
            return match self.run_builtin(builtin, argv, assigns, redirects) {
                Err(Unwind::Error) => Ok(()),
                other => other,
            };
        }

        if !via_command {
            if let Some(body) = self.functions.get(name).cloned() {
                return self.run_function(body, argv, assigns, redirects);
            }
        }

        if let Some(builtin) = builtins::find_regular(name) {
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
            if let Err(err) = self.set_var(name, value.clone()) {
                io::error(err);
                self.status = 2;
                self.restore_redirects(undo);
                return Err(Unwind::Error);
            }

            // `x=1 exec cmd` passes the variable to cmd.
            if argv[0] == b"exec" && argv.len() > 1 {
                self.export_var(name);
            }
        }

        let result = builtin(self, argv);

        // `exec` without a command makes its redirections permanent.
        if builtins::command::is_bare_exec(argv) {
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
            if let Err(err) = self.set_var(name, value.clone()) {
                io::error(err);
            }

            self.export_var(name);
        }

        let result = builtin(self, argv);

        self.restore_vars(saved_vars);

        // `command exec >file` is also permanent.
        if builtins::command::is_bare_exec(argv) {
            self.keep_redirects(undo);
        } else {
            self.restore_redirects(undo);
        }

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
            if let Err(err) = self.set_var(name, value.clone()) {
                io::error(err);
            }

            self.export_var(name);
        }

        let saved_args = mem::replace(&mut self.args, argv[1..].to_vec());
        let saved_loop_depth = mem::replace(&mut self.loop_depth, 0);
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

        self.remember_utility(&argv[0], assigns);
        let mut launch = self.launch(true);
        match self.fork_in_job(&mut launch)? {
            Fork::Child => {
                self.enter_subshell();
                self.exec_child(argv, assigns, redirects);
            }
            Fork::Parent(pid) => {
                let mut job = Job::new(&[pid], launch.pgid, String::new());
                if self.is_job_control_active() {
                    let text = format_command(assigns, argv);
                    job.command = String::from_utf8_lossy(&text).into_owned();
                }

                self.wait_foreground(&launch, job)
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

        let status = self.exec_external(argv);
        unsafe { libc::_exit(status) }
    }

    /// Prints a command for `set -x`.
    fn trace(&mut self, assigns: &[(String, Vec<u8>)], argv: &[Vec<u8>]) {
        // Do not trace command substitutions in PS4, which would never end.
        self.opts.xtrace = false;
        let mut line = self.expand_value("PS4");
        self.opts.xtrace = true;
        line.extend_from_slice(&format_command(assigns, argv));
        line.push(b'\n');
        io::write_all(2, &line);
    }

    /// Runs trap actions for signals that have arrived.
    pub fn run_pending_traps(&mut self) -> Res {
        let mut interrupted = false;
        for sig in signal::take_pending() {
            let Some(action) = self.traps.get(&sig).cloned() else {
                // SIGINT is only caught without a trap by an interactive
                // shell (elsewhere it has the default action), so it means
                // Ctrl-C was pressed: stop the running command.
                if sig == libc::SIGINT {
                    interrupted = true;
                }

                continue;
            };

            // `$?` is preserved across a trap action.
            let status = self.status;
            let result = self.run_trap_action(action);
            if let Err(Unwind::Exit) = result {
                return result;
            }

            // `return` in a trap action returns from the running function.
            if result == Err(Unwind::Return) && (self.func_depth > 0 || self.dot_depth > 0) {
                return result;
            }

            self.status = status;
        }

        // Unwind loops, functions, `.`, and `eval` back to the prompt.
        if interrupted {
            self.status = 128 + libc::SIGINT;
            return Err(Unwind::Interrupt);
        }

        Ok(())
    }

    /// Runs the EXIT trap (once).
    pub fn run_exit_trap(&mut self) {
        let Some(action) = self.traps.remove(&0) else {
            return;
        };

        let status = self.status;
        let result = self.run_trap_action(action);
        if result != Err(Unwind::Exit) {
            self.status = status;
        }
    }

    /// Runs a trap action, where `exit` defaults to the status before it.
    fn run_trap_action(&mut self, action: Vec<u8>) -> Res {
        let saved = self.trap_status.replace(self.status);
        let result = self.run_string(action);
        self.trap_status = saved;
        result
    }
}

/// Formats an expanded command like `a=1 echo 'b c'`.
fn format_command(assigns: &[(String, Vec<u8>)], argv: &[Vec<u8>]) -> Vec<u8> {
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

    words.join(&b' ')
}

/// Returns true if the pipeline is a single compound command other than a
/// subshell.
fn is_compound(pipeline: &Pipeline) -> bool {
    if pipeline.commands.len() != 1 {
        return false;
    }

    match &pipeline.commands[0] {
        Command::Compound(Compound::Subshell(_), ..) => false,
        Command::Compound(..) => true,
        _ => false,
    }
}
