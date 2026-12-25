import { describe, expect, test } from "bun:test";

import { writeFileSync } from "node:fs";
import { constants } from "node:os";
import path from "node:path";

import { NSH_BIN, tempDir } from "./helpers/shell";
import { PROMPT, PS2_PROMPT, type Session, startSession } from "./helpers/terminal";

describe("signals", () => {
    test("commands inherit ignored signals", async () => {
        await using session = await startSession();
        await session.command("trap '' INT");
        const output = await session.command(`sh -c 'kill -INT $$; echo "alive"'`);
        expect(output).toContain("alive\n");
    });

    test("commands do not inherit the signal actions of the shell", async () => {
        await using session = await startSession();
        const script = `sh -c "kill -TERM \\$\\$; echo alive"`;
        expect(await session.command(script)).not.toContain("alive\n");

        // Also in `eval`, which runs as if it were a script.
        expect(await session.command(`eval '${script}'`)).not.toContain("alive\n");
    });

    test("exec does not pass on the signal actions of the shell", async () => {
        await using session = await startSession();
        session.type("exec sh -c 'kill -TERM $$; exit 3'\r");
        expect(await session.exited()).not.toBe(3);
    });

    test("a failed exec keeps the shell and its signal actions", async () => {
        await using session = await startSession();
        expect(await session.command("exec nosuchcmd")).toContain("nosuchcmd: command not found\n");
        expect(await session.command("kill -TERM $$; echo status=$?")).toContain("status=0\n");
    });

    test("a job number is not reused while in use", async () => {
        await using session = await startSession();
        await session.command("sleep 0.05 & sleep 9 &");
        await session.command("wait %1");
        await session.command("sleep 9 &");
        const output = await session.command("jobs; kill %2 %3");
        expect(output).toContain("[2] - Running");
        expect(output).toContain("[3] + Running");
    });

    test("wait returns the status of a job reported as done", async () => {
        await using session = await startSession();

        // The job may end at any time. Show prompts until one of them reports it.
        let output = await session.command("(exit 5) &");
        for (let i = 0; i < 30 && !output.includes("Done"); i++) {
            output += await session.command("sleep 0.1");
        }

        expect(output).toContain("Done(5)");
        expect(await session.command("wait $!; echo status=$?")).toContain("status=5\n");
    });

    test("output without a newline is not erased by the prompt", async () => {
        await using session = await startSession();
        const output = await session.command("printf partial");

        // The mark and spaces fill a row, which wraps after the output.
        expect(output).toStartWith("partial%" + " ".repeat(79) + "\r");
    });

    test("an empty line shows the primary prompt again", async () => {
        await using session = await startSession();
        await session.command("false");
        for (const line of ["", "   ", "# comment"]) {
            expect(await session.command(line)).not.toContain("> \r");
        }

        expect(await session.command("echo status=$?")).toContain("status=1\n");
    });

    test("Ctrl-C abandons the whole command", async () => {
        await using session = await startSession();
        for (const line of ["if true", "echo 'open", "cat <<EOF", "echo $((1 +", "echo a &&"]) {
            session.type(line + "\r");
            await session.waitFor(PS2_PROMPT);
            session.type("abc");
            await session.waitFor("abc");
            session.type("\x03");
            await session.waitFor("^C");
            await session.waitFor(PROMPT);
            expect(await session.command("echo status=$?")).toContain("status=130\n");
        }
    });

    test("Ctrl-C abandons the first line", async () => {
        await using session = await startSession();
        session.type("echo no");
        await session.waitFor("echo no");
        session.type("\x03");
        await session.waitFor("^C");
        await session.waitFor(PROMPT);
        expect(await session.command("echo yes")).toContain("yes\n");
    });
});

describe("startup and exit", () => {
    test("ENV is expanded and run", async () => {
        using dir = tempDir();
        writeFileSync(path.join(dir.path, "env"), "x=loaded\n");
        await using session = await startSession({ ENV: "$DIR/env", DIR: dir.path });
        expect(await session.command("echo x=$x")).toContain("x=loaded\n");
    });

    test("a missing ENV file is ignored", async () => {
        await using session = await startSession({ ENV: "/nonexistent/env" });
        expect(await session.command("echo ok")).toContain("ok\n");
    });

    test("Ctrl-D exits the shell", async () => {
        await using session = await startSession();
        session.type("\x04");
        expect(await session.exited()).toBe(0);
    });

    test("set -o ignoreeof", async () => {
        await using session = await startSession();
        await session.command("set -o ignoreeof");
        for (let i = 0; i < 2; i++) {
            session.type("\x04");
            await session.waitFor('Ctrl-D is ignored. Type "exit" to quit.');
            await session.waitFor(PROMPT);
        }

        expect(await session.command("echo alive")).toContain("alive\n");
        session.type("exit 3\r");
        expect(await session.exited()).toBe(3);
    });
});

describe("semantic prompt marks", () => {
    test("mark the prompt, the input, and the output of a command", async () => {
        await using session = await startSession();
        session.type("sh -c 'echo out; exit 3'\r");
        const output = await session.waitFor("\x1b]133;D;3\x1b\\");
        expect(output).toEndWith("\x1b]133;C\x1b\\out\r\n\x1b]133;D;3\x1b\\");

        // The next prompt.
        const prompt = await session.waitFor(PROMPT + "\x1b]133;B\x1b\\");
        expect(prompt).toEndWith("\x1b]133;A;cl=line;redraw=0\x1b\\" + PROMPT + "\x1b]133;B\x1b\\");
    });

    test("report the working directory before each prompt", async () => {
        await using session = await startSession();
        session.type("mkdir 'a b' && cd 'a b'\r");
        const output = await session.waitFor("/a%20b\x1b\\");
        expect(output).toMatch(/\x1b\]7;file:\/\/[^/]*\/[^\x1b]*\/a%20b\x1b\\$/);
    });

    test("mark continuation lines as secondary prompts", async () => {
        await using session = await startSession();
        session.type("if true\r");
        // PS2_PROMPT includes the mark of a secondary prompt.
        await session.waitFor(PS2_PROMPT);
    });
});

describe("job control", () => {
    /// Runs a command, and presses a key once it has printed "ready".
    async function interrupt(session: Session, line: string, key: string): Promise<string> {
        session.type(line + "\r");
        await session.waitFor("\r\n");
        await session.waitFor("ready");
        session.type(key);
        return await session.waitFor(PROMPT);
    }

    test("Ctrl-Z stops a command, and fg and bg continue it", async () => {
        await using session = await startSession();
        const stopped = await interrupt(session, "sh -c 'echo ready; sleep 0.3; exit 3'", "\x1a");
        expect(stopped).toContain("[1] + Stopped sh -c 'echo ready; sleep 0.3; exit 3'\r\n");
        expect(await session.command("echo status=$?")).toContain(`status=${128 + constants.signals.SIGTSTP}\n`);
        expect(await session.command("jobs")).toContain("[1] + Stopped sh -c");

        const output = await session.command("fg");
        expect(output).toContain("sh -c 'echo ready; sleep 0.3; exit 3'\n");
        expect(await session.command("echo status=$?")).toContain("status=3\n");
        expect(await session.command("jobs; echo none")).toStartWith("none\n");

        await interrupt(session, "sh -c 'echo ready; sleep 0.3; exit 4'", "\x1a");
        expect(await session.command("bg")).toContain("[1] sh -c");
        expect(await session.command("wait %1; echo status=$?")).toContain("status=4\n");
    });

    test("Ctrl-Z stops a whole pipeline and abandons the command line", async () => {
        await using session = await startSession();
        const line = "while true; do { echo ready; sleep 9; } | cat; done; echo no";
        const output = await interrupt(session, line, "\x1a");
        expect(output).toContain("[1] + Stopped { echo ready; sleep 9; } | cat\r\n");
        expect(output).not.toContain("no\r\n");

        // Ctrl-C ends it once it's in the foreground again.
        session.type("fg\r");
        await session.waitFor("| cat\r\n");
        session.type("\x03");
        await session.waitFor(PROMPT);
        expect(await session.command("echo status=$?")).toContain("status=130\n");
        expect(await session.command("jobs; echo none")).toStartWith("none\n");
    });

    test("Ctrl-C stops loops and lists", async () => {
        await using session = await startSession();
        const line = "while true; do sh -c 'echo ready; sleep 9'; done; echo no";
        expect(await interrupt(session, line, "\x03")).not.toContain("no\r\n");
        expect(await session.command("echo status=$?")).toContain("status=130\n");
    });

    test("Ctrl-C runs the trap", async () => {
        await using session = await startSession();
        await session.command("trap 'echo trapped' INT");
        expect(await interrupt(session, "sh -c 'echo ready; sleep 9'", "\x03")).toContain("trapped");
    });

    test("Ctrl-Z does not stop a command substitution", async () => {
        await using session = await startSession();
        const line = "x=$(echo ready >&2; sleep 0.3; echo end); echo $x";
        expect(await interrupt(session, line, "\x1a")).toContain("end\r\n");
    });

    test("a background job is stopped if it reads the terminal", async () => {
        await using session = await startSession();
        await session.command("sh -c 'read x; echo got=$x' &");
        expect(await session.command("sleep 0.2")).toContain("[1] + Stopped (SIGTTIN) sh -c");
        session.type("fg\r");
        await session.waitFor("got=$x'\r\n");
        session.type("hello\r");
        await session.waitFor("got=hello\r\n");
    });

    test("the current job and job names", async () => {
        await using session = await startSession();
        await interrupt(session, "sh -c 'echo ready; sleep 9'", "\x1a");
        await session.command("sleep 8 &");
        await session.command("sleep 7 &");
        const jobs = await session.command("jobs");
        expect(jobs).toContain("[1] + Stopped sh -c");
        expect(jobs).toContain("[2]   Running sleep 8\n");
        expect(jobs).toContain("[3] - Running sleep 7\n");
        expect(await session.command("kill %sleep")).toContain("matches more than one job");
        expect(await session.command("kill %nosuch")).toContain("job not found");
        await session.command("kill %?8; kill %3; kill %sh");
        const done = await session.command("wait; sleep 0.1; jobs; echo end");
        expect(done).not.toContain("Running");
        expect(done).not.toContain("Stopped");
    });

    test("terminal modes changed by a stopped job are restored", async () => {
        await using session = await startSession();
        const script = "stty -echo -icanon; echo ready; sleep 0.2; stty -a | grep -c -e -icanon";
        await interrupt(session, `sh -c '${script}'`, "\x1a");
        expect(await session.command("stty -a | grep -c -e -icanon")).toStartWith("0\n");
        expect(await session.command("fg")).toContain("\n1\n");

        // A command which exits normally can change them.
        await session.command("stty -echo; true");
        expect(await session.command("stty -a | grep -c -e '-echo '")).toStartWith("1\n");
    });

    test("exit warns about stopped jobs once", async () => {
        await using session = await startSession();
        await interrupt(session, "sh -c 'echo ready; sleep 9'", "\x1a");
        expect(await session.command("exit 5")).toContain("Some jobs are stopped. Exit again to quit anyway.\n");
        await session.command("true");
        expect(await session.command("exit 5")).toContain("Some jobs are stopped. Exit again to quit anyway.\n");
        session.type("exit 5\r");
        expect(await session.exited()).toBe(5);
    });

    test("set -b reports a job while waiting for input", async () => {
        await using session = await startSession();
        await session.command("set -b");
        await session.command("(sleep 0.3; exit 2) &");
        session.type("echo typed");
        await session.waitFor("[1] + Done(2) ( sleep 0.3; exit 2; )\r\n");
        await session.waitFor("echo typed");
        session.type("\r");
        await session.waitFor("\r\n");
        expect(await session.waitFor("typed\r\n")).not.toContain("Done");
        expect(await session.waitFor(PROMPT)).not.toContain("Done");
    });

    test("a nested shell gives the terminal back", async () => {
        await using session = await startSession();

        // Some sh (e.g. dash) pass PS1 down, and others (e.g. bash) drop it.
        session.type(`sh -c 'unset PS1; ${NSH_BIN} --norc; read x; echo got=$x'\r`);
        await session.waitFor("\r\n");
        await session.waitFor(" $ ");
        session.type("sleep 0; echo inner\r");
        await session.waitFor("\r\n");
        await session.waitFor("inner\r\n");
        await session.waitFor(" $ ");
        session.type("exit\r");
        await session.waitFor("exit");
        await Bun.sleep(100);
        session.type("line\r");
        await session.waitFor("got=line\r\n");
        await session.waitFor(PROMPT);
        expect(await session.command("echo outer")).toContain("outer\n");
    });

    test("set +m runs commands in the process group of the shell", async () => {
        await using session = await startSession();
        await session.command("sh -c 'ps -o pgid= -p $$' > a; ps -o pgid= -p $$ > b");
        expect(await session.command("cmp -s a b; echo status=$?")).toContain("status=1\n");
        await session.command("set +m");
        await session.command("sh -c 'ps -o pgid= -p $$' > a; ps -o pgid= -p $$ > b");
        expect(await session.command("cmp -s a b; echo status=$?")).toContain("status=0\n");
        expect(await session.command("fg")).toContain("no job control");
    });
});

describe("completion", () => {
    /// Types text without a newline, presses Enter, and returns the output
    /// up to the next prompt.
    async function submit(session: Session, text: string): Promise<string> {
        session.type(text + "\r");

        // Every key press redraws the prompt: skip to the end of the line.
        await session.waitFor("\r\n");
        const output = await session.waitFor(PROMPT);
        return output.replace(/\x1b\[[0-9;?]*[a-zA-Z]/g, "").replaceAll("\r\n", "\n");
    }

    test("completes a file name", async () => {
        await using session = await startSession();
        await session.command("touch some-unique-file");
        expect(await submit(session, "ls some-uniq\t")).toContain("some-unique-file\n");
    });

    test("completes a command name", async () => {
        await using session = await startSession();
        expect(await submit(session, "ech\thello")).toContain("hello\n");
    });

    test("completes functions and aliases", async () => {
        await using session = await startSession();
        await session.command("my_func_x() { echo from-func; }");
        await session.command("alias my_alias_x='echo from-alias'");
        expect(await submit(session, "my_func\t")).toContain("from-func\n");
        expect(await submit(session, "my_alias\t")).toContain("from-alias\n");
    });

    test("completes a variable name", async () => {
        await using session = await startSession();
        await session.command("MYVAR_QQ=found");
        expect(await submit(session, "echo $MYVAR_\t")).toContain("found\n");
        expect(await submit(session, 'echo "${MYVAR_\t"')).toContain("found\n");
    });

    test("completes a directory with a slash", async () => {
        await using session = await startSession();
        await session.command("mkdir some-dir; touch some-dir/inner-file");
        expect(await submit(session, "ls some-d\tinner-f\t")).toContain("inner-file\n");
    });

    test("cd completes only directories", async () => {
        await using session = await startSession();
        await session.command("mkdir adir; touch afile");
        expect(await submit(session, "cd a\t; pwd")).toContain("/adir\n");
    });

    test("an alias of cd completes only directories", async () => {
        await using session = await startSession();
        await session.command("mkdir adir; touch afile; alias a=cd");
        expect(await submit(session, "a a\t; pwd")).toContain("/adir\n");
    });

    test("quotes special characters", async () => {
        await using session = await startSession();
        await session.command("echo data > 'my file'");
        expect(await submit(session, "cat my\t")).toContain("data\n");
        expect(await submit(session, 'cat "my\t')).toContain("data\n");
    });

    test("opens a menu with the first candidate selected", async () => {
        await using session = await startSession();
        await session.command("touch foo1 foo2");

        // The first Enter accepts the candidate, the second runs the line.
        session.type("echo foo\t");
        await session.waitFor("\x1b[7mfoo1\x1b[0m  foo2");
        session.type("\r\r");
        await session.waitFor("foo1\r\n");
        await session.waitFor(PROMPT);
    });

    test("Tab and arrows move the selection", async () => {
        await using session = await startSession();
        await session.command("touch foo1 foo2 foo3");
        session.type("echo foo\t\t\r\r");
        await session.waitFor("foo2\r\n");
        await session.waitFor(PROMPT);

        session.type("echo foo\t\x1b[Z\r\r");
        await session.waitFor("foo3\r\n");
        await session.waitFor(PROMPT);

        session.type("echo foo\t\x1b[C\r\r");
        await session.waitFor("foo2\r\n");
        await session.waitFor(PROMPT);

        session.type("echo foo\t\x1b[B\x1b[B\x1b[A\r\r");
        await session.waitFor("foo2\r\n");
        await session.waitFor(PROMPT);
    });

    test("Escape puts back what was typed", async () => {
        await using session = await startSession();
        await session.command("touch foo1 foo2");
        session.type("echo foo\t\t");
        await session.waitFor("foo2");
        session.type("\x1b");
        await Bun.sleep(150);
        session.type("\r");
        await session.waitFor("foo\r\n");
        await session.waitFor(PROMPT);
    });

    test("a typed character accepts the selection and goes on", async () => {
        await using session = await startSession();
        await session.command("touch foo1 foo2");
        session.type("echo foo\tX\r");
        await session.waitFor("foo1 X\r\n");
        await session.waitFor(PROMPT);
    });

    test("the menu is erased when the line is run", async () => {
        await using session = await startSession();
        await session.command("touch foo1 foo2");
        session.type("echo foo\t");
        await session.waitFor("\x1b[7mfoo1\x1b[0m  foo2");
        session.type("\r\r");
        await session.waitFor("\x1b[J");
        expect(await session.command("echo still-works")).toContain("still-works\n");
    });

    test("completes the common prefix of the candidates", async () => {
        await using session = await startSession();
        await session.command("touch common-aa common-ab");
        expect(await submit(session, "ls comm\ta")).toContain("common-aa");
    });

    test("completes after a redirection", async () => {
        await using session = await startSession();
        await session.command("echo data > redirect-target");
        expect(await submit(session, "cat < redirect-t\t")).toContain("data\n");
    });

    test("does not repeat a closing quote or brace", async () => {
        await using session = await startSession();
        await session.command("echo data > 'my file'; MYVAR_QQ=found");
        expect(await submit(session, 'cat "my fi"\x1b[D\t')).toContain("data\n");
        expect(await submit(session, "echo ${MYVAR_}\x1b[D\t")).toContain("found\n");
    });

    test("completes on a continuation line", async () => {
        await using session = await startSession();
        await session.command("echo data > unique-file");
        session.type("cat \\\r");
        await session.waitFor(PS2_PROMPT);
        expect(await submit(session, "unique-f\t")).toContain("data\n");
    });

    test("does not quote a name inside an open quote of an earlier line", async () => {
        await using session = await startSession();
        await session.command("touch 'my file'");
        session.type('echo "abc\r');
        await session.waitFor(PS2_PROMPT);
        expect(await submit(session, 'ls my\t"')).toContain("abc\nls my\n");
    });

    test("completes after an apostrophe in single quotes", async () => {
        await using session = await startSession();
        await session.command(`touch "it's-a" "it's-b"`);
        session.type("echo 'it\t\t");
        await session.waitFor("\x1b[7mit's-a\x1b[0m  it's-b");
        session.type("\r\r");
        await session.waitFor("it's-a\r\n");
    });

    test("completes commands in the default PATH", async () => {
        await using session = await startSession();
        await session.command("unset PATH");
        expect(await submit(session, "unam\t")).toMatch(/Darwin|Linux/);
    });

    test("pasted tabs are not completed", async () => {
        await using session = await startSession();
        await session.command("touch foo1 foo2");
        const output = await submit(session, "\x1b[200~\techo\tfoo\t\recho second\x1b[201~");
        expect(output).toContain("foo\n");
        expect(output).not.toContain("foo1");
        await session.waitFor("second\r\n");
        await session.waitFor(PROMPT);

        // Completion works again after the paste.
        expect(await submit(session, "ech\tdone")).toContain("done\n");
    });
});

describe("syntax highlighting", () => {
    test("colors commands, strings, variables and operators", async () => {
        await using session = await startSession({ NO_COLOR: "" });
        session.type("echo 'a' $HOME | cat\r");
        await session.waitFor(
            "\x1b[0;32mecho\x1b[0m \x1b[0;33m'a'\x1b[0m \x1b[0;36m$HOME\x1b[0m \x1b[0;35m|\x1b[0m \x1b[0;32mcat\x1b[0m\r",
        );
    });

    test("a missing command is red", async () => {
        await using session = await startSession({ NO_COLOR: "" });
        session.type("no-such-command-x\r");
        await session.waitFor("\x1b[0;31mno-such-command-x\x1b[0m\r");
    });

    test("a function defined earlier is found", async () => {
        await using session = await startSession({ NO_COLOR: "" });
        session.type("my_func_y() { :; }\r");
        await session.waitFor(PROMPT);
        session.type("my_func_y\r");
        await session.waitFor("\x1b[0;32mmy_func_y\x1b[0m\r");
    });

    test("NO_COLOR draws the line plain", async () => {
        await using session = await startSession();
        expect(await session.command("echo plain")).toContain("plain\n");
    });
});

describe("git prompt", () => {
    /// Runs git in `dir` without the user's configuration.
    function git(dir: string, ...args: string[]) {
        const env = { PATH: process.env.PATH ?? "/usr/bin:/bin", HOME: dir, GIT_CONFIG_NOSYSTEM: "1" };
        const result = Bun.spawnSync(["git", "-C", dir, ...args], { env });
        expect(result.exitCode).toBe(0);
    }

    test("the default prompt shows the branch and updates while waiting", async () => {
        using repo = tempDir();
        git(repo.path, "init", "-q", "-b", "main");
        await using session = await startSession({ PS1: undefined }, " $ ");

        session.type(`cd ${repo.path}\r`);
        await session.waitFor("\x1b[32m[main]\x1b[0m $ ");

        // Another process switches the branch and starts a merge.
        git(repo.path, "symbolic-ref", "HEAD", "refs/heads/topic");
        await session.waitFor("\x1b[32m[topic]\x1b[0m $ ");
        writeFileSync(path.join(repo.path, ".git", "MERGE_HEAD"), "");
        await session.waitFor("\x1b[32m[topic|merge]\x1b[0m $ ");

        // What is being typed is kept.
        session.type("echo hi");
        await session.waitFor("echo hi");
        git(repo.path, "symbolic-ref", "HEAD", "refs/heads/main");
        await session.waitFor("\x1b[32m[main|merge]\x1b[0m $ ");
        await session.waitFor("echo hi");
    });
});

describe("read", () => {
    test("-n, -s, and -p on a terminal", async () => {
        await using session = await startSession();
        session.type(`read -n 2 -s -p 'Q? ' a; echo; echo "[$a]"\r`);

        // Wait for the prompt after the mark of the command start, not the one
        // in the echoed command line.
        await session.waitFor("\x1b]133;C\x1b\\Q? ");

        // Two characters end the input without Enter, and are not echoed.
        session.type("xy");
        const output = await session.waitFor("[xy]");
        expect(output.slice(0, -"[xy]".length)).not.toContain("xy");
        await session.waitFor(PROMPT);

        // The terminal modes are restored.
        const modes = await session.command("stty -a");
        expect(modes).toMatch(/(^|\s)echo(\s|$)/);
        expect(modes).toMatch(/(^|\s)icanon(\s|$)/);
    });
});

describe("history", () => {
    /// Ends the prompt, where the line starts.
    const INPUT = "\x1b]133;B\x1b\\";

    test("Up and Down recall commands", async () => {
        await using session = await startSession();
        await session.command("echo first");
        await session.command("echo second");
        session.type("\x1b[A\x1b[A");
        await session.waitFor("echo first");
        session.type("\x1b[B");
        await session.waitFor("echo second");
        session.type("\r");
        await session.waitFor("second\r\n");
    });

    test("Down goes back to what was typed", async () => {
        await using session = await startSession();
        await session.command("echo old");
        session.type("draft\x1b[A");
        await session.waitFor("echo old");
        session.type("\x1b[B");
        await session.waitFor(PROMPT + INPUT + "draft");
    });

    test("Ctrl-R finds a command with a fuzzy query", async () => {
        await using session = await startSession();
        await session.command("echo hello-$((1+1)) world");
        await session.command("echo other");
        session.type("\x12hw");
        await session.waitFor("\x1b[36m[history (^R to change the scope)]\x1b[0m: \x1b[1mhw\x1b[0m" + INPUT);
        await session.waitFor("echo hello-$((1+1)) world");
        session.type("\r");
        await session.waitFor(PROMPT + INPUT + "echo hello-$((1+1)) world");
        session.type("\r");
        await session.waitFor("hello-2 world\r\n");
    });

    test("Ctrl-R again limits the search to the current directory", async () => {
        await using session = await startSession();
        await session.command("mkdir sub && cd sub");
        await session.command("echo in-sub");
        await session.command("cd ..");
        await session.command("echo in-top");
        session.type("\x12\x12");
        await session.waitFor("\x1b[36m[history (same dir)]\x1b[0m: \x1b[1m\x1b[0m" + INPUT);
        const rows = await session.waitFor("mkdir sub");
        expect(rows).toContain("echo in-top");
        expect(rows).not.toContain("in-sub");
    });

    test("Escape leaves the line as typed", async () => {
        await using session = await startSession();
        await session.command("echo old");
        session.type("abc\x12old");
        await session.waitFor("\x1b[36m[history (^R to change the scope)]\x1b[0m: \x1b[1mold\x1b[0m");
        session.type("\x1b");
        await session.waitFor(PROMPT + INPUT + "abc");
        session.type("\r");
        await session.waitFor("abc: command not found");
    });

    test("Tab in Ctrl-R fills the line without running it", async () => {
        await using session = await startSession();
        await session.command("echo old");
        session.type("\x12old\t");
        await session.waitFor(PROMPT + INPUT + "echo old");
        session.type("\r");
        await session.waitFor("old\r\n");
    });

    test("commands are shared with the next shell through HISTFILE", async () => {
        using dir = tempDir();
        const HISTFILE = path.join(dir.path, "history");
        {
            await using session = await startSession({ HISTFILE });
            await session.command("echo remembered");
        }

        await using session = await startSession({ HISTFILE });
        session.type("\x1b[A");
        await session.waitFor("echo remembered");
    });

    test("a command starting with a space is not recorded", async () => {
        using dir = tempDir();
        const HISTFILE = path.join(dir.path, "history");
        await using session = await startSession({ HISTFILE });
        await session.command(" echo secret");
        await session.command("echo public");
        const text = await Bun.file(HISTFILE).text();
        expect(text).toContain("echo public");
        expect(text).not.toContain("secret");
    });
});
