import { describe, expect, test } from "bun:test";
import { mkdirSync, realpathSync } from "node:fs";

import { NSH_BIN, expectStdout, run, tempDir } from "./helpers/shell";

describe("set -e", () => {
    test("compound commands failing where -e is ignored", async () => {
        const script = `
            set -e

            for i in 1; do false && true; done
            echo for

            case x in x) false && true;; esac
            echo case

            { false && true; }
            echo group

            if true; then false && true; fi
            echo if

            false && true
            (exit 1)
            echo unreachable
        `;

        await expectStdout(script, "for\ncase\ngroup\nif\n", { status: 1 });
    });

    test("exits on failure", async () => {
        const script = `
            set -e
            echo a
            false
            echo b
        `;

        await expectStdout(script, "a\n", { status: 1 });
    });

    test("ignored in conditions and and-or lists", async () => {
        const script = `
            set -e

            if false; then :; fi
            while false; do :; done
            false || true
            false && true
            ! true
            { false; } || :

            echo survived
        `;

        await expectStdout(script, "survived\n");
    });

    test("subshell failure exits", async () => {
        const script = `
            set -e
            (false)
            echo unreachable
        `;

        await expectStdout(script, "", { status: 1 });
    });

    test("command substitution in assignment", async () => {
        const script = `
            set -e
            x=$(false)
            echo unreachable
        `;

        await expectStdout(script, "", { status: 1 });
    });
});

describe("set -x", () => {
    test("traces commands", async () => {
        const script = `
            set -x
            x=1
            echo $x 'a b'
        `;

        const result = await expectStdout(script, "1 a b\n");
        if (result.stderr !== "+ x=1\n+ echo 1 'a b'\n") {
            throw new Error(`unexpected stderr: ${JSON.stringify(result.stderr)}`);
        }
    });
});

describe("set -n", () => {
    test("does not execute", async () => {
        const script = `
            set -n
            echo hidden
        `;

        await expectStdout(script, "");
    });
});

describe("set -v", () => {
    test("echoes input as it is read", async () => {
        const result = await run("set -v\necho a\nset +v\necho b\n", { viaStdin: true });
        if (result.stdout !== "a\nb\n" || result.stderr !== "echo a\nset +v\n") {
            throw new Error(`unexpected: ${JSON.stringify(result)}`);
        }
    });

    test("echoes input once in a command substitution", async () => {
        const script = "set -v\necho $((echo a) | cat)\n";
        const result = await expectStdout(script, "a\n", { viaStdin: true });
        expect(result.stderr).toBe("echo $((echo a) | cat)\n");
    });
});

describe("set -h", () => {
    test("is accepted and shown in $-", async () => {
        const script = `
            set -h
            echo $-
            set +h
            echo "[$-]"
        `;

        await expectStdout(script, "h\n[]\n");
    });
});

describe("special builtin errors", () => {
    test("exit a non-interactive shell", async () => {
        const script = `
            shift 5
            echo unreachable
        `;

        await expectStdout(script, "", { status: 2 });

        const script2 = `
            . ./missing
            echo unreachable
        `;

        await expectStdout(script2, "", { status: 1 });
    });

    test("regular builtin errors do not", async () => {
        const script = `
            cd /missing 2>/dev/null
            echo $?
        `;

        await expectStdout(script, "1\n");
    });
});

describe("syntax errors", () => {
    test("are reported", async () => {
        const result = await run("echo ok\nif; then fi");
        if (result.status !== 2 || !result.stderr.includes("syntax error")) {
            throw new Error(`unexpected: ${JSON.stringify(result)}`);
        }
    });

    test("unterminated", async () => {
        const result = await run("echo 'abc");
        if (result.status !== 2 || !result.stderr.includes("unexpected end of input")) {
            throw new Error(`unexpected: ${JSON.stringify(result)}`);
        }
    });

    test("commands before the error run", async () => {
        await expectStdout("echo before\nfi\necho after", "before\n", { status: 2 });
    });
});

describe("default prompt", () => {
    /// Runs an interactive shell reading `input` and returns the prompts (stderr).
    async function prompts(input: string, env: Record<string, string> = {}): Promise<string> {
        using dir = tempDir();
        const home = realpathSync(dir.path);
        mkdirSync(`${home}/sub`);
        const proc = Bun.spawn([NSH_BIN, "-i"], {
            cwd: home,
            env: { PATH: process.env.PATH ?? "/usr/bin:/bin", HOME: home, ...env },
            stdin: new Response(input),
            stdout: "pipe",
            stderr: "pipe",
            // Don't let it take the terminal running the tests.
            detached: true,
        });

        const [stderr] = await Promise.all([new Response(proc.stderr).text(), proc.exited]);
        return stderr;
    }

    test("shows the current directory in cyan with HOME as ~", async () => {
        const stderr = await prompts("cd sub\nexit\n");
        expect(stderr).toBe("\x1b[36m~\x1b[0m $ \x1b[36m~/sub\x1b[0m $ ");
    });

    test("shows the full path outside HOME", async () => {
        const stderr = await prompts("cd /\nexit\n");
        expect(stderr).toEndWith("\x1b[36m/\x1b[0m $ ");
    });

    test("PS1 replaces it", async () => {
        const stderr = await prompts("exit\n", { PS1: "custom> " });
        expect(stderr).toBe("custom> ");
    });
});

describe("~/.nshrc", () => {
    /// Runs a shell with `rc` as ~/.nshrc, reading `input` from stdin.
    async function runWithRc(rc: string, input: string, flags: string[] = ["-i"]) {
        using dir = tempDir();
        await Bun.write(`${dir.path}/.nshrc`, rc);
        const proc = Bun.spawn([NSH_BIN, ...flags], {
            cwd: dir.path,
            env: { PATH: process.env.PATH ?? "/usr/bin:/bin", HOME: dir.path, PS1: "" },
            stdin: new Response(input),
            stdout: "pipe",
            stderr: "pipe",
            // Don't let it take the terminal running the tests.
            detached: true,
        });

        const [stdout, stderr, status] = await Promise.all([
            new Response(proc.stdout).text(),
            new Response(proc.stderr).text(),
            proc.exited,
        ]);
        return { stdout, stderr, status };
    }

    test("is run by an interactive shell", async () => {
        const result = await runWithRc("alias hi='echo hello'\nFOO=bar\n", "hi\necho $FOO\n");
        expect(result.stdout).toBe("hello\nbar\n");
    });

    test("is not run by a non-interactive shell", async () => {
        const result = await runWithRc("echo rc\n", "echo main\n", ["-s"]);
        expect(result.stdout).toBe("main\n");
    });

    test("an error stops the rc file but not the shell", async () => {
        const result = await runWithRc("echo one\nfi\necho two\n", "echo main\n");
        expect(result.stdout).toBe("one\nmain\n");
    });

    test("exit in the rc file exits the shell", async () => {
        const result = await runWithRc("exit 3\n", "echo main\n");
        expect(result.stdout).toBe("");
        expect(result.status).toBe(3);
    });

    test("--norc skips it", async () => {
        const result = await runWithRc("echo rc\n", "echo main\n", ["-i", "--norc"]);
        expect(result.stdout).toBe("main\n");
    });
});

describe("command line options", () => {
    async function nsh(...args: string[]) {
        const proc = Bun.spawn([NSH_BIN, ...args], {
            stdin: "ignore",
            stdout: "pipe",
            stderr: "pipe",
            // Don't let it take the terminal running the tests.
            detached: true,
        });
        const [stdout, stderr, status] = await Promise.all([
            new Response(proc.stdout).text(),
            new Response(proc.stderr).text(),
            proc.exited,
        ]);
        return { stdout, stderr, status };
    }

    test("login shell", async () => {
        expect((await nsh("-l", "-c", "echo a")).stdout).toBe("a\n");
        expect((await nsh("--login", "-c", "echo b")).stdout).toBe("b\n");
        expect((await nsh("-lc", "echo $1", "sh", "--login")).stdout).toBe("--login\n");
    });

    test("--version", async () => {
        const result = await nsh("--version");
        expect(result.stdout).toMatch(/^\d+\.\d+\.\d+\n$/);
        expect(result.status).toBe(0);
    });

    test("unknown long options", async () => {
        const result = await nsh("--nope");
        expect(result.stderr).toContain("--nope: invalid option");
        expect(result.status).toBe(2);
    });

    test("a script that cannot be read", async () => {
        await expectStdout(`${NSH_BIN} ./nosuch 2>/dev/null; echo $?`, "127\n");
        await expectStdout(`mkdir d; ${NSH_BIN} ./d 2>/dev/null; echo $?`, "126\n");
    });
});

describe("PS4", () => {
    test("command substitutions in it are not traced", async () => {
        const script = `PS4='$(echo hi)> '; set -x; echo a; x=$(echo b)`;
        const result = await expectStdout(script, "a\n");
        expect(result.stderr).toBe("hi> echo a\nhi> echo b\nhi> x=b\n");
    });
});
