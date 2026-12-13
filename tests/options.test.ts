import { describe, test } from "bun:test";

import { expectOutput, run } from "./helpers/shell";

describe("set -e", () => {
    test("exits on failure", async () => {
        await expectOutput("set -e; echo a; false; echo b", "a\n", { status: 1 });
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
        await expectOutput(script, "survived\n");
    });

    test("subshell failure exits", async () => {
        await expectOutput("set -e; (false); echo unreachable", "", { status: 1 });
    });

    test("command substitution in assignment", async () => {
        await expectOutput("set -e; x=$(false); echo unreachable", "", { status: 1 });
    });
});

describe("set -x", () => {
    test("traces commands", async () => {
        const result = await expectOutput("set -x; x=1; echo $x 'a b'", "1 a b\n");
        if (result.stderr !== "+ x=1\n+ echo 1 'a b'\n") {
            throw new Error(`unexpected stderr: ${JSON.stringify(result.stderr)}`);
        }
    });
});

describe("set -n", () => {
    test("does not execute", async () => {
        await expectOutput("set -n; echo hidden", "");
    });
});

describe("special builtin errors", () => {
    test("exit a non-interactive shell", async () => {
        await expectOutput("shift 5; echo unreachable", "", { status: 2 });
        await expectOutput(". ./missing; echo unreachable", "", { status: 1 });
    });

    test("regular builtin errors do not", async () => {
        await expectOutput("cd /missing 2>/dev/null; echo $?", "1\n");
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
        if (result.status !== 2 || !result.stderr.includes("unexpected end of file")) {
            throw new Error(`unexpected: ${JSON.stringify(result)}`);
        }
    });

    test("commands before the error run", async () => {
        await expectOutput("echo before\nfi\necho after", "before\n", { status: 2 });
    });
});
