import { describe, expect, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("echo", () => {
    test("arguments and -n", async () => {
        const script = `
            echo a  b
            echo -n c
            echo
        `;

        await expectStdout(script, "a b\nc\n");
    });

    test("escapes", async () => {
        const script = `
            echo 'a\\tb\\nc\\c'
            echo d
        `;

        await expectStdout(script, "a\tb\ncd\n");
    });

    test("-e, -E, and combined options", async () => {
        const script = `
            echo -e 'a\\tb'
            echo -E 'a\\tb'
            echo -nE 'c\\n'; echo
            echo -E -e 'd\\te'
            echo -x - -- -n
            echo -n -e
            echo f
        `;

        await expectStdout(script, "a\tb\na\\tb\nc\\n\nd\te\n-x - -- -n\nf\n");
    });

    test("write errors are reported", async () => {
        const script = `
            echo a >&-
            echo $?
        `;

        const result = await expectStdout(script, "1\n");
        expect(result.stderr).toContain("write error: Bad file descriptor");
    });
});
