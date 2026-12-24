import { describe, expect, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("unset", () => {
    test("variables and functions", async () => {
        const script = `
            v=1
            unset v

            echo \${v-unset}

            f() { :; }
            unset -f f

            f 2>/dev/null || echo nofunc
        `;

        await expectStdout(script, "unset\nnofunc\n");
    });

    test("unset with an invalid name", async () => {
        const script = `
            unset -v 1
            echo $?

            f-g() { echo f; }
            unset f-g

            f-g 2>/dev/null || echo gone
        `;

        const result = await expectStdout(script, "1\ngone\n");
        expect(result.stderr).toContain("1: invalid variable name");
    });

    test("unset with a read-only variable exits the shell", async () => {
        await expectStdout("readonly x=1; unset x; echo no", "", { status: 2 });
        await expectStdout("readonly x=1; command unset x; echo $?", "2\n");
    });

    test("--", async () => {
        const script = `
            f() { :; }
            unset -f -- f
            command -v f || echo gone
        `;

        await expectStdout(script, "gone\n");
    });

    test("invalid options", async () => {
        const script = `
            unset -Z 2>/dev/null
            echo unreachable
        `;

        await expectStdout(script, "", { status: 2 });
    });
});
