import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("readonly", () => {
    test("rejects assignments", async () => {
        const script = `
            readonly R=1
            R=2
            echo unreachable
        `;

        await expectStdout(script, "", { status: 2 });

        const script2 = `
            readonly R=1
            (R=2) 2>/dev/null
            echo $? $R
        `;

        await expectStdout(script2, "2 1\n");
    });

    test("assignment to a read-only variable before a command", async () => {
        const script = `
            readonly R=1
            R=2 true
            echo unreachable
        `;

        await expectStdout(script, "", { status: 2 });

        const script2 = `
            readonly R=1
            f() { :; }
            R=2 f
            echo unreachable
        `;

        await expectStdout(script2, "", { status: 2 });
    });

    test("the listing is sorted", async () => {
        await expectStdout("readonly Y=1 X=2; readonly | grep -E ' (X|Y)='", "readonly X='2'\nreadonly Y='1'\n");
    });
});
