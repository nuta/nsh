import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("exec", () => {
    test("exec replaces the shell", async () => {
        const script = `
            exec echo replaced
            echo unreachable
        `;

        await expectStdout(script, "replaced\n");
    });

    test("exec passes assignments to the command", async () => {
        await expectStdout("x=1 exec sh -c 'echo x=$x'", "x=1\n");
    });

    test("a failed exec runs the EXIT trap", async () => {
        await expectStdout("trap 'echo bye' EXIT; exec ./nosuchcmd; echo no", "bye\n", { status: 127 });
    });
});
