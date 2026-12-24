import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("wait", () => {
    test("wait keeps the statuses of other finished jobs", async () => {
        const script = `
            (exit 3) & a=$!
            (exit 4) & b=$!
            sleep 0.1
            jobs > /dev/null
            wait $b; echo $?
            wait $a; echo $?
            wait $a 2>/dev/null; echo $?
        `;

        await expectStdout(script, "4\n3\n127\n");
    });

    test("invalid options", async () => {
        await expectStdout("wait -Z </dev/null 2>/dev/null; echo $?", "2\n");
    });
});
