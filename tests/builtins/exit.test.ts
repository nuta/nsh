import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("exit", () => {
    test("exits with a status", async () => {
        const script = `
            echo a
            exit 3
            echo b
        `;

        await expectStdout(script, "a\n", { status: 3 });

        const script2 = `
            false
            exit
        `;

        await expectStdout(script2, "", { status: 1 });
    });
});
