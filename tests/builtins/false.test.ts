import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("false", () => {
    test("fails", async () => {
        const script = `
            false
            echo $?
        `;

        await expectStdout(script, "1\n");
    });
});
