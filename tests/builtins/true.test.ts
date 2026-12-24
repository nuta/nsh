import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("true", () => {
    test("succeeds", async () => {
        const script = `
            true
            echo $?
        `;

        await expectStdout(script, "0\n");
    });
});
