import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe(":", () => {
    test("succeeds", async () => {
        const script = `
            :
            echo $?
        `;

        await expectStdout(script, "0\n");
    });
});
