import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("unalias", () => {
    test("invalid options", async () => {
        await expectStdout("unalias -Z </dev/null 2>/dev/null; echo $?", "2\n");
    });
});
