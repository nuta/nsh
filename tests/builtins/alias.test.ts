import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("alias", () => {
    test("the listing is sorted", async () => {
        await expectStdout("alias b=2 a=1; alias", "a='1'\nb='2'\n");
    });
});
