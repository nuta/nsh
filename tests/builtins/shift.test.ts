import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("shift", () => {
    test("shifts positional parameters", async () => {
        const script = `
            set -- a b
            shift
            echo $@ $#
            set -- x y z
            echo $3
        `;

        await expectStdout(script, "b 1\nz\n");
    });
});
