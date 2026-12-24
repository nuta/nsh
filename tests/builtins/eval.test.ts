import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("eval", () => {
    test("runs its arguments", async () => {
        const script = `
            x='echo a; echo b'
            eval $x
            eval 'y=1'
            echo $y
        `;

        await expectStdout(script, "a\nb\n1\n");
    });
});
