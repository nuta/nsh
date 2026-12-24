import { describe, expect, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe(". and source", () => {
    test(". runs a file in the current shell", async () => {
        const script = `
            . ./lib.sh
            echo $msg
            . ./ret.sh
            echo $?
        `;

        await expectStdout(script, "hello\n4\n", {
            files: { "lib.sh": "msg=hello\n", "ret.sh": "return 4\necho unreachable\n" },
        });
    });

    test(". accepts --", async () => {
        const script = `
            . -- ./lib.sh c d
            echo $1 $2 $msg
        `;

        await expectStdout(script, "c d\na b hello\n", {
            args: ["a", "b"],
            files: { "lib.sh": "echo $1 $2; msg=hello\n" },
        });
    });

    test("source is an alias of .", async () => {
        const script = `
            source ./lib.sh c
            echo $msg
            source ./missing.sh
            echo unreachable
        `;

        const result = await expectStdout(script, "c\nhello\n", {
            status: 1,
            files: { "lib.sh": "echo $1; msg=hello\n" },
        });
        expect(result.stderr).toContain("source: ./missing.sh: ");
    });
});
