import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("export", () => {
    test("passes variables to commands", async () => {
        const script = `
            export A=1 B
            B=2
            sh -c 'echo $A $B'
        `;

        await expectStdout(script, "1 2\n");
    });

    test("-p is sorted", async () => {
        await expectStdout("export B=2 A=1; export -p | grep -E ' (A|B)='", "export A='1'\nexport B='2'\n");
    });

    test("invalid options", async () => {
        const script = `
            export -Z 2>/dev/null
            echo unreachable
        `;

        await expectStdout(script, "", { status: 2 });
    });
});
