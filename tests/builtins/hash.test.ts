import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("hash", () => {
    test("hash remembers and reports utility paths", async () => {
        const script = `
            hash ls
            hash | grep -c '^/.*ls$'

            hash -r
            [ -z "$(hash)" ] && echo reset

            hash ls
            PATH=/nonexistent
            [ -z "$(hash)" ] && echo path-changed

            hash nosuch 2>/dev/null
            echo $?
        `;

        await expectStdout(script, "1\nreset\npath-changed\n1\n");
    });

    test("hash lists utilities that have run", async () => {
        const script = `
            ls > /dev/null
            hash | grep -c '/ls$'
            hash -r
            PATH=$PATH ls > /dev/null
            command -p ls > /dev/null
            /bin/ls > /dev/null
            hash
        `;

        await expectStdout(script, "1\n");
    });
});
