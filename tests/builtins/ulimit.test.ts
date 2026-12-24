import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("ulimit", () => {
    test("ulimit", async () => {
        const script = `
            ulimit -n 100; ulimit -n; ulimit -Hn
            ulimit -Sn 50; ulimit -Sn; ulimit -Hn
            sh -c 'ulimit -n'
            ulimit 200; ulimit; ulimit -f
            (ulimit -c 0; ulimit -c)
            ulimit -a | grep -c '^-[cdfnst]: '
        `;

        await expectStdout(script, "100\n100\n50\n100\n50\n200\n200\n0\n6\n");
    });

    test("ulimit errors", async () => {
        const script = `
            ulimit -f 100
            ulimit -Hf 99999999; echo $?
            ulimit -n abc; echo $?
            ulimit -q; echo $?
            ulimit -n 1 2; echo $?
        `;

        const id = Bun.spawnSync(["id", "-u"]).stdout.toString().trim();
        const raised = id === "0" ? 0 : 1;
        await expectStdout(script, `${raised}\n2\n2\n2\n`);
    });
});
