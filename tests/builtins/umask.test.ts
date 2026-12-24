import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("umask", () => {
    test("symbolic modes copying permissions", async () => {
        const script = `
            umask 022
            umask u=g
            umask

            umask 027
            umask g=u
            umask

            umask 022
            umask go+u
            umask

            umask 077
            umask a+X
            umask
        `;

        await expectStdout(script, "0222\n0007\n0000\n0066\n");
    });

    test("X uses the original permissions", async () => {
        const script = `
            umask 0777
            umask u+x,a+X
            umask
            umask -S

            umask 0000
            umask a-x,a+X
            umask
            umask -S
        `;

        await expectStdout(script, "0677\nu=x,g=,o=\n0000\nu=rwx,g=rwx,o=rwx\n");
    });

    test("octal and symbolic modes", async () => {
        const script = `
            umask 027
            umask
            umask -S
            umask u=rwx,g=,o=
            umask
        `;

        await expectStdout(script, "0027\nu=rwx,g=rx,o=\n0077\n");
    });

    test("an invalid mode does not change the mask", async () => {
        const script = `
            umask 027
            umask
            umask -S
            umask 8 2>/dev/null
            umask
        `;

        await expectStdout(script, "0027\nu=rwx,g=rx,o=\n0027\n");
    });

    test("invalid options", async () => {
        await expectStdout("umask -Z </dev/null 2>/dev/null; echo $?", "2\n");
    });
});
