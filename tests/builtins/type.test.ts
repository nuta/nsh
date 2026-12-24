import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("type", () => {
    test("builtins and keywords", async () => {
        const script = `
            type cd
            type if
            type exit
        `;

        await expectStdout(script, "cd is a shell builtin\nif is a shell keyword\nexit is a special shell builtin\n");
    });

    test("aliases", async () => {
        await expectStdout("alias ll='ls -l'; type ll cd if", "ll is an alias for ls -l\ncd is a shell builtin\nif is a shell keyword\n");
    });
});
