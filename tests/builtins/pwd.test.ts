import { describe, expect, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("pwd", () => {
    test("logical paths with symlinks", async () => {
        const script = `
            mkdir real
            ln -s real link
            cd link

            basename $(pwd)
            basename $(pwd -P)

            cd ..

            ls -d real
        `;

        await expectStdout(script, "link\nreal\nreal\n");
    });

    test("pwd options", async () => {
        const script = `
            mkdir real
            ln -s real link
            cd link

            basename $(pwd -P -L)
            basename $(pwd -L -P)

            pwd -X
            echo $?
        `;

        const result = await expectStdout(script, "link\nreal\n2\n");
        expect(result.stderr).toContain("-X: invalid option");
    });

    test("pwd -L ignores PWD with dot components", async () => {
        const script = `
            mkdir -p a/b
            cd a/b
            out=$(pwd -P)

            PWD="$PWD/."
            [ "$(pwd -L)" = "$out" ] && echo dot

            PWD="$PWD/../b"
            [ "$(pwd -L)" = "$out" ] && echo dotdot

            PWD="$out"
            [ "$(pwd -L)" = "$out" ] && echo kept
        `;

        await expectStdout(script, "dot\ndotdot\nkept\n");
    });

    test("write errors are reported", async () => {
        const script = `
            pwd >&-
            echo $?
        `;

        const result = await expectStdout(script, "1\n");
        expect(result.stderr).toContain("write error: Bad file descriptor");
    });
});
