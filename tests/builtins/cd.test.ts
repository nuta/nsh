import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("cd", () => {
    test("changes the directory", async () => {
        const script = `
            mkdir -p a/b
            cd a/b

            basename $(pwd)
            cd ..
            basename $PWD
            cd - >/dev/null
            basename $PWD
        `;

        await expectStdout(script, "b\na\nb\n");
    });

    test("cd - prints the new directory", async () => {
        const script = `
            mkdir a
            cd a
            cd ..
            cd - | xargs basename
        `;

        await expectStdout(script, "a\n");
    });

    test("CDPATH", async () => {
        const script = `
            mkdir -p base/target
            CDPATH=$PWD/base
            cd target | xargs basename
            cd target >/dev/null

            basename $PWD
        `;

        await expectStdout(script, "target\ntarget\n");
    });

    test("an empty CDPATH entry is the current directory", async () => {
        const script = `
            mkdir -p a/b b
            CDPATH=:a
            cd b
            basename $(dirname $PWD) | grep -v '^a$' >/dev/null && echo cwd
        `;

        await expectStdout(script, "cwd\n");
    });

    test("cd validates dot-dot components", async () => {
        const script = `
            touch f
            mkdir d

            cd f/.. 2>/dev/null
            echo $?

            cd nonexistent/.. 2>/dev/null
            echo $?

            cd d/..
            echo $?

            basename "$PWD" | grep -q . && echo back
        `;

        await expectStdout(script, "1\n1\n0\nback\n");
    });

    test("cd -e option", async () => {
        const script = `
            cd -e .
            echo $?
            cd -Pe .
            echo $?
            cd -Le .
            echo $?
        `;

        await expectStdout(script, "0\n0\n0\n");
    });

    test("grouped options", async () => {
        const script = `
            mkdir a
            cd -LP a && basename $PWD
        `;

        await expectStdout(script, "a\n");
    });

    test("-- and -", async () => {
        const script = `
            mkdir a
            cd -- a && basename $PWD
            cd - >/dev/null && test -d a && echo back
        `;

        await expectStdout(script, "a\nback\n");
    });

    test("invalid options", async () => {
        await expectStdout("cd -Z </dev/null 2>/dev/null; echo $?", "2\n");
    });
});
