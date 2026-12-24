import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("set", () => {
    test("set positional parameters", async () => {
        const script = `
            set -- a b c
            echo $# $2
            shift 2
            echo $1
        `;

        await expectStdout(script, "3 b\nc\n");
    });

    test("set + ends options without changing positional parameters", async () => {
        const script = `
            set + a b
            echo $# $1 $2
            set -- q r
            set +
            echo $# $1
        `;

        await expectStdout(script, "2 a b\n2 q\n");
    });

    test("set -o", async () => {
        const script = `
            set -o errexit
            set -o | grep errexit
            set +e
            set +o | grep errexit
        `;

        await expectStdout(script, "errexit         on\nset +o errexit\n");
    });

    test("grouped options", async () => {
        const script = `
            set -ox xtrace
            echo $-
        `;

        await expectStdout(script, "x\n");
    });

    test("-- and -", async () => {
        const script = `
            set -- -a b
            echo $1 $#
            set - c
            echo $1
        `;

        await expectStdout(script, "-a 2\nc\n");
    });

    test("- turns off -x", async () => {
        const script = `
            set -x
            set - a
            echo $- $1
        `;

        await expectStdout(script, "a\n");
    });
});
