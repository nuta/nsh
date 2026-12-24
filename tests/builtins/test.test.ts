import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("test", () => {
    test("strings and integers", async () => {
        const script = `
            t() { "$@" && echo T || echo F; }

            t test -n x
            t test -z x
            t [ a = a ]
            t [ a != a ]
            t [ 1 -lt 2 ]
            t [ 10 -le 9 ]
            t [ ! 1 -eq 1 ]
            t [ -n x -a -z "" ]
            t [ -z x -o 1 -eq 1 ]
            t [ \\( a = b \\) ]
            t test
            t test ""
            t test x
        `;

        await expectStdout(script, "T\nF\nT\nF\nT\nF\nF\nT\nT\nF\nF\nF\nT\n");
    });

    test("-a and -o with operator-like operands", async () => {
        const script = `
            test -f -a -d
            echo $?
            test '' -o -z
            echo $?
            test '' -a x
            echo $?
        `;

        await expectStdout(script, "0\n0\n1\n");
    });

    test("files", async () => {
        const script = `
            mkdir d
            echo x > f
            : > empty
            ln -s f l
            t() { "$@" && echo T || echo F; }

            t [ -e f ]
            t [ -f d ]
            t [ -d d ]
            t [ -s f ]
            t [ -s empty ]
            t [ -L l ]
            t [ -e none ]
        `;

        await expectStdout(script, "T\nF\nT\nT\nF\nT\nF\n");
    });

    test("errors", async () => {
        const script = `
            [ 1 -eq x ] 2>/dev/null
            echo $?
            [ a 2>/dev/null
            echo $?
        `;

        await expectStdout(script, "2\n2\n");
    });
});
