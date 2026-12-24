import { describe, expect, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("getopts", () => {
    test("parses options", async () => {
        const script = `
            while getopts ab:c opt; do
                case $opt in
                    a) echo a ;;
                    b) echo "b=$OPTARG" ;;
                    c) echo c ;;
                    ?) echo error ;;
                esac
            done

            shift $((OPTIND - 1))
            echo "rest: $*"
        `;

        await expectStdout(script, "a\nb=x\nc\nb=y\nrest: file\n", { args: ["-ab", "x", "-cby", "file"] });
    });

    test("unknown options", async () => {
        const script = `
            getopts :a opt
            echo "$opt $OPTARG"
        `;

        await expectStdout(script, "? z\n", { args: ["-z"] });
    });

    test("invalid variable name", async () => {
        const script = `
            getopts a 1opt -a
            echo $?
        `;

        const result = await expectStdout(script, "2\n");
        expect(result.stderr).toContain("1opt: invalid variable name");
    });

    test("resetting OPTIND in grouped options", async () => {
        const script = `
            set -- -ab
            getopts ab o
            echo $o $OPTIND

            OPTIND=1
            getopts ab o
            echo $o

            OPTIND=1
            while getopts ab o; do echo $o; done
        `;

        await expectStdout(script, "a 2\na\na\nb\n");
    });

    test("errors setting its variables return >1", async () => {
        const script = `
            readonly o
            set -- -a
            getopts a o 2>/dev/null
            echo $?
        `;

        await expectStdout(script, "2\n");

        const script2 = `
            set -- -a
            readonly OPTIND
            getopts a o 2>/dev/null
            echo $?
        `;

        await expectStdout(script2, "2\n");

        const script3 = `
            set -- -a
            readonly OPTARG
            getopts a o 2>/dev/null
            echo $?
        `;

        await expectStdout(script3, "2\n");
    });

    test("getopts with arguments changed in grouped options", async () => {
        const script = `
            f() { getopts ab o; echo "$? $o $OPTIND"; }
            f -ab; f -b
            OPTIND=1; f -ab; f x
            OPTIND=1; f -ab; f
        `;

        await expectStdout(script, "0 a 2\n0 b 2\n0 a 2\n1 ? 1\n0 a 2\n1 ? 1\n");
    });
});
