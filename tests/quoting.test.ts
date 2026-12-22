import { describe, test } from "bun:test";

import { expectStdout } from "./helpers/shell";

describe("quoting", () => {
    test("single quotes", async () => {
        await expectStdout("printf '%s\\n' 'a  $x \"b\" \\n'", "a  $x \"b\" \\n\n");
    });

    test("double quotes", async () => {
        const script = `
            x=1
            printf "%s\\n" "a  $x 'b' \\$x \\\\ \\a"
        `;

        await expectStdout(script, "a  1 'b' $x \\ \\a\n");
    });

    test("backslash", async () => {
        await expectStdout("printf '%s\\n' \\$x \\'a\\' \\\\", "$x\n'a'\n\\\n");
    });

    test("dollar single quotes", async () => {
        await expectStdout("printf '%s\\n' $'a\\tb' $'\\x41\\101' $'it\\'s'", "a\tb\nAA\nit's\n");
        await expectStdout(
            "printf '%s%s%s%s%s' $'\\c\\\\' $'\\c@' $'\\cA' $'\\c?' $'\\c[' | od -An -tu1 | xargs echo",
            "28 0 1 127 27\n",
        );
    });

    test("line continuation", async () => {
        await expectStdout("ec\\\nho a\\\nb", "ab\n");
    });

    test("comments", async () => {
        const script = `
            echo a # comment
            echo b#not-a-comment
        `;

        await expectStdout(script, "a\nb#not-a-comment\n");
    });

    test("empty strings are kept", async () => {
        const script = `
            set -- '' "" x
            echo $#
        `;

        await expectStdout(script, "3\n");
    });

    test("nested and adjacent quotes", async () => {
        await expectStdout(
            `printf '[%s]\\n' "a"'b'c "" '' "$(echo "nested \\"q\\"")"`,
            "[abc]\n[]\n[]\n[nested \"q\"]\n",
        );
        await expectStdout("printf '[%s]\\n' \"`echo 'a b'`\" `echo c d`", "[a b]\n[c]\n[d]\n");
    });
});
