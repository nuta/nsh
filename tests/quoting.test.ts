import { describe, test } from "bun:test";

import { expectOutput, expectSameAsDash } from "./helpers/shell";

describe("quoting", () => {
    test("single quotes", async () => {
        await expectOutput("printf '%s\\n' 'a  $x \"b\" \\n'", "a  $x \"b\" \\n\n");
    });

    test("double quotes", async () => {
        await expectOutput('x=1; printf "%s\\n" "a  $x \'b\' \\$x \\\\ \\a"', "a  1 'b' $x \\ \\a\n");
    });

    test("backslash", async () => {
        await expectOutput("printf '%s\\n' \\$x \\'a\\' \\\\", "$x\n'a'\n\\\n");
    });

    test("dollar single quotes", async () => {
        await expectOutput("printf '%s\\n' $'a\\tb' $'\\x41\\101' $'it\\'s'", "a\tb\nAA\nit's\n");
    });

    test("line continuation", async () => {
        await expectOutput("ec\\\nho a\\\nb", "ab\n");
    });

    test("comments", async () => {
        await expectOutput("echo a # comment\necho b#not-a-comment", "a\nb#not-a-comment\n");
    });

    test("empty strings are kept", async () => {
        await expectOutput("set -- '' \"\" x; echo $#", "3\n");
    });

    test("matches dash", async () => {
        await expectSameAsDash(`printf '[%s]\\n' "a"'b'c "" '' "$(echo "nested \\"q\\"")"`);
        await expectSameAsDash("printf '[%s]\\n' \"`echo 'a b'`\" `echo c d`");
    });
});
