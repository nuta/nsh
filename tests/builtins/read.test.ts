import { describe, expect, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("read", () => {
    test("-n reads up to a number of characters", async () => {
        const script = `
            read -n 3 a; echo "[$a] $?"
            read b; echo "[$b]"
            read -n 2 c; echo "[$c]"
            read -n 5 d; echo "[$d] $?"
            read -n 5 e; echo "[$e] $?"
            read -n 0 f; echo "[$f] $?"
        `;

        const expected = "[abc] 0\n[def]\n[hé]\n[llo] 0\n[x] 0\n[] 0\n";
        await expectStdout(script, expected, { stdin: "abcdef\nhéllo\nx\n" });
    });

    test("-t times out with partial input", async () => {
        const script = `
            (printf part; sleep 1) | { read -t 0.2 a; echo "$? [$a]"; }
        `;

        await expectStdout(script, "142 [part]\n");
    });

    test("-t 0 checks for input without reading it", async () => {
        // A regular file always has input available.
        const script = `
            echo line > f
            { read -t 0 a; echo "$? [$a]"; read b; echo "[$b]"; } < f
        `;

        await expectStdout(script, "0 []\n[line]\n");
    });

    test("-p and -s do nothing without a terminal", async () => {
        const script = `
            read -s -p prompt a
            echo "[$a]"
        `;

        const result = await expectStdout(script, "[x]\n", { stdin: "x\n" });
        expect(result.stderr).toBe("");
    });

    test("invalid option arguments", async () => {
        const script = `
            read -n x a; echo $?
            read -t -1 a; echo $?
            read -t abc a; echo $?
            read -p; echo $?
        `;

        await expectStdout(script, "2\n2\n2\n2\n");
    });

    test("splits into variables", async () => {
        const script = `
            read a b
            echo "[$a][$b]"
        `;

        await expectStdout(script, "[one][two  three]\n", { stdin: "  one two  three  \n" });
    });

    test("backslashes", async () => {
        const script = `
            read a
            read -r b
            echo "$a|$b"
        `;

        await expectStdout(script, "x y\\z|x\\ y\\z\n", { stdin: "x\\ y\\\\z\nx\\ y\\z\n" });
    });

    test("IFS", async () => {
        const script = `
            IFS=: read a b c
            echo "$a|$b|$c"
        `;

        await expectStdout(script, "1||3:4\n", { stdin: "1::3:4\n" });
    });

    test("invalid variable name", async () => {
        const script = `
            read 1bad
            echo $?
        `;

        const result = await expectStdout(script, "2\n", { stdin: "x\n" });
        expect(result.stderr).toContain("1bad: invalid variable name");
    });

    test("requires a variable name", async () => {
        await expectStdout("echo hi | { read; echo $?; }", "2\n");

        const script = `
            read
            echo $?
        `;

        await expectStdout(script, "2\n");
    });

    test("multibyte IFS characters", async () => {
        const script = `
            IFS=é read a b
            printf '[%s]' "$a" "$b"
            echo
        `;

        await expectStdout(script, "[x][yéz]\n", { stdin: "xéyéz\n" });
    });

    test("trailing delimiter of the last field", async () => {
        const script = `
            printf 'a,b,\\n' | { IFS=, read x y; echo "[$y]"; }
            printf ' a , b ,\\n' | { IFS=' ,' read x y; echo "[$y]"; }
            printf 'a,b,c,\\n' | { IFS=, read x y; echo "[$y]"; }
            printf 'a,b,,\\n' | { IFS=, read x y; echo "[$y]"; }
        `;

        await expectStdout(script, "[b]\n[b]\n[b,c,]\n[b,,]\n");
    });

    test("end of file", async () => {
        const script = `
            read a
            echo $? $a
            read b
            echo $?
        `;

        await expectStdout(script, "1 partial\n1\n", { stdin: "partial" });
    });

    test("-d uses a custom delimiter", async () => {
        const script = `
            read -d : x; echo $? "[$x]"
            read -d: y; echo $? "[$y]"
            read -rd ';' z; printf '%s [%s]\n' "$?" "$z"
            read -d : eof; echo $? "[$eof]"
        `;

        await expectStdout(script, "0 [a b]\n0 [c]\n0 [d\\e]\n1 [rest]\n", { stdin: "a b:c:d\\e;rest" });
    });

    test("-d with an empty delimiter reads until NUL", async () => {
        const script = `
            read -d '' a
            echo $? "[$a]"
            read -d '' b
            echo $? "[$b]"
        `;

        await expectStdout(script, "0 [one]\n0 [two]\n", { stdin: "one\0two\0" });
    });

    test("-d delimiter and backslash handling", async () => {
        const script = `
            read -d : a
            echo "[$a]"
            read -d : b
            echo "[$b]"
        `;

        await expectStdout(script, "[x:y]\n[zw]\n", { stdin: "x\\:y:z\\\nw:" });
    });

    test("-d requires an argument", async () => {
        const script = `
            read -d 2>/dev/null
            echo $?
        `;

        await expectStdout(script, "2\n");
    });

    test("--", async () => {
        const script = `
            echo x | read -- v
            echo \${v-unset}
        `;

        await expectStdout(script, "unset\n");
    });

    test("invalid options", async () => {
        await expectStdout("read -Z </dev/null 2>/dev/null; echo $?", "2\n");
    });
});
