import { describe, expect, test } from "bun:test";

import { expectStdout, run } from "./helpers/shell";

describe("redirections", () => {
    test("output and append", async () => {
        const script = `
            echo a > f
            echo b >> f
            cat f
        `;

        await expectStdout(script, "a\nb\n");
    });

    test("input", async () => {
        await expectStdout("cat < f", "content\n", { files: { f: "content\n" } });
    });

    test("fd duplication", async () => {
        await expectStdout("{ echo out; echo err >&2; } 2>&1 | tr a-z A-Z", "OUT\nERR\n");
        await expectStdout("echo hidden 2>&1 >/dev/null", "");

        const script = `
            exec 3>f
            echo via3 >&3
            exec 3>&-
            cat f
        `;

        await expectStdout(script, "via3\n");
    });

    test("closing fds", async () => {
        const script = `
            echo x >&- 2>/dev/null
            echo $?
        `;

        await expectStdout(script, "1\n");
    });

    test("read-write", async () => {
        const script = `
            echo abc > f
            cat <> f
        `;

        await expectStdout(script, "abc\n");
    });

    test("noclobber", async () => {
        const script = `
            echo a > f

            set -C
            echo b > f
            echo b >| f
            cat f
        `;

        const result = await expectStdout(script, "b\n");
        if (!result.stderr.includes("cannot overwrite existing file")) {
            throw new Error(`unexpected stderr: ${result.stderr}`);
        }
    });

    test("noclobber with a dangling symlink and devices", async () => {
        const script = `
            set -C

            ln -s target link
            echo x > link
            echo $?

            ls

            echo y > /dev/null
            echo $?
        `;

        const result = await expectStdout(script, "1\nlink\n0\n");
        expect(result.stderr).toContain("link: cannot overwrite existing file");
    });

    test("restored after builtins", async () => {
        const script = `
            echo a > f
            echo b
            cat f
        `;

        await expectStdout(script, "b\na\n");
    });

    test("without a command", async () => {
        const script = `
            > f
            ls
        `;

        await expectStdout(script, "f\n");
    });

    test("on compound commands", async () => {
        const script = `
            for x in 1 2; do echo $x; done > f
            while read l; do echo L$l; done < f
        `;

        await expectStdout(script, "L1\nL2\n");
    });

    test("error does not run the command", async () => {
        const script = `
            cat < missing
            echo $?
        `;

        const result = await expectStdout(script, "1\n");
        if (!result.stderr.includes("missing")) {
            throw new Error(`unexpected stderr: ${result.stderr}`);
        }
    });

    test("exec makes redirections permanent", async () => {
        const script = `
            exec > f
            echo hidden
            exec >&2
            cat f >&2
        `;

        await expectStdout(script, "");
    });
});

describe("here-documents", () => {
    test("expansions", async () => {
        await expectStdout("x=1\ncat <<EOF\nhello $x $(echo sub) \\$x\n'q' \"d\"\nEOF", "hello 1 sub $x\n'q' \"d\"\n");
    });

    test("quoted delimiter", async () => {
        await expectStdout("x=1\ncat <<'EOF'\nhello $x \\$x\nEOF", "hello $x \\$x\n");
        await expectStdout("cat <<\"E\"OF\n$x\nEOF", "$x\n");
    });

    test("strip tabs", async () => {
        await expectStdout("cat <<-EOF\n\t\thello\n\tEOF\necho after", "hello\nafter\n");
    });

    test("line continuation in delimiter search", async () => {
        await expectStdout("cat <<EOF\nhi\nEO\\\nF\necho after", "hi\nafter\n");
        await expectStdout("cat <<EOF\na\\\nb\nEOF\ncat <<'EOF'\na\\\nb\nEOF", "ab\na\\\nb\n");
    });

    test("delimiters undergo quote removal without expansion", async () => {
        const script = [
            "x=EOF",
            "HOME=home",
            "cat <<${x}",
            "$HOME",
            "${x}",
            'cat <<$(echo "EOF")',
            "body2",
            "$(echo EOF)",
            "cat <<$((1 + 1))",
            "body3",
            "$((1 + 1))",
        ].join("\n");

        await expectStdout(script, "home\nbody2\nbody3\n");
    });

    test("multiple here-documents", async () => {
        await expectStdout("cat <<A; cat <<B\na\nA\nb\nB", "a\nb\n");
    });

    test("in a pipeline and a loop", async () => {
        await expectStdout("cat <<EOF | tr a-z A-Z\nabc\nEOF\nwhile read l; do echo $l; done <<EOF\n1\n2\nEOF", "ABC\n1\n2\n");
    });

    test("large body", async () => {
        const line = "x".repeat(99) + "\n";
        const body = line.repeat(1000);

        await expectStdout(`cat <<EOF | wc -c | tr -d ' '\n${body}EOF`, "100000\n");
    });

    test("here-document in a function", async () => {
        await expectStdout("f() {\ncat <<EOF\n$1\nEOF\n}\nf one; f two", "one\ntwo\n");
    });

    test("a redirection to a closed descriptor is undone", async () => {
        const script = `
            echo a 3> f
            { echo leak >&3; } 2>/dev/null || echo closed
            : 3<<EOF
body
EOF
            { cat <&3; } 2>/dev/null || echo closed
        `;

        await expectStdout(script, "a\nclosed\nclosed\n");
    });

    test("command exec makes redirections permanent", async () => {
        const script = `
            command exec 3> f
            echo a >&3
            command -p exec -- 3>> f
            echo b >&3
            command -v exec > g
            echo stdout
            cat f
        `;

        await expectStdout(script, "stdout\na\nb\n");
    });

    test("scripts can use the descriptors where originals are saved", async () => {
        const script = `
            { exec 10>&1; echo in >&10; } > f
            echo out
            echo more >&10
            cat f
            exec 10>&-

            # A saved original is not visible.
            { echo leak >&10; } 2> /dev/null > g || echo closed

            # Nested, using several of them.
            { { echo a 10> h 11>&1 >&10; echo b; } > i 11> /dev/null; echo c; } 10> /dev/null
            cat h i
        `;

        await expectStdout(script, "out\nin\nmore\nclosed\nc\na\nb\n");
    });
});

describe("here-strings", () => {
    test("the expanded word and a newline", async () => {
        const script = `
            x="a  b"
            cat <<< $x
            cat <<<"$x"
            read a b <<< "1 2"; echo "$a|$b"
            cat <<< '' | wc -c | tr -d ' '
            cat 3<<<three <&3
            f() { cat <<< "$1"; }; f "*"
        `;

        await expectStdout(script, "a  b\na  b\n1|2\n1\nthree\n*\n");
    });
});
