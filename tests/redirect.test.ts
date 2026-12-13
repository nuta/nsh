import { describe, test } from "bun:test";

import { expectOutput, expectSameAsDash, run } from "./helpers/shell";

describe("redirections", () => {
    test("output and append", async () => {
        await expectOutput("echo a > f; echo b >> f; cat f", "a\nb\n");
    });

    test("input", async () => {
        await expectOutput("cat < f", "content\n", { files: { f: "content\n" } });
    });

    test("fd duplication", async () => {
        await expectOutput("{ echo out; echo err >&2; } 2>&1 | tr a-z A-Z", "OUT\nERR\n");
        await expectOutput("echo hidden 2>&1 >/dev/null", "");
        await expectOutput("exec 3>f; echo via3 >&3; exec 3>&-; cat f", "via3\n");
    });

    test("closing fds", async () => {
        await expectOutput("echo x >&- 2>/dev/null; echo $?", "1\n");
    });

    test("read-write", async () => {
        await expectOutput("echo abc > f; cat <> f", "abc\n");
    });

    test("noclobber", async () => {
        const result = await expectOutput("echo a > f; set -C; echo b > f; echo b >| f; cat f", "b\n");
        if (!result.stderr.includes("cannot overwrite")) {
            throw new Error(`unexpected stderr: ${result.stderr}`);
        }
    });

    test("restored after builtins", async () => {
        await expectOutput("echo a > f; echo b; cat f", "b\na\n");
    });

    test("without a command", async () => {
        await expectOutput("> f; ls", "f\n");
    });

    test("on compound commands", async () => {
        await expectOutput("for x in 1 2; do echo $x; done > f; while read l; do echo L$l; done < f", "L1\nL2\n");
    });

    test("error does not run the command", async () => {
        const result = await expectOutput("cat < missing; echo $?", "1\n");
        if (!result.stderr.includes("missing")) {
            throw new Error(`unexpected stderr: ${result.stderr}`);
        }
    });

    test("exec makes redirections permanent", async () => {
        await expectOutput("exec > f; echo hidden; exec >&2; cat f >&2", "");
    });
});

describe("here-documents", () => {
    test("expansions", async () => {
        await expectOutput("x=1\ncat <<EOF\nhello $x $(echo sub) \\$x\n'q' \"d\"\nEOF", "hello 1 sub $x\n'q' \"d\"\n");
    });

    test("quoted delimiter", async () => {
        await expectOutput("x=1\ncat <<'EOF'\nhello $x \\$x\nEOF", "hello $x \\$x\n");
        await expectOutput("cat <<\"E\"OF\n$x\nEOF", "$x\n");
    });

    test("strip tabs", async () => {
        await expectOutput("cat <<-EOF\n\t\thello\n\tEOF\necho after", "hello\nafter\n");
    });

    test("multiple here-documents", async () => {
        await expectOutput("cat <<A; cat <<B\na\nA\nb\nB", "a\nb\n");
    });

    test("in a pipeline and a loop", async () => {
        await expectOutput("cat <<EOF | tr a-z A-Z\nabc\nEOF\nwhile read l; do echo $l; done <<EOF\n1\n2\nEOF", "ABC\n1\n2\n");
    });

    test("large body", async () => {
        const line = "x".repeat(99) + "\n";
        const body = line.repeat(1000);
        await expectOutput(`cat <<EOF | wc -c | tr -d ' '\n${body}EOF`, "100000\n");
    });

    test("matches dash", async () => {
        await expectSameAsDash("f() {\ncat <<EOF\n$1\nEOF\n}\nf one; f two");
    });
});
