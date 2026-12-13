import { describe, test } from "bun:test";

import { expectOutput, run } from "./helpers/shell";

describe("pipelines", () => {
    test("connects commands", async () => {
        await expectOutput("echo hello | tr a-z A-Z | rev", "OLLEH\n");
    });

    test("exit status is the last command's", async () => {
        await expectOutput("false | true; echo $?; true | false; echo $?", "0\n1\n");
    });

    test("each command runs in a subshell", async () => {
        await expectOutput("x=1; echo | x=2; echo $x", "1\n");
    });

    test("builtins and functions in a pipeline", async () => {
        await expectOutput("f() { echo from f; }; f | cat; echo a b | while read x y; do echo $y $x; done", "from f\nb a\n");
    });

    test("environment of commands", async () => {
        await expectOutput("V=abc env | grep '^V='; echo ${V-unset}", "V=abc\nunset\n");
        await expectOutput("export E=1; sh -c 'echo $E'; F=2; sh -c 'echo ${F-unset}'", "1\nunset\n");
    });

    test("command not found", async () => {
        const result = await run("no_such_command_xyz; echo $?");
        if (result.stdout !== "127\n" || !result.stderr.includes("no_such_command_xyz: not found")) {
            throw new Error(`unexpected: ${JSON.stringify(result)}`);
        }
    });

    test("script without shebang", async () => {
        await expectOutput("chmod +x s; ./s a", "script a\n", { files: { s: "echo script $1\n" } });
    });
});

describe("background jobs", () => {
    test("$! and wait", async () => {
        await expectOutput("(sleep 0.1; exit 5) & pid=$!; wait $pid; echo $?", "5\n");
    });

    test("wait for all", async () => {
        await expectOutput("(sleep 0.1; echo a) & (echo b) & wait; echo done", "b\na\ndone\n");
    });

    test("stdin is /dev/null", async () => {
        await expectOutput("cat & wait", "", { stdin: "should not be read\n" });
    });
});

describe("reading the script from stdin", () => {
    test("commands can read the rest of the input", async () => {
        await expectOutput("read line\nthis is data\necho \"got: $line\"\n", "got: this is data\n", {
            viaStdin: true,
        });
    });
});
