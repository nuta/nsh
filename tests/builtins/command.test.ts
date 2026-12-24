import { describe, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

describe("command", () => {
    test("command skips functions", async () => {
        const script = `
            echo() { printf 'func\\n'; }
            echo
            command echo builtin
        `;

        await expectStdout(script, "func\nbuiltin\n");
    });

    test("command suppresses special builtin errors", async () => {
        const script = `
            command shift 5 2>/dev/null
            echo $?
            command set -o bad 2>/dev/null
            echo $?

            readonly r=1

            command eval 'r=2' 2>/dev/null
            echo $?
        `;

        await expectStdout(
            script,
            "2\n2\n2\n",
        );
    });

    test("command -v", async () => {
        await expectStdout("f() { :; }; alias a=b; command -v f cd a | sed 's/^/>/'; command -v sh >/dev/null && echo found", ">f\n>cd\n>alias a='b'\nfound\n");
    });

    test("command -p uses the default PATH", async () => {
        const script = `
            PATH=

            command -p sh -c 'echo "PATH=[$PATH]"'
            echo $?
            command -v -p sh >/dev/null && echo found
            command -p nosuch 2>/dev/null
            echo $?
        `;

        await expectStdout(script, "PATH=[]\n0\nfound\n127\n");
    });

    test("-v with aliases, functions, and keywords", async () => {
        await expectStdout("alias ll='ls -l'; f() { :; }; command -v ll f cd if", "alias ll='ls -l'\nf\ncd\nif\n");
    });

    test("grouped options", async () => {
        const script = `
            command -pv ls >/dev/null
            echo $?
        `;

        await expectStdout(script, "0\n");
    });

    test("invalid options", async () => {
        await expectStdout("command -Z </dev/null 2>/dev/null; echo $?", "2\n");
    });
});
