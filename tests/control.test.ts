import { describe, test } from "bun:test";

import { expectOutput, expectSameAsDash } from "./helpers/shell";

describe("lists", () => {
    test("and-or", async () => {
        await expectOutput("true && echo a; false && echo b; false || echo c; true || echo d", "a\nc\n");
        await expectOutput("false && echo a || echo b", "b\n");
    });

    test("negation", async () => {
        await expectOutput("! false; echo $?; ! true; echo $?", "0\n1\n");
    });

    test("brace group and subshell", async () => {
        await expectOutput("x=1; { x=2; }; echo $x; (x=3; echo $x); echo $x", "2\n3\n2\n");
    });

    test("exit in a subshell", async () => {
        await expectOutput("(exit 3); echo $?", "3\n");
    });
});

describe("if", () => {
    test("branches", async () => {
        const script = `
            for x in 1 2 3; do
                if [ $x = 1 ]; then echo one
                elif [ $x = 2 ]; then echo two
                else echo other; fi
            done
        `;
        await expectOutput(script, "one\ntwo\nother\n");
    });

    test("status without else", async () => {
        await expectOutput("if false; then :; fi; echo $?", "0\n");
    });
});

describe("loops", () => {
    test("while and until", async () => {
        await expectOutput("i=0; while [ $i -lt 3 ]; do echo $i; i=$((i+1)); done", "0\n1\n2\n");
        await expectOutput("i=0; until [ $i -ge 2 ]; do echo $i; i=$((i+1)); done", "0\n1\n");
    });

    test("for", async () => {
        await expectOutput('for x in 1 "2 3"; do echo $x; done', "1\n2 3\n");
        await expectOutput("for x; do echo $x; done", "a\nb\n", { args: ["a", "b"] });
        await expectOutput("for x in; do echo $x; done; echo end", "end\n");
    });

    test("break and continue", async () => {
        const script = `
            for i in 1 2 3; do
                for j in a b c; do
                    [ $j = b ] && continue
                    [ $i = 2 ] && continue 2
                    [ $i = 3 ] && break 2
                    echo $i$j
                done
            done
        `;
        await expectOutput(script, "1a\n1c\n");
    });

    test("shift in a loop", async () => {
        await expectOutput('while [ "$1" != "" ]; do echo $1; shift; done', "a\nb\n", { args: ["a", "b"] });
    });

    test("return and exit inside a loop keep their status", async () => {
        await expectOutput("f() { while true; do return 3; done; }; f; echo $?", "3\n");
        await expectOutput("while true; do exit 5; done", "", { status: 5 });
    });

    test("break outside a loop does nothing", async () => {
        await expectSameAsDash("break; echo $?; continue; echo ok");
    });

    test("continue in a condition", async () => {
        await expectSameAsDash("i=0; while i=$((i+1)); [ $i -lt 4 ] || break; [ $i = 2 ] && continue; do echo $i; done");
    });
});

describe("case", () => {
    test("patterns", async () => {
        const script = `
            for x in abc 567 xxABCyy aaa 'a*de'; do
                case $x in
                    abc) echo 1 ;;
                    123 | 567) echo 2 ;;
                    xx*yy) echo 3 ;;
                    "a*d"*) echo 5 ;;
                    [a-c]??) echo 4 ;;
                esac
            done
        `;
        await expectOutput(script, "1\n2\n3\n4\n5\n");
    });

    test("optional parenthesis and empty body", async () => {
        await expectOutput("case x in (x) ;; esac; echo $?; case y in (x) echo no; esac", "0\n");
    });
});

describe("functions", () => {
    test("arguments and return", async () => {
        await expectOutput('f() { echo "$# $1"; return 3; }; f a "b c"; echo $?; echo $#', "2 a\n3\n0\n");
    });

    test("variables are global", async () => {
        await expectOutput("f() { v=2; }; v=1; f; echo $v", "2\n");
    });

    test("local", async () => {
        await expectOutput("f() { local v=2; echo $v; }; v=1; f; echo $v", "2\n1\n");
    });

    test("recursion", async () => {
        const script = `
            fib() {
                if [ $1 -lt 2 ]; then echo $1; return; fi
                echo $(( $(fib $(($1 - 1))) + $(fib $(($1 - 2))) ))
            }
            fib 10
        `;
        await expectOutput(script, "55\n");
    });

    test("redirections on the definition", async () => {
        await expectOutput("f() { echo hidden; } >/dev/null; f; echo shown", "shown\n");
    });

    test("assignments before a call are temporary", async () => {
        await expectOutput("f() { echo $v; }; v=1; v=2 f; echo $v", "2\n1\n");
    });
});

describe("matches dash", () => {
    test("control flow", async () => {
        await expectSameAsDash(`
            i=0
            while :; do
                i=$((i + 1))
                case $i in
                    1|2) continue ;;
                    5) break ;;
                esac
                echo $i
            done
            for x in a b; do (echo $x; exit 1) || echo failed $x; done
            f() { for x in 1 2 3; do [ $x = 2 ] && return 7; done; }; f; echo $?
        `);
    });
});
