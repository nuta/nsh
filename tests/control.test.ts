import { describe, expect, test } from "bun:test";

import { NSH_BIN, expectStdout } from "./helpers/shell";

describe("lists", () => {
    test("and-or", async () => {
        const script = `
            true && echo a
            false && echo b
            false || echo c
            true || echo d
        `;

        await expectStdout(script, "a\nc\n");
        await expectStdout("false && echo a || echo b", "b\n");
    });

    test("negation", async () => {
        const script = `
            ! false
            echo $?
            ! true
            echo $?
        `;

        await expectStdout(script, "0\n1\n");
    });

    test("brace group and subshell", async () => {
        const script = `
            x=1

            { x=2; }
            echo $x
            (x=3; echo $x)
            echo $x
        `;

        await expectStdout(script, "2\n3\n2\n");
    });

    test("exit in a subshell", async () => {
        const script = `
            (exit 3)
            echo $?
        `;

        await expectStdout(script, "3\n");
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

        await expectStdout(script, "one\ntwo\nother\n");
    });

    test("status without else", async () => {
        const script = `
            if false; then :; fi
            echo $?
        `;

        await expectStdout(script, "0\n");
    });
});

describe("loops", () => {
    test("while and until", async () => {
        const script = `
            i=0
            while [ $i -lt 3 ]; do echo $i; i=$((i+1)); done
        `;

        await expectStdout(script, "0\n1\n2\n");

        const script2 = `
            i=0
            until [ $i -ge 2 ]; do echo $i; i=$((i+1)); done
        `;

        await expectStdout(script2, "0\n1\n");
    });

    test("for", async () => {
        await expectStdout('for x in 1 "2 3"; do echo $x; done', "1\n2 3\n");
        await expectStdout("for x; do echo $x; done", "a\nb\n", { args: ["a", "b"] });

        const script = `
            for x in; do echo $x; done
            echo end
        `;

        await expectStdout(script, "end\n");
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

        await expectStdout(script, "1a\n1c\n");
    });

    test("shift in a loop", async () => {
        await expectStdout('while [ "$1" != "" ]; do echo $1; shift; done', "a\nb\n", { args: ["a", "b"] });
    });

    test("return and exit inside a loop keep their status", async () => {
        const script = `
            f() { while true; do return 3; done; }
            f
            echo $?
        `;

        await expectStdout(script, "3\n");
        await expectStdout("while true; do exit 5; done", "", { status: 5 });
    });

    test("break outside a loop does nothing", async () => {
        const script = `
            break
            echo $?
            continue
            echo ok
        `;

        await expectStdout(script, "0\nok\n");
    });

    test("continue in a condition", async () => {
        const script = `
            i=0
            while i=$((i+1)); [ $i -lt 4 ] || break; [ $i = 2 ] && continue; do echo $i; done
        `;

        await expectStdout(script, "");
    });
});

describe("Ctrl-C in an interactive shell", () => {
    /// Runs `nsh -i -c script` and returns its stdout.
    async function runInteractive(script: string): Promise<string> {
        const proc = Bun.spawn([NSH_BIN, "-i", "-c", script], {
            stdin: "ignore",
            stdout: "pipe",
            stderr: "pipe",
            // Don't let it take the terminal running the tests.
            detached: true,
        });

        const [stdout] = await Promise.all([new Response(proc.stdout).text(), proc.exited]);
        return stdout;
    }

    test("stops a loop of builtins", async () => {
        const script = `(sleep 0.3; kill -INT $$) & while :; do :; done; echo unreachable
            echo next $?`;

        expect(await runInteractive(script)).toBe("next 130\n");
    });

    test("stops a loop of external commands", async () => {
        const script = `(sleep 0.3; kill -INT $$) & while :; do sleep 0.05; done
            echo next`;

        expect(await runInteractive(script)).toBe("next\n");
    });

    test("stops a function and wait", async () => {
        const script = `f() { (sleep 0.3; kill -INT $$) & sleep 5 >/dev/null 2>&1 & wait; echo unreachable; }; f
            echo next`;

        expect(await runInteractive(script)).toBe("next\n");
    });

    test("a trap on INT still runs instead", async () => {
        const script = `trap 'echo trapped; i=1' INT
            i=0; (sleep 0.3; kill -INT $$) & while [ $i = 0 ]; do :; done; echo done`;

        expect(await runInteractive(script)).toBe("trapped\ndone\n");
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

        await expectStdout(script, "1\n2\n3\n4\n5\n");
    });

    test("optional parenthesis and empty body", async () => {
        const script = `
            case x in (x) ;; esac
            echo $?
            case y in (x) echo no; esac
        `;

        await expectStdout(script, "0\n");
    });
});

describe("functions", () => {
    test("the function keyword", async () => {
        const script = `
            function f { echo "f $1"; }
            function g() { echo g; }
            function h
            {
                echo h
            }
            f a; g; h
            echo function
            type function
        `;

        await expectStdout(script, "f a\ng\nh\nfunction\nfunction is a shell keyword\n");
    });

    test("arguments and return", async () => {
        const script = `
            f() { echo "$# $1"; return 3; }
            f a "b c"
            echo $?
            echo $#
        `;

        await expectStdout(script, "2 a\n3\n0\n");
    });

    test("variables are global", async () => {
        const script = `
            f() { v=2; }
            v=1
            f
            echo $v
        `;

        await expectStdout(script, "2\n");
    });

    test("local", async () => {
        const script = `
            f() { local v=2; echo $v; }
            v=1
            f
            echo $v
        `;

        await expectStdout(script, "2\n1\n");
    });

    test("recursion", async () => {
        const script = `
            fib() {
                if [ $1 -lt 2 ]; then echo $1; return; fi
                echo $(( $(fib $(($1 - 1))) + $(fib $(($1 - 2))) ))
            }
            fib 10
        `;

        await expectStdout(script, "55\n");
    });

    test("redirections on the definition", async () => {
        const script = `
            f() { echo hidden; } >/dev/null
            f
            echo shown
        `;

        await expectStdout(script, "shown\n");
    });

    test("assignments before a call are temporary", async () => {
        const script = `
            f() { echo $v; }
            v=1
            v=2 f
            echo $v
        `;

        await expectStdout(script, "2\n1\n");
    });
});

describe("combined control flow", () => {
    test("control flow", async () => {
        const script = `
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

            f() { for x in 1 2 3; do [ $x = 2 ] && return 7; done; }

            f
            echo $?
        `;

        await expectStdout(script, "3\n4\na\nfailed a\nb\nfailed b\n7\n");
    });

    test("$? at the start of case, for, eval, and .", async () => {
        const script = `
            echo 'echo dot $?' > f

            false
            case x in x) echo case $?;; esac
            echo $?

            false
            case x in x) ;; esac
            echo $?

            false
            case x in y) ;; esac
            echo $?

            false
            for i in 1; do echo for $?; done
            echo $?

            false
            for i in; do :; done
            echo $?

            false
            eval 'echo eval $?'
            false
            eval ''
            echo $?

            false
            . ./f
            : > f
            false
            . ./f
            echo $?
        `;

        await expectStdout(script, "case 1\n0\n0\n0\nfor 1\n0\n0\neval 1\n0\ndot 1\n0\n");
    });

    test("case fallthrough with ;&", async () => {
        const script = `
            case a in
                a) echo 1 ;&
                b) echo 2 ;;
                c) echo 3 ;;
            esac
            case a in a) ;& b) ;& c) echo c;; d) echo d;; esac
            case a in a) false;& b) ;; esac; echo $?
            case a in a) echo last ;& esac
            for i in 1 2; do case $i in 1) continue ;& *) echo $i;; esac; done
        `;

        await expectStdout(script, "1\n2\nc\n1\nlast\n2\n");
    });
});
