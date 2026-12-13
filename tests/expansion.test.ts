import { describe, test } from "bun:test";

import { expectOutput, expectSameAsDash } from "./helpers/shell";

describe("parameter expansion", () => {
    test("variables", async () => {
        await expectOutput("a=123; echo $a ${a} ${a}b ${undefined}x", "123 123 123b x\n");
    });

    test("defaults and alternatives", async () => {
        await expectOutput(
            "e=; s=set; echo ${u-a} ${e-b} ${e:-c} ${s:-d} ${u+e} ${s+f} ${e:+g}",
            "a c set f\n",
        );
    });

    test("assign default", async () => {
        await expectOutput("echo ${x:=hello}; echo $x", "hello\nhello\n");
    });

    test("error if unset", async () => {
        const result = await expectOutput("echo ${x?oops}; echo unreachable", "", { status: 2 });
        if (!result.stderr.includes("x: oops")) {
            throw new Error(`unexpected stderr: ${result.stderr}`);
        }
    });

    test("length and pattern removal", async () => {
        await expectOutput(
            "f=dir/a.tar.gz; echo ${#f} ${f%.*} ${f%%.*} ${f#*/} ${f##*.} ${f%\"\"}",
            "12 dir/a.tar dir/a a.tar.gz gz dir/a.tar.gz\n",
        );
    });

    test("quoted pattern characters are literal", async () => {
        await expectOutput("x='a*b'; echo ${x%\"*b\"} ${x%*b}", "a a*\n");
    });

    test("special parameters", async () => {
        await expectOutput("echo $# $1 $2 ${3}; false; echo $?", "2 a b\n1\n", { args: ["a", "b"] });
        await expectOutput("echo $0", "sh\n");
    });

    test("$@ and $*", async () => {
        const script = `
            printf '[%s]' "$@"; echo
            printf '[%s]' $@; echo
            printf '[%s]' "$*"; echo
            IFS=,; printf '[%s]' "$*"; echo
            set --; printf '[%s]' "$@"; echo
        `;
        await expectOutput(script, "[a b][c]\n[a][b][c]\n[a b c]\n[a b,c]\n[]\n", { args: ["a b", "c"] });
    });

    test("set -u", async () => {
        const result = await expectOutput("set -u; echo ${u-ok}; echo $u; echo unreachable", "ok\n", { status: 2 });
        if (!result.stderr.includes("u: parameter not set")) {
            throw new Error(`unexpected stderr: ${result.stderr}`);
        }
    });
});

describe("command substitution", () => {
    test("$(...) and backquotes", async () => {
        await expectOutput("echo $(echo a) `echo b` $(echo $(echo c))", "a b c\n");
    });

    test("trailing newlines are removed", async () => {
        await expectOutput("x=$(printf 'a\\n\\n\\n'); echo \"[$x]\"", "[a]\n");
    });

    test("case inside $(...)", async () => {
        await expectOutput("echo $(case x in x) echo matched;; esac)", "matched\n");
    });

    test("exit status of an assignment", async () => {
        await expectOutput("x=$(exit 3); echo $?", "3\n");
    });

    test("does not affect the shell", async () => {
        await expectOutput("x=1; y=$(x=2; echo $x); echo $x $y", "1 2\n");
    });
});

describe("arithmetic expansion", () => {
    test("operators", async () => {
        await expectOutput(
            "echo $((1 + 2 * 3)) $(( (1+2)*3 )) $((7 / 2)) $((7 % 3)) $((-2 + 5)) $((1 << 4)) $((0x10)) $((010))",
            "7 9 3 1 3 16 16 8\n",
        );
    });

    test("variables and assignments", async () => {
        await expectOutput("x=5; echo $((x * 2)) $(($x + 1)) $((x += 3)) $x $((y = 2)) $y", "10 6 8 8 2 2\n");
    });

    test("comparisons and logic", async () => {
        await expectOutput("echo $((3 > 2)) $((2 >= 3)) $((1 && 0)) $((0 || 2)) $((1 ? 10 : 20))", "1 0 0 1 10\n");
    });

    test("division by zero is an error", async () => {
        await expectOutput("echo $((1 / 0)); echo unreachable", "", { status: 2 });
    });
});

describe("field splitting", () => {
    test("default IFS", async () => {
        await expectOutput("x='  a   b  '; printf '[%s]' $x; echo", "[a][b]\n");
    });

    test("custom IFS", async () => {
        await expectOutput("IFS=:; x='a::b:'; printf '[%s]' $x; echo", "[a][][b]\n");
        await expectOutput("IFS=' :'; x=' a : b '; printf '[%s]' $x; echo", "[a][b]\n");
    });

    test("literal text is not split", async () => {
        await expectOutput("IFS=o; x=foo; echo foo $x", "foo f \n");
    });

    test("empty IFS", async () => {
        await expectOutput("IFS=; x='a b'; printf '[%s]' $x; echo", "[a b]\n");
    });
});

describe("tilde expansion", () => {
    test("home directory", async () => {
        await expectOutput("HOME=/home/me; echo ~ ~/x \"~\" x~ a=~", "/home/me /home/me/x ~ x~ a=~\n");
    });

    test("in assignments", async () => {
        await expectOutput("HOME=/home/me; x=~/bin; echo $x", "/home/me/bin\n");
    });
});

describe("pathname expansion", () => {
    const files = {
        "friends/songs/ross_can.mp3": "",
        "friends/songs/smelly_cat.mp3": "",
        "friends/the_one_with_the_lottery.txt": "",
        "monty_python/cheese.txt": "",
        "monty_python/parrot.txt": "",
        "monty_python/spam_egg.txt": "",
        ".hidden": "",
    };

    test("patterns", async () => {
        const script = `
            echo *
            echo */*
            echo */*/*.mp3
            echo monty_*/spam_*.txt
            echo fri?nds
            echo [fm]*/c*
            echo [!f]*
            echo */
            echo .h*
        `;
        await expectOutput(
            script,
            [
                "friends monty_python",
                "friends/songs friends/the_one_with_the_lottery.txt monty_python/cheese.txt monty_python/parrot.txt monty_python/spam_egg.txt",
                "friends/songs/ross_can.mp3 friends/songs/smelly_cat.mp3",
                "monty_python/spam_egg.txt",
                "friends",
                "monty_python/cheese.txt",
                "monty_python",
                "friends/ monty_python/",
                ".hidden",
                "",
            ].join("\n"),
            { files },
        );
    });

    test("no match keeps the pattern", async () => {
        await expectOutput("echo *.none 'f'*", "*.none friends\n", { files });
    });

    test("quoted patterns are literal", async () => {
        await expectOutput("echo '*' \"f*\" f\\*", "* f* f*\n", { files });
    });

    test("set -f disables globbing", async () => {
        await expectOutput("set -f; echo *", "*\n", { files });
    });
});

describe("matches dash", () => {
    test("various expansions", async () => {
        await expectSameAsDash(`
            v="a b  c"
            printf '<%s>' $v "$v" \${v} "\${v}x" \${v%% *} "\${#v}"; echo
            printf '<%s>' \${unset:-"a b"} \${unset:-a b} "\${unset:-a b}"; echo
            set -- 1 "2 3" ""
            printf '<%s>' "$@" x"$@"y $* "$*" "\${@}" \${#}; echo
            printf '<%s>' "$(echo "$(echo a b)")" $(printf 'x\\ny\\n'); echo
        `);
    });
});
