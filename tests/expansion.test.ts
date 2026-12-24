import { describe, expect, test } from "bun:test";

import { expectStdout, run } from "./helpers/shell";

describe("parameter expansion", () => {
    test("variables", async () => {
        const script = `
            a=123
            echo $a \${a} \${a}b \${undefined}x
        `;

        await expectStdout(script, "123 123 123b x\n");
    });

    test("defaults and alternatives", async () => {
        const script = `
            e=
            s=set
            echo \${u-a} \${e-b} \${e:-c} \${s:-d} \${u+e} \${s+f} \${e:+g}
        `;

        await expectStdout(
            script,
            "a c set f\n",
        );
    });

    test("assign default", async () => {
        const script = `
            echo \${x:=hello}
            echo $x
        `;

        await expectStdout(script, "hello\nhello\n");
    });

    test("error if unset", async () => {
        const script = `
            echo \${x?oops}
            echo unreachable
        `;

        const result = await expectStdout(script, "", { status: 2 });
        if (!result.stderr.includes("x: oops")) {
            throw new Error(`unexpected stderr: ${result.stderr}`);
        }
    });

    test("length and pattern removal", async () => {
        const script = `
            f=dir/a.tar.gz
            echo \${#f} \${f%.*} \${f%%.*} \${f#*/} \${f##*.} \${f%""}
        `;

        await expectStdout(
            script,
            "12 dir/a.tar dir/a a.tar.gz gz dir/a.tar.gz\n",
        );
    });

    test("pattern removal on multibyte characters", async () => {
        const script = `
            x=μabcμ
            printf '[%s]' "\${x#?abc?}" "\${x%?abc?}" "\${x#?}" "\${x%?}"
            echo
        `;

        await expectStdout(
            script,
            "[][][abcμ][μabc]\n",
        );
    });

    test("quoted pattern characters are literal", async () => {
        const script = `
            x='a*b'
            echo \${x%"*b"} \${x%*b}
        `;

        await expectStdout(script, "a a*\n");
    });

    test("single quotes in a pattern inside double quotes", async () => {
        const script = `
            x='a b'
            echo "\${x#'a '}" "\${x%'b'}x" "\${y:-'q'}"
        `;

        await expectStdout(script, "b a x 'q'\n");
    });

    test("substrings", async () => {
        const script = `
            x=héllo i=1
            echo "[\${x:1}] [\${x:1:2}] [\${x: -2}] [\${x:(-3):2}] [\${x:1:-1}]"
            echo "[\${x:9}] [\${x:0:100}] [\${x: -9}] [\${x:i+1:i}] [\${unset:1}]"
            set -- a b c d
            echo "\${@:2}" "|" "\${@:1:2}" "|" "\${@: -1}" "|" "\${*:2:2}"
            for a in "\${@:2:2}"; do echo "<$a>"; done
            echo "\${x:3:-3}"
            echo unreachable
        `;

        const expected = "[éllo] [él] [lo] [ll] [éll]\n[] [héllo] [] [l] []\nb c d | a b | d | b c\n<b>\n<c>\n";
        const result = await expectStdout(script, expected, { status: 2 });
        expect(result.stderr).toContain("substring expression < 0");
    });

    test("pattern replacement", async () => {
        const script = `
            x=héllo.hé
            echo "\${x/é/E} \${x//é/E} \${x/#hé/X} \${x/%hé/X} \${x/z/q} \${x/?/_}"
            echo "\${x/l*/} \${x//l} \${x//[le]/-} [\${x//}] \${x/#/<} \${x/%/>}"
            p="*.h"
            echo "\${x/$p/P} \${x/"$p"/P}"
            y="a b" w=a/b z=aaa
            echo "\${y/ /_} \${y/a/$y} \${w//\\//:} \${z//a/aa} [\${unset/a/b}]"
            set -- foo bar
            echo "\${@/o/0}" "\${*//o/0}"
        `;

        const expected = [
            "hEllo.hé hEllo.hE Xllo.hé héllo.X héllo.hé _éllo.hé",
            "hé héo.hé hé--o.hé [héllo.hé] <héllo.hé héllo.hé>",
            "Pé héllo.hé",
            "a_b a b b a:b aaaaaa []",
            "f0o bar f00 bar",
            "",
        ].join("\n");
        await expectStdout(script, expected);
    });

    test("special parameters", async () => {
        const script = `
            echo $# $1 $2 \${3}
            false
            echo $?
        `;

        await expectStdout(script, "2 a b\n1\n", { args: ["a", "b"] });
        await expectStdout("echo $0", "sh\n");
    });

    test("$@ and $*", async () => {
        const script = `
            printf '[%s]' "$@"
            echo

            printf '[%s]' $@
            echo

            printf '[%s]' "$*"
            echo

            IFS=,
            printf '[%s]' "$*"
            echo

            set --
            printf '[%s]' "$@"
            echo
        `;

        await expectStdout(script, "[a b][c]\n[a][b][c]\n[a b c]\n[a b,c]\n[]\n", { args: ["a b", "c"] });
    });

    test("default error messages", async () => {
        const unset = await expectStdout("echo ${x?}", "", { status: 2 });
        expect(unset.stderr).toContain("x: variable is not set");

        const script = `
            x=
            echo \${x:?}
        `;

        const empty = await expectStdout(script, "", { status: 2 });
        expect(empty.stderr).toContain("x: variable is empty or not set");
    });

    test("$@ and $* with operators", async () => {
        const script = `
            set -- "a b" c
            printf '[%s]' "\${@:-x}" \${@:-x} "\${@?}"
            echo
            set -- ab cb
            printf '[%s]' "\${@#a}" \${@#a} "\${@%b}"
            echo
        `;

        await expectStdout(script, "[a b][c][a][b][c][a b][c]\n[b][cb][b][cb][a][c]\n");
    });

    test("${#@} and ${#*}", async () => {
        const script = `
            set -- 1 22 333
            echo \${#@} \${#*}
            set --
            echo \${#@}
        `;

        await expectStdout(script, "3 3\n0\n");
    });

    test("$* without field splitting joins with IFS", async () => {
        const script = `
            set -- a b
            IFS=,
            y=$*
            echo "$y"
            z=\${u:-$*}
            echo "$z"
        `;

        await expectStdout(script, "a,b\na,b\n");
    });

    test("set -u", async () => {
        const script = `
            set -u
            echo \${u-ok}
            echo $u
            echo unreachable
        `;

        const result = await expectStdout(script, "ok\n", { status: 2 });
        if (!result.stderr.includes("u: variable is not set")) {
            throw new Error(`unexpected stderr: ${result.stderr}`);
        }
    });
});

describe("command substitution", () => {
    test("$(...) and backquotes", async () => {
        await expectStdout("echo $(echo a) `echo b` $(echo $(echo c))", "a b c\n");
    });

    test("trailing newlines are removed", async () => {
        const script = `
            x=$(printf 'a\\n\\n\\n')
            echo "[$x]"
        `;

        await expectStdout(script, "[a]\n");
    });

    test("case inside $(...)", async () => {
        await expectStdout("echo $(case x in x) echo matched;; esac)", "matched\n");
    });

    test("exit status of an assignment", async () => {
        const script = `
            x=$(exit 3)
            echo $?
        `;

        await expectStdout(script, "3\n");
    });

    test("does not affect the shell", async () => {
        const script = `
            x=1
            y=$(x=2; echo $x)
            echo $x $y
        `;

        await expectStdout(script, "1 2\n");
    });
});

describe("arithmetic expansion", () => {
    test("operators", async () => {
        await expectStdout(
            "echo $((1 + 2 * 3)) $(( (1+2)*3 )) $((7 / 2)) $((7 % 3)) $((-2 + 5)) $((1 << 4)) $((0x10)) $((010))",
            "7 9 3 1 3 16 16 8\n",
        );
    });

    test("variables and assignments", async () => {
        const script = `
            x=5
            echo $((x * 2)) $(($x + 1)) $((x += 3)) $x $((y = 2)) $y
        `;

        await expectStdout(script, "10 6 8 8 2 2\n");
    });

    test("comparisons and logic", async () => {
        await expectStdout("echo $((3 > 2)) $((2 >= 3)) $((1 && 0)) $((0 || 2)) $((1 ? 10 : 20))", "1 0 0 1 10\n");
    });

    test("integer limits", async () => {
        const script = `
            x=-9223372036854775808
            echo $((-9223372036854775808)) $((x)) $((x % -1)) $((x / -1)) $((0x7fffffffffffffff))
        `;

        await expectStdout(
            script,
            "-9223372036854775808 -9223372036854775808 0 -9223372036854775808 9223372036854775807\n",
        );
    });

    test("division by zero is an error", async () => {
        const script = `
            echo $((1 / 0))
            echo unreachable
        `;

        await expectStdout(script, "", { status: 2 });
    });

    test("exponentiation", async () => {
        const script = `
            x=3
            echo $((2 ** 10)) $((2 ** x ** 2)) $((2 * x ** 2)) $((-2 ** 2)) $((0 && 2 ** -1))
            echo $((2 ** -1))
            echo unreachable
        `;

        const result = await expectStdout(script, "1024 512 18 4 0\n", { status: 2 });
        expect(result.stderr).toContain("exponent less than 0");
    });
});

describe("field splitting", () => {
    test("multibyte IFS characters", async () => {
        const script = `
            IFS=é

            set -- a b
            echo "$*"

            x=aébéé
            printf '[%s]' $x
            echo
        `;

        await expectStdout(script, "aéb\n[a][b][]\n");
    });

    test("default IFS", async () => {
        const script = `
            x='  a   b  '
            printf '[%s]' $x
            echo
        `;

        await expectStdout(script, "[a][b]\n");
    });

    test("custom IFS", async () => {
        const script = `
            IFS=:
            x='a::b:'
            printf '[%s]' $x
            echo
        `;

        await expectStdout(script, "[a][][b]\n");

        const script2 = `
            IFS=' :'
            x=' a : b '
            printf '[%s]' $x
            echo
        `;

        await expectStdout(script2, "[a][b]\n");
    });

    test("literal text is not split", async () => {
        const script = `
            IFS=o
            x=foo
            echo foo $x
        `;

        await expectStdout(script, "foo f \n");
    });

    test("empty IFS", async () => {
        const script = `
            IFS=
            x='a b'
            printf '[%s]' $x
            echo
        `;

        await expectStdout(script, "[a b]\n");
    });
});

describe("assignments", () => {
    test("are performed in order", async () => {
        const script = `
            x=1 y=$x
            echo $y
            x=2 y=$x
            echo $y
        `;

        await expectStdout(script, "1\n2\n");
    });

    test("redirections are performed before expanding assignments", async () => {
        const script = `
            x=$(echo err >&2; echo val) 2>/dev/null
            echo "[$x]"
        `;

        const result = await expectStdout(script, "[val]\n");
        expect(result.stderr).toBe("");
    });
});

describe("tilde expansion", () => {
    test("in case patterns", async () => {
        const script = `
            HOME=/h
            case /h/x in ~/*) echo m;; esac
            HOME='/*'
            case /h in ~) echo bad;; *) echo literal;; esac
        `;

        await expectStdout(script, "m\nliteral\n");
    });

    test("home directory", async () => {
        const script = `
            HOME=/home/me
            echo ~ ~/x "~" x~ a=~
        `;

        await expectStdout(script, "/home/me /home/me/x ~ x~ a=~\n");
    });

    test("in assignments", async () => {
        const script = `
            HOME=/home/me
            x=~/bin
            echo $x
        `;

        await expectStdout(script, "/home/me/bin\n");
    });

    test("after colons in assignments", async () => {
        const script = `
            HOME=/h
            x=~:~/b:a~:"~":~/
            echo $x
            echo ~:~
        `;

        await expectStdout(script, "/h:/h/b:a~:~:/h/\n~:~\n");
    });

    test("in parameter expansion words", async () => {
        const script = `
            HOME=/h
            echo \${x:-~} \${x-~/a} \${x:-a~} "\${x:-~}"
            echo \${y:=~}
        `;

        await expectStdout(script, "/h /h/a a~ ~\n/h\n");
    });
});

describe("pattern matching", () => {
    test("quoted class names are not classes", async () => {
        await expectStdout("for s in a 'a]' '[]'; do case $s in [[\":alpha:\"]]) echo \"m:$s\";; esac; done", "m:a]\nm:[]\n");
    });

    test("collating symbols and equivalence classes", async () => {
        const script = "for s in a b c; do case $s in [[.a.]]) echo 1$s;; esac; case $s in [[=b=]]) echo 2$s;; esac; case $s in [[.a.]-[.b.]]) echo 3$s;; esac; done";

        await expectStdout(script, "1a\n3a\n2b\n3b\n");
    });

    test("multibyte bracket expressions", async () => {
        const script = `
            case é in [À]) echo bad;; [é]) echo exact;; esac
            case à in [é]) echo bad;; [!é]) echo negated;; esac
            case ê in [é-ë]) echo range;; *) echo bad;; esac
            case é in [!à]) echo different;; *) echo bad;; esac
        `;

        await expectStdout(script, "exact\nnegated\nrange\ndifferent\n");
    });
});

describe("pathname expansion", () => {    const files = {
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

        await expectStdout(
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
        await expectStdout("echo *.none 'f'*", "*.none friends\n", { files });
    });

    test("preserves repeated slashes", async () => {
        const script = `
            mkdir -p d/e
            touch d/f

            echo d//*
            echo .//d
            echo d//
            echo d///e
        `;

        await expectStdout(script, "d//e d//f\n.//d\nd//\nd///e\n");
    });

    test("quoted patterns are literal", async () => {
        await expectStdout("echo '*' \"f*\" f\\*", "* f* f*\n", { files });
    });

    test("set -f disables globbing", async () => {
        const script = `
            set -f
            echo *
        `;

        await expectStdout(script, "*\n", { files });
    });

    test("a quoted leading dot matches hidden files", async () => {
        const script = `
            touch .hid vis
            echo \\.*
            echo "."*
            echo ".h"*
        `;

        await expectStdout(script, ".hid\n.hid\n.hid\n");
    });
});

describe("declaration utilities", () => {
    test("expand assignment words in assignment context", async () => {
        const script = `
            x='a b'
            export y=$x
            readonly z=$x
            printf '<%s><%s>\\n' "$y" "$z"

            HOME=/tmp/h
            export h=~ r=~/$x
            printf '<%s><%s>\\n' "$h" "$r"

            touch f1 f2
            export g=*
            printf '<%s>\\n' "$g"

            f() { local l=$x; printf '<%s>\\n' "$l"; }
            f

            command export w=~/$x
            printf '<%s>\\n' "$w"

            command command export v=~/$x
            printf '<%s>\\n' "$v"
        `;

        await expectStdout(
            script,
            "<a b><a b>\n</tmp/h></tmp/h/a b>\n<*>\n<a b>\n</tmp/h/a b>\n</tmp/h/a b>\n",
        );
    });

    test("regular command arguments are still split", async () => {
        const script = `
            x='a b'
            printf '<%s>' $x
            echo
        `;

        await expectStdout(script, "<a><b>\n");
    });
});

describe("combined expansions", () => {
    test("various expansions", async () => {
        const script = `
            v="a b  c"

            printf '<%s>' $v "$v" \${v} "\${v}x" \${v%% *} "\${#v}"
            echo

            printf '<%s>' \${unset:-"a b"} \${unset:-a b} "\${unset:-a b}"
            echo

            set -- 1 "2 3" ""
            printf '<%s>' "$@" x"$@"y $* "$*" "\${@}" \${#}
            echo

            printf '<%s>' "$(echo "$(echo a b)")" $(printf 'x\\ny\\n')
            echo
        `;

        await expectStdout(
            script,
            "<a><b><c><a b  c><a><b><c><a b  cx><a><6>\n<a b><a><b><a b>\n<1><2 3><><x1><2 3><y><1><2><3><1 2 3 ><1><2 3><><3>\n<a b><x><y>\n",
        );
    });

    test("assignments before a command see the previous ones", async () => {
        const script = `
            a=old
            a=1 b=$a c=$a$b sh -c 'echo $a $b $c'
            f() { echo $a $b; }
            a=2 b=$a f
            echo $a "[$b]"
            a=3 a=$a$a sh -c 'echo $a'
            echo $a
        `;

        await expectStdout(script, "1 1 11\n2 2\nold []\n33\nold\n");
    });

    test("subtracting and negating a negative value", async () => {
        await expectStdout("x=5 y=-1; echo $(($x-$y)) $((-$y)) $((x-$y))", "6 1 6\n");
    });

    test("command substitution starting with a subshell", async () => {
        const script = `
            echo $((echo a) | tr a b)
            echo "$((echo a); (echo b))"
            echo $((
                echo "$((1 + 2))"
            ) | cat <<EOF
body
EOF
            )
            alias sub='echo $((echo c) | tr c d)'
            sub e
            echo $((1 + (2)))
        `;

        const expected = "b\na\nb\nbody\nd e\n3\n";
        await expectStdout(script, expected);
        await expectStdout(script, expected, { viaStdin: true });
    });

    test("an invalid arithmetic expansion is a syntax error", async () => {
        const result = await run("echo $((1 + 2)");
        expect(result.status).toBe(2);
        expect(result.stderr).toContain("syntax error");
    });

    test("escaped quotes in a pattern inside double quotes", async () => {
        const script = `
            x="a'b"
            echo "[\${x#*\\'}]" "[\${x%%\\'*}]" tail
            x='a}"b'
            echo "[\${x#*\\}}]" "[\${x%%\\"*}]" "[\${x#\\a}]"
            x='*a'
            echo "[\${x#\\*}]"
        `;

        await expectStdout(script, "[b] [a] tail\n[\"b] [a}] [}\"b]\n[a]\n");
    });

    test("LINENO", async () => {
        const script = [
            "echo $LINENO",
            "f() {",
            "    echo $LINENO",
            "}",
            "f; echo $((LINENO)) `echo $LINENO` $(echo $LINENO)",
            "echo a |",
            "    echo $LINENO",
            "case $LINENO in 8) echo case;; esac",
            "for i in $LINENO; do echo $i; done",
            "eval 'echo $LINENO'",
        ].join("\n");

        const expected = "1\n3\n5 5 5\n7\ncase\n9\n10\n";
        await expectStdout(script, expected);
        await expectStdout(script, expected, { viaStdin: true });
    });
});
