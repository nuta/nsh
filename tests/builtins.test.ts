import { describe, expect, test } from "bun:test";

import { NSH_BIN, expectStdout } from "./helpers/shell";

describe("echo", () => {
    test("arguments and -n", async () => {
        const script = `
            echo a  b
            echo -n c
            echo
        `;

        await expectStdout(script, "a b\nc\n");
    });

    test("escapes", async () => {
        const script = `
            echo 'a\\tb\\nc\\c'
            echo d
        `;

        await expectStdout(script, "a\tb\ncd\n");
    });

    test("-e, -E, and combined options", async () => {
        const script = `
            echo -e 'a\\tb'
            echo -E 'a\\tb'
            echo -nE 'c\\n'; echo
            echo -E -e 'd\\te'
            echo -x - -- -n
            echo -n -e
            echo f
        `;

        await expectStdout(script, "a\tb\na\\tb\nc\\n\nd\te\n-x - -- -n\nf\n");
    });
});

describe("write errors", () => {
    test("are reported", async () => {
        const script = `
            echo a >&-
            echo $?

            printf x >&-
            echo $?

            pwd >&-
            echo $?
        `;

        const result = await expectStdout(script, "1\n1\n1\n");
        expect(result.stderr).toContain("write error: Bad file descriptor");
    });
});

describe("umask", () => {
    test("symbolic modes copying permissions", async () => {
        const script = `
            umask 022
            umask u=g
            umask

            umask 027
            umask g=u
            umask

            umask 022
            umask go+u
            umask

            umask 077
            umask a+X
            umask
        `;

        await expectStdout(script, "0222\n0007\n0000\n0066\n");
    });

    test("X uses the original permissions", async () => {
        const script = `
            umask 0777
            umask u+x,a+X
            umask
            umask -S

            umask 0000
            umask a-x,a+X
            umask
            umask -S
        `;

        await expectStdout(script, "0677\nu=x,g=,o=\n0000\nu=rwx,g=rwx,o=rwx\n");
    });
});

describe("printf", () => {
    test("%b octal without a leading zero and %#o of zero", async () => {
        const script = "printf '%b|%#o|%#o\\n' 'a\\101\\0102' 0 8";

        await expectStdout(script, "aAB|0|010\n");
    });

    test("conversions", async () => {
        await expectStdout(
            "printf '%s|%5s|%-5s|%d|%05d|%x|%o|%c|%%|%.2f|%e\\n' str ab ab 42 -42 255 8 xyz 3.14159 1500",
            "str|   ab|ab   |42|-0042|ff|10|x|%|3.14|1.500000e+03\n",
        );
    });

    test("reuses the format", async () => {
        await expectStdout("printf '%s=%s\\n' a 1 b 2 c", "a=1\nb=2\nc=\n");
    });

    test("%b and character codes", async () => {
        await expectStdout("printf '%b|%d\\n' 'a\\nb' \"'A\"", "a\nb|65\n");
    });

    test("numeric arguments", async () => {
        const script = `
            printf '%d|' '' ' 42' '42 ' 1.5 0x1g 99999999999999999999 010 0x10
            echo $?
        `;

        const result = await expectStdout(
            script,
            "0|42|42|1|1|9223372036854775807|8|16|1\n",
        );
        expect(result.stderr).toContain("42 : invalid number");
        expect(result.stderr).toContain("number out of range");

        const script2 = `
            printf '%d\\n' '' 7
            echo $?
        `;

        await expectStdout(script2, "0\n7\n0\n");
    });

    test("unsigned arguments and alternate zero padding", async () => {
        const script = `
            printf '[%u][%x][%u][%#08x][%#08X]\\n' 9223372036854775808 0xffffffffffffffff -1 42 42
            echo $?
        `;

        await expectStdout(script, "[9223372036854775808][ffffffffffffffff][18446744073709551615][0x00002a][0X00002A]\n0\n");
    });

    test("invalid directives stop the output", async () => {
        const script = `
            printf 'a%zb\\n'
            echo " $?"
            printf 'c%'
            echo " $?"
        `;

        const result = await expectStdout(script, "a 1\nc 1\n");
        expect(result.stderr).toContain("%z: unknown format specifier");
        expect(result.stderr).toContain("incomplete % specifier");
    });

    test("zero precision with zero", async () => {
        await expectStdout("printf '[%.0d][%.0x][%#.0o]\\n' 0 0 0", "[][][0]\n");
    });

    test("negative star width and precision", async () => {
        const script = `
            printf '[%*s][%.*s][%*d]\\n' -5 hi -2 abc 5 3
            printf '[%05.2d][%05d][%05.0f][%08.3x]\\n' 3 3 3 3
            printf '[%.*d][%.*f]\\n' -1 3 -1 3.5
            printf '[%*.*s]\\n' 6 3 abcdef
        `;

        await expectStdout(script, "[hi   ][abc][    3]\n[   03][00003][00003][     003]\n[3][3.500000]\n[   abc]\n");
    });

    test("float parsing and negative zero", async () => {
        const script = `
            printf '%.2f %.2f %.2f %.2f %.2f\\n' 10 010 0x10 0x10.1p2 1.5e2
            printf '%f %e %g\\n' -0.0 0 0
        `;

        await expectStdout(script, "10.00 10.00 16.00 64.25 150.00\n-0.000000 0.000000e+00 0\n");
    });

    test("general floats round before choosing a style", async () => {
        const script = "printf '[%.2g][%.2g][%#g][%#.0g][%#.3g][%#.0f]\\n' 0.000099999 99.9 1.23 1 1 1";

        await expectStdout(script, "[0.0001][1e+02][1.23000][1.][1.00][1.]\n");
    });

    test("numbered argument conversions", async () => {
        const script = `
            printf '%2$s %1$s\\n' a b
            printf '%2$s %1$s\\n' a b c d
            printf '%3$s-%1$d\\n' 7 x 9
            printf '%2$05d|%1$-5s\\n' 1 2
            printf '%2$s\\n' a
            echo $?
        `;

        await expectStdout(script, "b a\nb a\nd c\n9-7\n00002|1    \n\n1\n");
    });
});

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
});

describe("test", () => {
    test("strings and integers", async () => {
        const script = `
            t() { "$@" && echo T || echo F; }

            t test -n x
            t test -z x
            t [ a = a ]
            t [ a != a ]
            t [ 1 -lt 2 ]
            t [ 10 -le 9 ]
            t [ ! 1 -eq 1 ]
            t [ -n x -a -z "" ]
            t [ -z x -o 1 -eq 1 ]
            t [ \\( a = b \\) ]
            t test
            t test ""
            t test x
        `;

        await expectStdout(script, "T\nF\nT\nF\nT\nF\nF\nT\nT\nF\nF\nF\nT\n");
    });

    test("-a and -o with operator-like operands", async () => {
        const script = `
            test -f -a -d
            echo $?
            test '' -o -z
            echo $?
            test '' -a x
            echo $?
        `;

        await expectStdout(script, "0\n0\n1\n");
    });

    test("files", async () => {
        const script = `
            mkdir d
            echo x > f
            : > empty
            ln -s f l
            t() { "$@" && echo T || echo F; }

            t [ -e f ]
            t [ -f d ]
            t [ -d d ]
            t [ -s f ]
            t [ -s empty ]
            t [ -L l ]
            t [ -e none ]
        `;

        await expectStdout(script, "T\nF\nT\nT\nF\nT\nF\n");
    });

    test("errors", async () => {
        const script = `
            [ 1 -eq x ] 2>/dev/null
            echo $?
            [ a 2>/dev/null
            echo $?
        `;

        await expectStdout(script, "2\n2\n");
    });
});

describe("cd and pwd", () => {
    test("changes the directory", async () => {
        const script = `
            mkdir -p a/b
            cd a/b

            basename $(pwd)
            cd ..
            basename $PWD
            cd - >/dev/null
            basename $PWD
        `;

        await expectStdout(script, "b\na\nb\n");
    });

    test("cd - prints the new directory", async () => {
        const script = `
            mkdir a
            cd a
            cd ..
            cd - | xargs basename
        `;

        await expectStdout(script, "a\n");
    });

    test("logical paths with symlinks", async () => {
        const script = `
            mkdir real
            ln -s real link
            cd link

            basename $(pwd)
            basename $(pwd -P)

            cd ..

            ls -d real
        `;

        await expectStdout(script, "link\nreal\nreal\n");
    });

    test("CDPATH", async () => {
        const script = `
            mkdir -p base/target
            CDPATH=$PWD/base
            cd target | xargs basename
            cd target >/dev/null

            basename $PWD
        `;

        await expectStdout(script, "target\ntarget\n");
    });

    test("an empty CDPATH entry is the current directory", async () => {
        const script = `
            mkdir -p a/b b
            CDPATH=:a
            cd b
            basename $(dirname $PWD) | grep -v '^a$' >/dev/null && echo cwd
        `;

        await expectStdout(script, "cwd\n");
    });

    test("pwd options", async () => {
        const script = `
            mkdir real
            ln -s real link
            cd link

            basename $(pwd -P -L)
            basename $(pwd -L -P)

            pwd -X
            echo $?
        `;

        const result = await expectStdout(script, "link\nreal\n2\n");
        expect(result.stderr).toContain("-X: invalid option");
    });

    test("pwd -L ignores PWD with dot components", async () => {
        const script = `
            mkdir -p a/b
            cd a/b
            out=$(pwd -P)

            PWD="$PWD/."
            [ "$(pwd -L)" = "$out" ] && echo dot

            PWD="$PWD/../b"
            [ "$(pwd -L)" = "$out" ] && echo dotdot

            PWD="$out"
            [ "$(pwd -L)" = "$out" ] && echo kept
        `;

        await expectStdout(script, "dot\ndotdot\nkept\n");
    });

    test("cd validates dot-dot components", async () => {
        const script = `
            touch f
            mkdir d

            cd f/.. 2>/dev/null
            echo $?

            cd nonexistent/.. 2>/dev/null
            echo $?

            cd d/..
            echo $?

            basename "$PWD" | grep -q . && echo back
        `;

        await expectStdout(script, "1\n1\n0\nback\n");
    });

    test("cd -e option", async () => {
        const script = `
            cd -e .
            echo $?
            cd -Pe .
            echo $?
            cd -Le .
            echo $?
        `;

        await expectStdout(script, "0\n0\n0\n");
    });
});

describe("variables", () => {
    test("export", async () => {
        const script = `
            export A=1 B
            B=2
            sh -c 'echo $A $B'
        `;

        await expectStdout(script, "1 2\n");
    });

    test("readonly", async () => {
        const script = `
            readonly R=1
            R=2
            echo unreachable
        `;

        await expectStdout(script, "", { status: 2 });

        const script2 = `
            readonly R=1
            (R=2) 2>/dev/null
            echo $? $R
        `;

        await expectStdout(script2, "2 1\n");
    });

    test("assignment to a read-only variable before a command", async () => {
        const script = `
            readonly R=1
            R=2 true
            echo unreachable
        `;

        await expectStdout(script, "", { status: 2 });

        const script2 = `
            readonly R=1
            f() { :; }
            R=2 f
            echo unreachable
        `;

        await expectStdout(script2, "", { status: 2 });
    });

    test("unset", async () => {
        const script = `
            v=1
            unset v

            echo \${v-unset}

            f() { :; }
            unset -f f

            f 2>/dev/null || echo nofunc
        `;

        await expectStdout(script, "unset\nnofunc\n");
    });

    test("unset with an invalid name", async () => {
        const script = `
            unset -v 1
            echo $?

            f-g() { echo f; }
            unset f-g

            f-g 2>/dev/null || echo gone
        `;

        const result = await expectStdout(script, "1\ngone\n");
        expect(result.stderr).toContain("1: invalid variable name");
    });

    test("set positional parameters", async () => {
        const script = `
            set -- a b c
            echo $# $2
            shift 2
            echo $1
        `;

        await expectStdout(script, "3 b\nc\n");
    });

    test("set + ends options without changing positional parameters", async () => {
        const script = `
            set + a b
            echo $# $1 $2
            set -- q r
            set +
            echo $# $1
        `;

        await expectStdout(script, "2 a b\n2 q\n");
    });

    test("set -o", async () => {
        const script = `
            set -o errexit
            set -o | grep errexit
            set +e
            set +o | grep errexit
        `;

        await expectStdout(script, "errexit         on\nset +o errexit\n");
    });
});

describe("eval and .", () => {
    test("eval", async () => {
        const script = `
            x='echo a; echo b'
            eval $x
            eval 'y=1'
            echo $y
        `;

        await expectStdout(script, "a\nb\n1\n");
    });

    test(". runs a file in the current shell", async () => {
        const script = `
            . ./lib.sh
            echo $msg
            . ./ret.sh
            echo $?
        `;

        await expectStdout(script, "hello\n4\n", {
            files: { "lib.sh": "msg=hello\n", "ret.sh": "return 4\necho unreachable\n" },
        });
    });

    test(". accepts --", async () => {
        const script = `
            . -- ./lib.sh c d
            echo $1 $2 $msg
        `;

        await expectStdout(script, "c d\na b hello\n", {
            args: ["a", "b"],
            files: { "lib.sh": "echo $1 $2; msg=hello\n" },
        });
    });

    test("source is an alias of .", async () => {
        const script = `
            source ./lib.sh c
            echo $msg
            source ./missing.sh
            echo unreachable
        `;

        const result = await expectStdout(script, "c\nhello\n", {
            status: 1,
            files: { "lib.sh": "echo $1; msg=hello\n" },
        });
        expect(result.stderr).toContain("source: ./missing.sh: ");
    });
});

describe("exit and exec", () => {
    test("exit", async () => {
        const script = `
            echo a
            exit 3
            echo b
        `;

        await expectStdout(script, "a\n", { status: 3 });

        const script2 = `
            false
            exit
        `;

        await expectStdout(script2, "", { status: 1 });
    });

    test("exec replaces the shell", async () => {
        const script = `
            exec echo replaced
            echo unreachable
        `;

        await expectStdout(script, "replaced\n");
    });

    test("exec passes assignments to the command", async () => {
        await expectStdout("x=1 exec sh -c 'echo x=$x'", "x=1\n");
    });

    test("an empty command name is not found", async () => {
        const script = `
            ''
            echo $?
        `;

        const result = await expectStdout(script, "127\n");
        expect(result.stderr).toContain(": command not found");
    });
});

describe("command and type", () => {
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

    test("hash remembers and reports utility paths", async () => {
        const script = `
            hash ls
            hash | grep -c '^/.*ls$'

            hash -r
            [ -z "$(hash)" ] && echo reset

            hash ls
            PATH=/nonexistent
            [ -z "$(hash)" ] && echo path-changed

            hash nosuch 2>/dev/null
            echo $?
        `;

        await expectStdout(script, "1\nreset\npath-changed\n1\n");
    });

    test("type", async () => {
        const script = `
            type cd
            type if
            type exit
        `;

        await expectStdout(script, "cd is a shell builtin\nif is a shell keyword\nexit is a special shell builtin\n");
    });
});

describe("getopts", () => {
    test("parses options", async () => {
        const script = `
            while getopts ab:c opt; do
                case $opt in
                    a) echo a ;;
                    b) echo "b=$OPTARG" ;;
                    c) echo c ;;
                    ?) echo error ;;
                esac
            done

            shift $((OPTIND - 1))
            echo "rest: $*"
        `;

        await expectStdout(script, "a\nb=x\nc\nb=y\nrest: file\n", { args: ["-ab", "x", "-cby", "file"] });
    });

    test("unknown options", async () => {
        const script = `
            getopts :a opt
            echo "$opt $OPTARG"
        `;

        await expectStdout(script, "? z\n", { args: ["-z"] });
    });

    test("invalid variable name", async () => {
        const script = `
            getopts a 1opt -a
            echo $?
        `;

        const result = await expectStdout(script, "2\n");
        expect(result.stderr).toContain("1opt: invalid variable name");
    });

    test("resetting OPTIND in grouped options", async () => {
        const script = `
            set -- -ab
            getopts ab o
            echo $o $OPTIND

            OPTIND=1
            getopts ab o
            echo $o

            OPTIND=1
            while getopts ab o; do echo $o; done
        `;

        await expectStdout(script, "a 2\na\na\nb\n");
    });

    test("errors setting its variables return >1", async () => {
        const script = `
            readonly o
            set -- -a
            getopts a o 2>/dev/null
            echo $?
        `;

        await expectStdout(script, "2\n");

        const script2 = `
            set -- -a
            readonly OPTIND
            getopts a o 2>/dev/null
            echo $?
        `;

        await expectStdout(script2, "2\n");

        const script3 = `
            set -- -a
            readonly OPTARG
            getopts a o 2>/dev/null
            echo $?
        `;

        await expectStdout(script3, "2\n");
    });
});

describe("trap", () => {
    test("a subshell lists the parent's traps until it changes one", async () => {
        const script = `
            trap 'echo hi' USR1
            x=$(trap)
            echo "[$x]"

            y=$(trap - USR1; trap)
            echo "[$y]"

            trap - USR1
            eval "$x"
            trap -p USR1
        `;

        await expectStdout(script, "[trap -- 'echo hi' USR1]\n[]\ntrap -- 'echo hi' USR1\n");
    });

    test("EXIT", async () => {
        const script = `
            trap 'echo bye' EXIT
            echo hi
        `;

        await expectStdout(script, "hi\nbye\n");

        const script2 = `
            trap 'echo bye $?' EXIT
            exit 3
        `;

        await expectStdout(script2, "bye 3\n", { status: 3 });
    });

    test("signals", async () => {
        const script = `
            trap 'echo got USR1' USR1
            kill -USR1 $$
            echo after
        `;

        await expectStdout(script, "got USR1\nafter\n");
    });

    test("ignore and reset", async () => {
        const script = `
            trap '' INT
            trap
            trap - INT
            trap
        `;

        await expectStdout(script, "trap -- '' INT\n");
    });

    test("return in a trap action returns from the function", async () => {
        const script = `
            trap 'return 5' USR1
            f() { kill -USR1 $$; echo unreachable; }
            f
            echo $?
        `;

        await expectStdout(script, "5\n");
    });

    test("trap -p with conditions", async () => {
        const script = `
            trap 'echo int' INT
            trap '' EXIT
            trap -p TERM
            trap -p INT
        `;

        await expectStdout(script, "trap -- 'echo int' INT\n");
    });

    test("trap interrupts wait", async () => {
        const script = `
            trap 'echo trapped' USR1

            (sleep 0.2; kill -USR1 $$) &
            sleep 3 >/dev/null 2>&1 &
            pid=$!

            wait $pid
            status=$?

            kill $pid
            [ $status -gt 128 ] && echo interrupted
        `;

        await expectStdout(script, "trapped\ninterrupted\n");
    });
});

describe("misc", () => {
    test("umask", async () => {
        const script = `
            umask 027
            umask
            umask -S
            umask u=rwx,g=,o=
            umask
        `;

        await expectStdout(script, "0027\nu=rwx,g=rx,o=\n0077\n");
    });

    test("true, false, and :", async () => {
        const script = `
            true
            echo $?

            false
            echo $?

            :
            echo $?
        `;

        await expectStdout(script, "0\n1\n0\n");
    });

    test("printf and shift", async () => {
        const script = `
            printf '%d %s %5.1f %x\\n' 10 hi 2.25 3054
            printf 'no newline'
        `;

        await expectStdout(script, "10 hi   2.2 bee\nno newline");

        const script2 = `
            set -- a b
            shift
            echo $@ $#
            set -- x y z
            echo $3
        `;

        await expectStdout(script2, "b 1\nz\n");
    });
});

describe("builtin options", () => {
    test("grouped options", async () => {
        const script = `
            command -pv ls >/dev/null
            echo $?
            mkdir a
            cd -LP a && basename $PWD
        `;

        await expectStdout(script, "0\na\n");

        const script2 = `
            f() { :; }
            unset -f -- f
            command -v f || echo gone
        `;

        await expectStdout(script2, "gone\n");

        const script3 = `
            set -ox xtrace
            echo $-
        `;

        await expectStdout(script3, "x\n");
    });

    test("invalid options", async () => {
        for (const command of ["cd", "command", "read", "umask", "wait", "unalias"]) {
            await expectStdout(`${command} -Z </dev/null 2>/dev/null; echo $?`, "2\n");
        }

        const script = `
            export -Z 2>/dev/null
            echo unreachable
        `;

        await expectStdout(script, "", { status: 2 });

        const script2 = `
            unset -Z 2>/dev/null
            echo unreachable
        `;

        await expectStdout(script2, "", { status: 2 });
    });

    test("-- and -", async () => {
        const script = `
            mkdir a
            cd -- a && basename $PWD
            cd - >/dev/null && test -d a && echo back
        `;

        await expectStdout(script, "a\nback\n");

        const script2 = `
            echo x | read -- v
            echo \${v-unset}
            set -- -a b
            echo $1 $#
            set - c
            echo $1
        `;

        await expectStdout(script2, "unset\n-a 2\nc\n");

        const script3 = `
            set -x
            set - a
            echo $- $1
        `;

        await expectStdout(script3, "a\n");
    });
});

describe("listing and digits", () => {
    test("sorted listings", async () => {
        await expectStdout(
            "alias b=2 a=1; alias; export B=2 A=1; export -p | grep -E ' (A|B)='; readonly Y=1 X=2; readonly | grep -E ' (X|Y)='",
            "a='1'\nb='2'\nexport A='1'\nexport B='2'\nreadonly X='2'\nreadonly Y='1'\n",
        );

        const script = `
            trap 'echo t' TERM
            trap 'echo i' INT
            trap
            trap -- - INT
            trap
        `;

        await expectStdout(script, "trap -- 'echo i' INT\ntrap -- 'echo t' TERM\ntrap -- 'echo t' TERM\n");

        const script2 = `
            trap 'echo t' TERM
            trap -p
        `;

        await expectStdout(script2, "trap -- 'echo t' TERM\n");
    });

    test("trap options and numeric conditions", async () => {
        const script = `
            trap -Z INT 2>/dev/null
            echo unreachable
        `;

        await expectStdout(script, "", { status: 2 });

        const script2 = `
            trap 'echo x' 2 15
            trap 2
            trap
        `;

        await expectStdout(script2, "trap -- 'echo x' TERM\n");
    });

    test("umask", async () => {
        const script = `
            umask 027
            umask
            umask -S
            umask 8 2>/dev/null
            umask
        `;

        await expectStdout(script, "0027\nu=rwx,g=rx,o=\n0027\n");
    });

    test("type and command -v", async () => {
        await expectStdout(
            "alias ll='ls -l'; f() { :; }; command -v ll f cd if; type ll cd if",
            "alias ll='ls -l'\nf\ncd\nif\nll is an alias for ls -l\ncd is a shell builtin\nif is a shell keyword\n",
        );
    });

    test("a failed exec runs the EXIT trap", async () => {
        await expectStdout("trap 'echo bye' EXIT; exec ./nosuchcmd; echo no", "bye\n", { status: 127 });
    });

    test("a binary file is not run as a script", async () => {
        const script = "chmod +x bin script; ./bin; echo $?; ./script";
        const result = await expectStdout(script, "126\nscript\n", {
            files: { bin: "\x7fELF\0\necho no\n", script: "echo script\n" },
        });
        expect(result.stderr).toContain("cannot execute binary file");
    });

    test("wait keeps the statuses of other finished jobs", async () => {
        const script = `
            (exit 3) & a=$!
            (exit 4) & b=$!
            sleep 0.1
            jobs > /dev/null
            wait $b; echo $?
            wait $a; echo $?
            wait $a 2>/dev/null; echo $?
        `;

        await expectStdout(script, "4\n3\n127\n");
    });

    test("getopts with arguments changed in grouped options", async () => {
        const script = `
            f() { getopts ab o; echo "$? $o $OPTIND"; }
            f -ab; f -b
            OPTIND=1; f -ab; f x
            OPTIND=1; f -ab; f
        `;

        await expectStdout(script, "0 a 2\n0 b 2\n0 a 2\n1 ? 1\n0 a 2\n1 ? 1\n");
    });

    test("printf with a large precision", async () => {
        const script = `
            printf '%.70000f' 1.5 | wc -c | tr -d ' '
            printf '%.*e' 70000 1.5 | wc -c | tr -d ' '
            printf '%.70000g\\n' 1.5
        `;

        await expectStdout(script, "70002\n70006\n1.5\n");
    });

    test("exit in a trap action defaults to the status before it", async () => {
        await expectStdout("trap 'echo bye; exit' EXIT; exit 3", "bye\n", { status: 3 });
        await expectStdout("trap 'false; (exit); echo $?' EXIT; exit 3", "3\n", { status: 3 });
        await expectStdout("f() { false; exit; }; trap f EXIT; exit 3", "", { status: 3 });
        await expectStdout("trap 'exit 4' EXIT; exit 3", "", { status: 4 });
        await expectStdout("trap 'false; exit' USR1; kill -USR1 $$; echo no", "", { status: 0 });

        // Not after the action.
        await expectStdout("trap 'false' USR1; kill -USR1 $$; (exit 5); exit", "", { status: 5 });
    });

    test("signals ignored at startup cannot be trapped or reset", async () => {
        const script = `
            trap '' TERM
            ${NSH_BIN} -c 'trap "echo caught" TERM; kill -TERM $$; echo alive'
            ${NSH_BIN} -c 'trap - TERM; kill -TERM $$; echo alive'
            trap - TERM
            ${NSH_BIN} -c 'trap "echo caught" TERM; kill -TERM $$'
        `;

        await expectStdout(script, "alive\nalive\ncaught\n");
    });

    test("unset with a read-only variable exits the shell", async () => {
        await expectStdout("readonly x=1; unset x; echo no", "", { status: 2 });
        await expectStdout("readonly x=1; command unset x; echo $?", "2\n");
    });

    test("hash lists utilities that have run", async () => {
        const script = `
            ls > /dev/null
            hash | grep -c '/ls$'
            hash -r
            PATH=$PATH ls > /dev/null
            command -p ls > /dev/null
            /bin/ls > /dev/null
            hash
        `;

        await expectStdout(script, "1\n");
    });

    test("ulimit", async () => {
        const script = `
            ulimit -n 100; ulimit -n; ulimit -Hn
            ulimit -Sn 50; ulimit -Sn; ulimit -Hn
            sh -c 'ulimit -n'
            ulimit 200; ulimit; ulimit -f
            (ulimit -c 0; ulimit -c)
            ulimit -a | grep -c '^-[cdfnst]: '
        `;

        await expectStdout(script, "100\n100\n50\n100\n50\n200\n200\n0\n6\n");
    });

    test("ulimit errors", async () => {
        const script = `
            ulimit -f 100
            ulimit -Hf 99999999; echo $?
            ulimit -n abc; echo $?
            ulimit -q; echo $?
            ulimit -n 1 2; echo $?
        `;

        const id = Bun.spawnSync(["id", "-u"]).stdout.toString().trim();
        const raised = id === "0" ? 0 : 1;
        await expectStdout(script, `${raised}\n2\n2\n2\n`);
    });

    test("a script that cannot be read", async () => {
        await expectStdout(`${NSH_BIN} ./nosuch 2>/dev/null; echo $?`, "127\n");
        await expectStdout(`mkdir d; ${NSH_BIN} ./d 2>/dev/null; echo $?`, "126\n");
    });
});
