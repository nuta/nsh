import { describe, test } from "bun:test";

import { expectOutput, expectSameAsDash } from "./helpers/shell";

describe("echo", () => {
    test("arguments and -n", async () => {
        await expectOutput("echo a  b; echo -n c; echo", "a b\nc\n");
    });

    test("escapes", async () => {
        await expectOutput("echo 'a\\tb\\nc\\c'; echo d", "a\tb\ncd\n");
    });
});

describe("printf", () => {
    test("conversions", async () => {
        await expectOutput(
            "printf '%s|%5s|%-5s|%d|%05d|%x|%o|%c|%%|%.2f|%e\\n' str ab ab 42 -42 255 8 xyz 3.14159 1500",
            "str|   ab|ab   |42|-0042|ff|10|x|%|3.14|1.500000e+03\n",
        );
    });

    test("reuses the format", async () => {
        await expectOutput("printf '%s=%s\\n' a 1 b 2 c", "a=1\nb=2\nc=\n");
    });

    test("%b and character codes", async () => {
        await expectOutput("printf '%b|%d\\n' 'a\\nb' \"'A\"", "a\nb|65\n");
    });
});

describe("read", () => {
    test("splits into variables", async () => {
        await expectOutput("read a b; echo \"[$a][$b]\"", "[one][two  three]\n", { stdin: "  one two  three  \n" });
    });

    test("backslashes", async () => {
        await expectOutput("read a; read -r b; echo \"$a|$b\"", "x y\\z|x\\ y\\z\n", { stdin: "x\\ y\\\\z\nx\\ y\\z\n" });
    });

    test("IFS", async () => {
        await expectOutput("IFS=: read a b c; echo \"$a|$b|$c\"", "1||3:4\n", { stdin: "1::3:4\n" });
    });

    test("end of file", async () => {
        await expectOutput("read a; echo $? $a; read b; echo $?", "1 partial\n1\n", { stdin: "partial" });
    });
});

describe("test", () => {
    test("strings and integers", async () => {
        const script = `
            t() { "$@" && echo T || echo F; }
            t test -n x; t test -z x; t [ a = a ]; t [ a != a ]
            t [ 1 -lt 2 ]; t [ 10 -le 9 ]; t [ ! 1 -eq 1 ]
            t [ -n x -a -z "" ]; t [ -z x -o 1 -eq 1 ]; t [ \\( a = b \\) ]
            t test; t test ""; t test x
        `;
        await expectOutput(script, "T\nF\nT\nF\nT\nF\nF\nT\nT\nF\nF\nF\nT\n");
    });

    test("files", async () => {
        const script = `
            mkdir d; echo x > f; : > empty; ln -s f l
            t() { "$@" && echo T || echo F; }
            t [ -e f ]; t [ -f d ]; t [ -d d ]; t [ -s f ]; t [ -s empty ]; t [ -L l ]; t [ -e none ]
        `;
        await expectOutput(script, "T\nF\nT\nT\nF\nT\nF\n");
    });

    test("errors", async () => {
        await expectOutput("[ 1 -eq x ] 2>/dev/null; echo $?; [ a 2>/dev/null; echo $?", "2\n2\n");
    });
});

describe("cd and pwd", () => {
    test("changes the directory", async () => {
        await expectOutput("mkdir -p a/b; cd a/b; basename $(pwd); cd ..; basename $PWD; cd - >/dev/null; basename $PWD", "b\na\nb\n");
    });

    test("cd - prints the new directory", async () => {
        await expectOutput("mkdir a; cd a; cd ..; cd - | xargs basename", "a\n");
    });

    test("logical paths with symlinks", async () => {
        await expectOutput("mkdir real; ln -s real link; cd link; basename $(pwd); basename $(pwd -P); cd ..; ls -d real", "link\nreal\nreal\n");
    });

    test("CDPATH", async () => {
        await expectOutput("mkdir -p base/target; CDPATH=$PWD/base; cd target | xargs basename; cd target >/dev/null; basename $PWD", "target\ntarget\n");
    });
});

describe("variables", () => {
    test("export", async () => {
        await expectOutput("export A=1 B; B=2; sh -c 'echo $A $B'", "1 2\n");
    });

    test("readonly", async () => {
        await expectOutput("readonly R=1; R=2; echo unreachable", "", { status: 2 });
        await expectOutput("readonly R=1; (R=2) 2>/dev/null; echo $? $R", "2 1\n");
    });

    test("unset", async () => {
        await expectOutput("v=1; unset v; echo ${v-unset}; f() { :; }; unset -f f; f 2>/dev/null || echo nofunc", "unset\nnofunc\n");
    });

    test("set positional parameters", async () => {
        await expectOutput("set -- a b c; echo $# $2; shift 2; echo $1", "3 b\nc\n");
    });

    test("set -o", async () => {
        await expectOutput("set -o errexit; set -o | grep errexit; set +e; set +o | grep errexit", "errexit         on\nset +o errexit\n");
    });
});

describe("eval and .", () => {
    test("eval", async () => {
        await expectOutput("x='echo a; echo b'; eval $x; eval 'y=1'; echo $y", "a\nb\n1\n");
    });

    test(". runs a file in the current shell", async () => {
        await expectOutput(". ./lib.sh; echo $msg; . ./ret.sh; echo $?", "hello\n4\n", {
            files: { "lib.sh": "msg=hello\n", "ret.sh": "return 4\necho unreachable\n" },
        });
    });
});

describe("exit and exec", () => {
    test("exit", async () => {
        await expectOutput("echo a; exit 3; echo b", "a\n", { status: 3 });
        await expectOutput("false; exit", "", { status: 1 });
    });

    test("exec replaces the shell", async () => {
        await expectOutput("exec echo replaced; echo unreachable", "replaced\n");
    });
});

describe("command and type", () => {
    test("command skips functions", async () => {
        await expectOutput("echo() { printf 'func\\n'; }; echo; command echo builtin", "func\nbuiltin\n");
    });

    test("command -v", async () => {
        await expectOutput("f() { :; }; alias a=b; command -v f cd a | sed 's/^/>/'; command -v sh >/dev/null && echo found", ">f\n>cd\n>alias a='b'\nfound\n");
    });

    test("type", async () => {
        await expectOutput("type cd; type if; type exit", "cd is a shell builtin\nif is a shell keyword\nexit is a special shell builtin\n");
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
        await expectOutput(script, "a\nb=x\nc\nb=y\nrest: file\n", { args: ["-ab", "x", "-cby", "file"] });
    });

    test("unknown options", async () => {
        await expectOutput("getopts :a opt; echo \"$opt $OPTARG\"", "? z\n", { args: ["-z"] });
    });
});

describe("trap", () => {
    test("EXIT", async () => {
        await expectOutput("trap 'echo bye' EXIT; echo hi", "hi\nbye\n");
        await expectOutput("trap 'echo bye $?' EXIT; exit 3", "bye 3\n", { status: 3 });
    });

    test("signals", async () => {
        await expectOutput("trap 'echo got USR1' USR1; kill -USR1 $$; echo after", "got USR1\nafter\n");
    });

    test("ignore and reset", async () => {
        await expectOutput("trap '' INT; trap; trap - INT; trap", "trap -- '' INT\n");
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
        await expectOutput(script, "trapped\ninterrupted\n");
    });
});

describe("misc", () => {
    test("umask", async () => {
        await expectOutput("umask 027; umask; umask -S; umask u=rwx,g=,o=; umask", "0027\nu=rwx,g=rx,o=\n0077\n");
    });

    test("true, false, and :", async () => {
        await expectOutput("true; echo $?; false; echo $?; :; echo $?", "0\n1\n0\n");
    });

    test("matches dash", async () => {
        await expectSameAsDash("printf '%d %s %5.1f %x\\n' 10 hi 2.25 3054; printf 'no newline'");
        await expectSameAsDash("set -- a b; shift; echo $@ $#; set -- x y z; echo $3");
    });
});

describe("builtin options", () => {
    test("grouped options", async () => {
        await expectSameAsDash("command -pv ls >/dev/null; echo $?; mkdir a; cd -LP a && basename $PWD");
        await expectSameAsDash("f() { :; }; unset -f -- f; command -v f || echo gone");
        await expectSameAsDash("set -ox xtrace; echo $-");
    });

    test("invalid options", async () => {
        for (const command of ["cd", "command", "read", "umask", "wait", "unalias"]) {
            await expectSameAsDash(`${command} -Z </dev/null 2>/dev/null; echo $?`);
        }

        await expectSameAsDash("export -Z 2>/dev/null; echo unreachable");
        await expectSameAsDash("unset -Z 2>/dev/null; echo unreachable");
    });

    test("-- and -", async () => {
        await expectSameAsDash("mkdir a; cd -- a && basename $PWD; cd - >/dev/null && test -d a && echo back");
        await expectSameAsDash("echo x | read -- v; echo ${v-unset}; set -- -a b; echo $1 $#; set - c; echo $1");
        await expectSameAsDash("set -x; set - a; echo $- $1");
    });
});

describe("listing and digits", () => {
    test("sorted listings", async () => {
        await expectSameAsDash("alias b=2 a=1; alias; export B=2 A=1; export -p | grep -E ' (A|B)='; readonly Y=1 X=2; readonly | grep -E ' (X|Y)='");
        await expectSameAsDash("trap 'echo t' TERM; trap 'echo i' INT; trap; trap -- - INT; trap");
        await expectOutput("trap 'echo t' TERM; trap -p", "trap -- 'echo t' TERM\n");
    });

    test("trap options and numeric conditions", async () => {
        await expectSameAsDash("trap -Z INT 2>/dev/null; echo unreachable");
        await expectSameAsDash("trap 'echo x' 2 15; trap 2; trap");
    });

    test("umask", async () => {
        await expectSameAsDash("umask 027; umask; umask -S; umask 8 2>/dev/null; umask");
    });

    test("type and command -v", async () => {
        await expectOutput(
            "alias ll='ls -l'; f() { :; }; command -v ll f cd if; type ll cd if",
            "alias ll='ls -l'\nf\ncd\nif\nll is an alias for ls -l\ncd is a shell builtin\nif is a shell keyword\n",
        );
    });
});
