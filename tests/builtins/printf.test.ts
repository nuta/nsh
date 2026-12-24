import { describe, expect, test } from "bun:test";

import { expectStdout } from "../helpers/shell";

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

    test("rounding and no trailing newline", async () => {
        const script = `
            printf '%d %s %5.1f %x\\n' 10 hi 2.25 3054
            printf 'no newline'
        `;

        await expectStdout(script, "10 hi   2.2 bee\nno newline");
    });

    test("printf with a large precision", async () => {
        const script = `
            printf '%.70000f' 1.5 | wc -c | tr -d ' '
            printf '%.*e' 70000 1.5 | wc -c | tr -d ' '
            printf '%.70000g\\n' 1.5
        `;

        await expectStdout(script, "70002\n70006\n1.5\n");
    });

    test("write errors are reported", async () => {
        const script = `
            printf x >&-
            echo $?
        `;

        const result = await expectStdout(script, "1\n");
        expect(result.stderr).toContain("write error: Bad file descriptor");
    });
});
