import { describe, expect, test } from "bun:test";

import { expectStdout } from "./helpers/shell";

describe("alias", () => {
    test("substitutes the command name", async () => {
        await expectStdout("alias greet='echo hello'\ngreet world", "hello world\n");
    });

    test("takes effect from the next complete command", async () => {
        // On the same line, the alias is not defined yet when parsed.
        await expectStdout(
            "alias greet='echo hello'; greet 2>/dev/null || echo not yet\ngreet",
            "not yet\nhello\n",
        );
    });

    test("does not substitute arguments", async () => {
        await expectStdout("alias x='echo X'\necho x", "x\n");
    });

    test("does not substitute quoted words", async () => {
        await expectStdout("alias echo='echo A'\n'echo' B; \\echo C; echo D", "B\nC\nA D\n");
    });

    test("is not recursive", async () => {
        await expectStdout("alias echo='echo [' \necho x", "[ x\n");
        await expectStdout("alias a=b b=a\na 2>/dev/null; echo $?", "127\n");
    });

    test("value ending with a blank substitutes the next word", async () => {
        await expectStdout("alias e='echo ' w='world'\ne w", "world\n");
        await expectStdout("alias e='echo' w='world'\ne w", "w\n");
    });

    test("value can contain operators", async () => {
        await expectStdout("alias p='echo abc |'\np tr a-z A-Z", "ABC\n");
        await expectStdout("alias both='echo 1; echo 2'\nboth", "1\n2\n");
        await expectStdout("alias quiet='>/dev/null'\nquiet echo hidden; echo shown", "shown\n");
    });

    test("value can contain reserved words", async () => {
        await expectStdout("alias forever='while true; do'\nforever echo once; break; done", "once\n");
        await expectStdout("alias when='if'\nwhen true; then echo yes; fi", "yes\n");
    });

    test("in command substitution", async () => {
        await expectStdout("alias hi='echo hi'\necho $(hi) `hi`", "hi hi\n");
    });

    test("in functions defined later", async () => {
        await expectStdout("alias hi='echo hi'\nf() { hi; }\nf", "hi\n");
    });

    test("in eval", async () => {
        await expectStdout("eval \"alias hi='echo hi'\"\nhi", "hi\n");
    });

    test("prints and removes aliases", async () => {
        await expectStdout(
            "alias a='echo a' b=\"it's\"\nalias\nalias a\nunalias a\nalias a 2>/dev/null || echo gone",
            "a='echo a'\nb='it'\\''s'\na='echo a'\ngone\n",
        );
    });

    test("expanding to closing reserved words", async () => {
        const script = "alias begin='{' end='}' th=then f=fi d=done\nbegin echo a; end\nif true; th echo b; f\nfor i in c; do echo $i; d";

        await expectStdout(script, "a\nb\nc\n");
    });

    test("reserved words are not substituted", async () => {
        await expectStdout("alias if=echo\nif true; then echo kw; fi", "kw\n");
    });

    test("-- and invalid names", async () => {
        const result = await expectStdout("alias -- -x='echo x'; alias --; alias 'a b=c'; echo $?", "-x='echo x'\n1\n");
        expect(result.stderr).toContain("a b: invalid alias name");
    });

    test("operators and trailing blanks", async () => {
        await expectStdout("alias l='echo one; echo two'\nl; l | cat", "one\ntwo\none\ntwo\n");
        await expectStdout("alias x='echo '\nalias y='x '\ny y x hi", "echo echo hi\n");
    });
});
