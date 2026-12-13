import { describe, test } from "bun:test";

import { expectOutput, expectSameAsDash } from "./helpers/shell";

describe("alias", () => {
    test("substitutes the command name", async () => {
        await expectOutput("alias greet='echo hello'\ngreet world", "hello world\n");
    });

    test("takes effect from the next complete command", async () => {
        // On the same line, the alias is not defined yet when parsed.
        await expectOutput(
            "alias greet='echo hello'; greet 2>/dev/null || echo not yet\ngreet",
            "not yet\nhello\n",
        );
    });

    test("does not substitute arguments", async () => {
        await expectOutput("alias x='echo X'\necho x", "x\n");
    });

    test("does not substitute quoted words", async () => {
        await expectOutput("alias echo='echo A'\n'echo' B; \\echo C; echo D", "B\nC\nA D\n");
    });

    test("is not recursive", async () => {
        await expectOutput("alias echo='echo [' \necho x", "[ x\n");
        await expectOutput("alias a=b b=a\na 2>/dev/null; echo $?", "127\n");
    });

    test("value ending with a blank substitutes the next word", async () => {
        await expectOutput("alias e='echo ' w='world'\ne w", "world\n");
        await expectOutput("alias e='echo' w='world'\ne w", "w\n");
    });

    test("value can contain operators", async () => {
        await expectOutput("alias p='echo abc |'\np tr a-z A-Z", "ABC\n");
        await expectOutput("alias both='echo 1; echo 2'\nboth", "1\n2\n");
        await expectOutput("alias quiet='>/dev/null'\nquiet echo hidden; echo shown", "shown\n");
    });

    test("value can contain reserved words", async () => {
        await expectOutput("alias forever='while true; do'\nforever echo once; break; done", "once\n");
        await expectOutput("alias when='if'\nwhen true; then echo yes; fi", "yes\n");
    });

    test("in command substitution", async () => {
        await expectOutput("alias hi='echo hi'\necho $(hi) `hi`", "hi hi\n");
    });

    test("in functions defined later", async () => {
        await expectOutput("alias hi='echo hi'\nf() { hi; }\nf", "hi\n");
    });

    test("in eval", async () => {
        await expectOutput("eval \"alias hi='echo hi'\"\nhi", "hi\n");
    });

    test("prints and removes aliases", async () => {
        await expectOutput(
            "alias a='echo a' b=\"it's\"\nalias\nalias a\nunalias a\nalias a 2>/dev/null || echo gone",
            "a='echo a'\nb='it'\\''s'\na='echo a'\ngone\n",
        );
    });

    test("matches dash", async () => {
        await expectSameAsDash("alias l='echo one; echo two'\nl; l | cat");
        await expectSameAsDash("alias x='echo '\nalias y='x '\ny y x hi");
    });
});
