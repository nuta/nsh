import { describe, test } from "bun:test";

import { NSH_BIN, expectStdout } from "../helpers/shell";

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

    test("the listing is sorted", async () => {
        const script = `
            trap 'echo t' TERM
            trap 'echo i' INT
            trap
            trap -- - INT
            trap
        `;

        await expectStdout(script, "trap -- 'echo i' INT\ntrap -- 'echo t' TERM\ntrap -- 'echo t' TERM\n");
    });

    test("-p without conditions", async () => {
        const script = `
            trap 'echo t' TERM
            trap -p
        `;

        await expectStdout(script, "trap -- 'echo t' TERM\n");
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
});
