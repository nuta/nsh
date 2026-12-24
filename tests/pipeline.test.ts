import { describe, expect, test } from "bun:test";

import { expectStdout, run } from "./helpers/shell";

describe("pipelines", () => {
    test("time prints the times of the whole pipeline", async () => {
        const script = `
            time sleep 0.01 | echo a | tr a b
            time -p ! true 2>/dev/null
            echo $?
            type time
        `;

        const result = await expectStdout(script, "b\n1\ntime is a shell keyword\n");
        const line = /^real \d+\.\d{3}s {2}user \d+\.\d{3}s {2}sys \d+\.\d{3}s {2}cpu \d+% {2}mem \d+\.\dM\n/;
        expect(result.stderr).toMatch(line);
        expect(result.stderr).toMatch(/\nreal \d+\.\d\d\nuser \d+\.\d\d\nsys \d+\.\d\d\n$/);
    });

    test("|& also pipes stderr", async () => {
        const script = `
            { echo out; echo err >&2; } |& cat
            echo hidden 2>/dev/null |& cat
            f() { echo ferr >&2; }; f |& sed s/^/got:/
            echo a |&
            cat
        `;

        await expectStdout(script, "out\nerr\nhidden\ngot:ferr\na\n");
    });

    test("connects commands", async () => {
        await expectStdout("echo hello | tr a-z A-Z | rev", "OLLEH\n");
    });

    test("exit status is the last command's", async () => {
        const script = `
            false | true
            echo $?
            true | false
            echo $?
        `;

        await expectStdout(script, "0\n1\n");
    });

    test("pipefail uses the last failing command", async () => {
        const script = `
            set -o pipefail

            false | true
            echo $?

            true | false | true
            echo $?
            true | (exit 3) | (exit 5)
            echo $?
            true | true
            echo $?

            ! false | true
            echo $?
            ! true | false
            echo $?
            ! true | true
            echo $?

            set +o pipefail

            false | true
            echo $?
        `;

        await expectStdout(script, "1\n1\n5\n0\n0\n0\n1\n0\n");
    });

    test("pipefail in set -o listings", async () => {
        const script = `
            set -o pipefail
            set -o | grep pipefail
            set +o | grep pipefail
            set +o pipefail
            set +o | grep pipefail
        `;

        await expectStdout(script, "pipefail        on\nset -o pipefail\nset +o pipefail\n");
    });

    test("each command runs in a subshell", async () => {
        const script = `
            x=1
            echo | x=2
            echo $x
        `;

        await expectStdout(script, "1\n");
    });

    test("builtins and functions in a pipeline", async () => {
        const script = `
            f() { echo from f; }
            f | cat
            echo a b | while read x y; do echo $y $x; done
        `;

        await expectStdout(script, "from f\nb a\n");
    });

    test("environment of commands", async () => {
        const script = `
            V=abc env | grep '^V='
            echo \${V-unset}
        `;

        await expectStdout(script, "V=abc\nunset\n");

        const script2 = `
            export E=1
            sh -c 'echo $E'
            F=2
            sh -c 'echo \${F-unset}'
        `;

        await expectStdout(script2, "1\nunset\n");
    });

    test("command not found", async () => {
        const result = await run("no_such_command_xyz; echo $?");
        if (result.stdout !== "127\n" || !result.stderr.includes("no_such_command_xyz: command not found")) {
            throw new Error(`unexpected: ${JSON.stringify(result)}`);
        }
    });

    test("script without shebang", async () => {
        const script = `
            chmod +x s
            ./s a
        `;

        await expectStdout(script, "script a\n", { files: { s: "echo script $1\n" } });
    });

    test("an empty command name is not found", async () => {
        const script = `
            ''
            echo $?
        `;

        const result = await expectStdout(script, "127\n");
        expect(result.stderr).toContain(": command not found");
    });

    test("a binary file is not run as a script", async () => {
        const script = "chmod +x bin script; ./bin; echo $?; ./script";
        const result = await expectStdout(script, "126\nscript\n", {
            files: { bin: "\x7fELF\0\necho no\n", script: "echo script\n" },
        });
        expect(result.stderr).toContain("cannot execute binary file");
    });
});

describe("background jobs", () => {
    test("$! and wait", async () => {
        const script = `
            (sleep 0.1; exit 5) & pid=$!
            wait $pid
            echo $?
        `;

        await expectStdout(script, "5\n");
    });

    test("wait rejects an unknown process ID", async () => {
        const script = `
            (exit 42) & pid=$!
            wait 0
            echo wait0=$?
            wait $pid
            echo waitpid=$?
        `;

        await expectStdout(script, "wait0=127\nwaitpid=42\n");
    });

    test("wait for all", async () => {
        const script = `
            (sleep 0.1; echo a) & (echo b) & wait
            echo done
        `;

        await expectStdout(script, "b\na\ndone\n");
    });

    test("wait -n returns the status of the next job to finish", async () => {
        const script = `
            (sleep 0.3; exit 3) & (sleep 0.05; exit 5) &
            wait -n; echo $?
            wait -n; echo $?
            wait -n; echo $?

            # Finished ones first, by job number. Each is reported once.
            (exit 2) & (exit 4) & sleep 0.1
            wait -n; echo $?
            wait -n; echo $?

            # Only the given jobs.
            (sleep 0.2; exit 7) & pid=$!
            (exit 9) &
            wait -n $pid; echo $?
            wait -n %+; echo $?
            wait -n 12345; echo $?
        `;

        const result = await expectStdout(script, "5\n3\n127\n2\n4\n7\n9\n127\n");
        expect(result.stderr).toContain("wait: 12345: job not found");
    });

    test("current and previous job specs", async () => {
        const script = `
            (exit 3) & (exit 4) & sleep 0.1

            wait %+
            echo $?
            wait %-
            echo $?
        `;

        await expectStdout(script, "4\n3\n");
    });

    test("jobs options and operands", async () => {
        const script = `
            sleep 0.3 & a=$!; sleep 0.3 & b=$!
            jobs -p > o; [ "$(cat o)" = "$a
$b" ] && echo pids
            jobs %+ > o; grep -q '^\\[2\\] + Running' o && echo current
            jobs -l %- > o; grep -q "$a" o && echo previous
            jobs %9; echo $?
        `;
        await expectStdout(script, "pids\ncurrent\nprevious\n1\n");
    });

    test("stdin is /dev/null", async () => {
        await expectStdout("cat & wait", "", { stdin: "should not be read\n" });
    });
});

describe("reading the script from stdin", () => {
    test("commands can read the rest of the input", async () => {
        const script = `
            read line
            this is data
            echo "got: $line"
        `;

        await expectStdout(script, "got: this is data\n", {
            viaStdin: true,
        });
    });

    test("a closed pipe ends the writer silently", async () => {
        const external = await run("yes | head -1");
        expect(external.stdout).toBe("y\n");
        expect(external.stderr).toBe("");

        const builtin = await run("while :; do echo x; done | head -1");
        expect(builtin.stdout).toBe("x\n");
        expect(builtin.stderr).toBe("");
    });

    test("jobs shows commands", async () => {
        const script = `
            sleep 5 > "/dev/null" & a=$!
            for i in 1 "$a"; do sleep 0.2; done | cat & b=$!
            jobs > o; cat o
            jobs -l %1 | grep -c "^\\[1\\] - $a Running sleep"
            kill $(jobs -p)
            wait $a; echo $?
            wait $b; echo $?
        `;

        const jobs = [
            '[1] - Running sleep 5 >"/dev/null"',
            '[2] + Running for i in 1 "$a"; do sleep 0.2; done | cat',
        ].join("\n");
        await expectStdout(script, `${jobs}\n1\n143\n143\n`);
    });

    test("job control in a script", async () => {
        const script = `
            fg 2> /dev/null; echo $?

            set -m
            sh -c 'kill -STOP $$; exit 3'
            [ $? -gt 128 ] && jobs
            fg; echo $?

            sh -c 'kill -STOP $$; exit 4' &
            sleep 0.1; jobs | grep -c Stopped
            bg %1 > /dev/null; wait %1; echo $?

            # A job is a process group.
            { sleep 5 & sleep 5; } & p=$!
            sleep 0.1; kill %1; wait $p; echo $?

            # The rest of the group may take a moment to go away.
            i=0
            while [ $i -lt 20 ] && ps -A -o pgid= | grep -qw "$p"; do
                sleep 0.1
                i=$((i+1))
            done
            ps -A -o pgid= | grep -cw "$p" || true
        `;

        const text = "sh -c 'kill -STOP $$; exit 3'";
        const expected = `1\n[1] + Stopped (SIGSTOP) ${text}\n${text}\n3\n1\n4\n143\n0\n`;
        await expectStdout(script, expected);
    });
});
