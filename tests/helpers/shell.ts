import path from "node:path";
import { mkdtempSync, rmSync, writeFileSync, mkdirSync } from "node:fs";
import { tmpdir } from "node:os";
import { expect } from "bun:test";

export const NSH = path.resolve(import.meta.dir, "../../target/debug/nsh");

export interface RunOptions {
    /// The shell to run (default: nsh).
    shell?: string;
    /// Positional parameters ($1, $2, ...).
    args?: string[];
    /// Data written to stdin.
    stdin?: string;
    /// Feed the script through stdin instead of `-c`.
    viaStdin?: boolean;
    /// Extra environment variables.
    env?: Record<string, string>;
    /// Files to create in the working directory before running.
    files?: Record<string, string>;
}

export interface RunResult {
    stdout: string;
    stderr: string;
    status: number;
}

/// A temporary directory removed at the end of the scope (`using`).
export function tempDir() {
    const dir = mkdtempSync(path.join(tmpdir(), "nsh-test-"));
    return {
        path: dir,
        [Symbol.dispose]() {
            rmSync(dir, { recursive: true, force: true });
        },
    };
}

/// Runs a script in a fresh temporary directory.
export async function run(script: string, options: RunOptions = {}): Promise<RunResult> {
    using dir = tempDir();
    for (const [name, content] of Object.entries(options.files ?? {})) {
        const file = path.join(dir.path, name);
        mkdirSync(path.dirname(file), { recursive: true });
        writeFileSync(file, content);
    }

    const shell = options.shell ?? NSH;
    const argv = options.viaStdin
        ? [shell, "-s", ...(options.args ?? [])]
        : [shell, "-c", script, "sh", ...(options.args ?? [])];

    let stdin: string | undefined = options.stdin;
    if (options.viaStdin) {
        stdin = script + (options.stdin ?? "");
    }

    const proc = Bun.spawn(argv, {
        cwd: dir.path,
        env: {
            PATH: process.env.PATH ?? "/usr/bin:/bin",
            HOME: dir.path,
            LANG: "C",
            ...options.env,
        },
        stdin: stdin === undefined ? "ignore" : new Response(stdin),
        stdout: "pipe",
        stderr: "pipe",
    });

    const [stdout, stderr, status] = await Promise.all([
        new Response(proc.stdout).text(),
        new Response(proc.stderr).text(),
        proc.exited,
    ]);

    return { stdout, stderr, status };
}

/// Runs a script and checks its stdout and exit status.
export async function expectOutput(
    script: string,
    stdout: string,
    options: RunOptions & { status?: number } = {},
) {
    const result = await run(script, options);
    expect(result.stdout).toBe(stdout);
    expect(result.status).toBe(options.status ?? 0);
    return result;
}

/// Runs a script with nsh and dash, and checks that they behave the same.
export async function expectSameAsDash(script: string, options: RunOptions = {}) {
    const [ours, theirs] = await Promise.all([
        run(script, options),
        run(script, { ...options, shell: "dash" }),
    ]);

    expect(ours.stdout).toBe(theirs.stdout);
    expect(ours.status).toBe(theirs.status);
}
