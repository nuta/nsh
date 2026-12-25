import { NSH_BIN, tempDir } from "./shell";

const TIMEOUT_MS = 5000;

/// The prompt used in tests.
export const PROMPT = "nsh> ";

/// The secondary prompt (PS2) with its marks, up to where the input starts.
export const PS2_PROMPT = "\x1b]133;A;k=s;cl=line;redraw=0\x1b\\> \x1b]133;B\x1b\\";

export interface SessionOptions {
    /// The program to run (default: nsh).
    argv?: string[];
    /// The working directory (default: a new temporary directory).
    cwd?: string;
}

/// An interactive program, nsh by default, running on a pseudo terminal.
export class Session {
    private output = "";
    private position = 0;
    private dir = tempDir();
    private proc: Bun.Subprocess;

    constructor(env: Record<string, string | undefined>, options: SessionOptions = {}) {
        const decoder = new TextDecoder();
        this.proc = Bun.spawn(options.argv ?? [NSH_BIN], {
            cwd: options.cwd ?? this.dir.path,
            env: {
                PATH: process.env.PATH ?? "/usr/bin:/bin",
                HOME: this.dir.path,
                LANG: "C",
                PS1: PROMPT,
                // Draw the line plain so that tests can match it as typed.
                NO_COLOR: "1",
                ...env,
            },
            terminal: {
                cols: 80,
                rows: 24,
                data: (_terminal, data) => {
                    this.output += decoder.decode(data, { stream: true });
                },
            },
        });
    }

    /// Waits for the text to be printed after what was already waited for.
    /// Returns the output up to the end of the text.
    async waitFor(text: string): Promise<string> {
        const deadline = Date.now() + TIMEOUT_MS;
        while (true) {
            const index = this.output.indexOf(text, this.position);
            if (index >= 0) {
                const start = this.position;
                this.position = index + text.length;
                return this.output.slice(start, this.position);
            }

            if (Date.now() > deadline) {
                const rest = JSON.stringify(this.output.slice(this.position));
                throw new Error(`timed out waiting for ${JSON.stringify(text)} in ${rest}`);
            }

            await Bun.sleep(5);
        }
    }

    /// Types text as is.
    type(text: string) {
        this.proc.terminal!.write(text);
    }

    resize(cols: number, rows: number) {
        this.proc.terminal!.resize(cols, rows);
    }

    kill(signal: NodeJS.Signals) {
        this.proc.kill(signal);
    }

    /// Runs a command line, and returns what was printed before the next
    /// prompt. The line must not span multiple lines.
    async command(line: string): Promise<string> {
        this.type(line + "\r");

        // Skip the echoed line, which ends with the cursor shown again.
        await this.waitFor(line + "\r\x1b[");
        await this.waitFor("\r\n");
        const output = await this.waitFor(PROMPT);
        return stripEscapes(output).replaceAll("\r\n", "\n");
    }

    /// Returns the exit status of the shell.
    exited(): Promise<number> {
        return this.proc.exited;
    }

    async [Symbol.asyncDispose]() {
        this.proc.kill("SIGKILL");
        await this.proc.exited;
        this.proc.terminal!.close();
        this.dir[Symbol.dispose]();
    }
}

/// Removes CSI sequences (colors, cursor movement) and OSC sequences (e.g.
/// the semantic prompt marks).
export function stripEscapes(text: string): string {
    return text.replace(/\x1b\[[0-9;?]*[a-zA-Z]/g, "").replace(/\x1b\][^\x07\x1b]*(\x07|\x1b\\)/g, "");
}

/// Starts an interactive shell and waits for its first prompt. An undefined
/// value unsets the variable.
export async function startSession(
    env: Record<string, string | undefined> = {},
    prompt: string = PROMPT,
): Promise<Session> {
    const session = new Session(env);
    await session.waitFor(prompt);
    return session;
}
