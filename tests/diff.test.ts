import { describe, expect, test } from "bun:test";

import { chmodSync, readdirSync, rmSync, writeFileSync } from "node:fs";
import path from "node:path";

import { tempDir } from "./helpers/shell";
import { Session, stripEscapes } from "./helpers/terminal";

const NSH_DIFF_BIN = path.resolve(import.meta.dir, "../target/debug/nsh-diff");
const ENTER_SCREEN = "\x1b[?1049h";
const LEAVE_SCREEN = "\x1b[?1049l";

/// A temporary git repository.
class Repo {
    private dir = tempDir();

    constructor(files: Record<string, string>) {
        this.git("init", "-q");
        this.write(files);
        this.git("add", ".");
        this.commit();
    }

    get path(): string {
        return this.dir.path;
    }

    git(...args: string[]): string {
        const result = Bun.spawnSync(["git", ...args], {
            cwd: this.path,
            env: {
                PATH: process.env.PATH ?? "/usr/bin:/bin",
                HOME: this.path,
                GIT_AUTHOR_NAME: "test",
                GIT_AUTHOR_EMAIL: "test@example.com",
                GIT_COMMITTER_NAME: "test",
                GIT_COMMITTER_EMAIL: "test@example.com",
            },
        });
        if (!result.success) {
            throw new Error(`git ${args.join(" ")}: ${result.stderr}`);
        }

        return result.stdout.toString();
    }

    commit() {
        this.git("commit", "-q", "--allow-empty", "-m", "test");
    }

    write(files: Record<string, string>) {
        for (const [name, content] of Object.entries(files)) {
            writeFileSync(path.join(this.path, name), content);
        }
    }

    /// Returns the content of a file in the index.
    staged(name: string): string {
        return this.git("show", `:${name}`);
    }

    /// Runs nsh-diff.
    start(args: string[] = [], env: Record<string, string> = {}): Session {
        return new Session(env, { argv: [NSH_DIFF_BIN, ...args], cwd: this.path });
    }

    /// Types keys one by one, waiting for the message each of them shows.
    async stage(keys: [key: string, message: string][]) {
        await using session = this.start();
        await session.waitFor("Quit");
        for (const [key, message] of keys) {
            session.type(key);
            await session.waitFor(message);
        }

        session.type("q");
        expect(await session.exited()).toBe(0);
    }

    [Symbol.dispose]() {
        this.dir[Symbol.dispose]();
    }
}

describe("staging", () => {
    test("stages and unstages a single line", async () => {
        using repo = new Repo({ f: "a\nb\nc\n" });
        repo.write({ f: "a\nx\ny\nc\n" });

        // The cursor is at `-b` first. Go to `+x`.
        await repo.stage([["js", "Staged 1 change"]]);
        expect(repo.staged("f")).toBe("a\nb\nx\nc\n");

        // The next run knows that it is staged.
        await repo.stage([["js", "Unstaged 1 change"]]);
        expect(repo.staged("f")).toBe("a\nb\nc\n");
        expect(repo.git("diff", "--cached")).toBe("");
    });

    test("stages a block and a file", async () => {
        const lines = Array.from({ length: 30 }, (_, i) => `line ${i}\n`);
        using repo = new Repo({ f: lines.join("") });
        lines[2] = "first\n";
        lines[25] = "second\n";
        repo.write({ f: lines.join("") });

        await repo.stage([["\x1b[1;2BS", "Staged 2 changes"]]);
        expect(repo.staged("f")).toContain("line 2\n");
        expect(repo.staged("f")).toContain("second\n");

        // The block is a part of the file, so the rest is staged.
        await repo.stage([["a", "Staged 2 changes"]]);
        expect(repo.git("diff")).toBe("");

        await repo.stage([["a", "Unstaged 4 changes"]]);
        expect(repo.git("diff", "--cached")).toBe("");
    });

    test("a block ends at an unchanged line", async () => {
        using repo = new Repo({ f: "a\nb\nc\nd\n" });
        repo.write({ f: "x\nb\nc\ny\nz\n" });

        // It is a hunk in git. The cursor may be in the middle of the block.
        await repo.stage([["\x1b[1;2BjS", "Staged 3 changes"]]);
        expect(repo.staged("f")).toBe("a\nb\nc\ny\nz\n");

        await repo.stage([["S", "Staged 2 changes"]]);
        expect(repo.git("diff")).toBe("");
    });

    test("stages one of modified lines in place", async () => {
        using repo = new Repo({ f: "one(1);\ntwo(2);\n" });
        repo.write({ f: "one(9);\ntwo(8);\n" });
        await repo.stage([
            ["s", "Staged 1 change"],
            ["js", "Staged 1 change"],
        ]);
        expect(repo.staged("f")).toBe("one(9);\ntwo(2);\n");
    });

    test("handles new and deleted files", async () => {
        using repo = new Repo({ deleted: "a\nb\n" });
        rmSync(path.join(repo.path, "deleted"));
        repo.write({ "new file": "x\ny\n" });
        repo.git("add", "-N", "new file");

        await repo.stage([
            ["s", "Staged 1 change"],
            ["ns", "Staged 1 change"],
        ]);
        expect(repo.staged("deleted")).toBe("b\n");
        expect(repo.staged("new file")).toBe("x\n");

        await repo.stage([
            ["a", "Staged 1 change"],
            ["a", "Staged 1 change"],
        ]);
        expect(repo.git("status", "--short")).toBe('D  deleted\nA  "new file"\n');

        // The new file is still shown after unstaging it.
        await repo.stage([["na", "Unstaged 2 changes"]]);
        expect(repo.git("status", "--short")).toBe('D  deleted\n A "new file"\n');
    });

    test("stages a mode change apart from lines", async () => {
        using repo = new Repo({ f: "a\n" });
        repo.write({ f: "b\n" });
        chmodSync(path.join(repo.path, "f"), 0o755);
        await repo.stage([["s", "Staged 1 change"]]);
        expect(repo.git("ls-files", "--stage")).toStartWith("100755");
        expect(repo.staged("f")).toBe("a\n");
    });

    test("stages a binary file", async () => {
        using repo = new Repo({ f: "a\0" });
        repo.write({ f: "b\0" });
        await repo.stage([["s", "Staged 1 change"]]);
        expect(repo.git("status", "--short")).toBe("M  f\n");
    });

    test("stages the first commit", async () => {
        using repo = new Repo({});
        repo.git("update-ref", "-d", "HEAD");
        repo.write({ f: "a\nb\n" });
        repo.git("add", "f");
        await repo.stage([["s", "Unstaged 1 change"]]);
        expect(repo.staged("f")).toBe("b\n");
    });

    test("converts newlines like git", async () => {
        // It is not converted because the index has CRLF.
        using repo = new Repo({ crlf: "a\r\nb\r\n" });
        repo.git("config", "core.autocrlf", "input");
        repo.write({ crlf: "a\r\nb\r\nc\r\n" });
        await repo.stage([["a", "Staged 1 change"]]);
        expect(repo.staged("crlf")).toBe("a\r\nb\r\nc\r\n");
        expect(repo.git("status", "--short")).toBe("M  crlf\n");
    });

    test("keeps staged changes which were edited again", async () => {
        using repo = new Repo({ f: "a\nb\n" });
        repo.write({ f: "a\nstaged\n" });
        repo.git("add", "f");
        repo.write({ f: "a\nedited\nnew\n" });
        await repo.stage([["jjs", "Staged 1 change"]]);
        expect(repo.staged("f")).toBe("a\nstaged\nnew\n");
    });

    test("does not overwrite the index changed by others", async () => {
        using repo = new Repo({ f: "a\n" });
        repo.write({ f: "b\n" });
        await using session = repo.start();
        await session.waitFor("Quit");
        repo.git("add", "f");
        session.type("s");
        await session.waitFor("The index was changed by others");
        expect(repo.staged("f")).toBe("b\n");

        // It shows the new state after reloading.
        session.type("R");
        await session.waitFor("2/2 staged");
    });

    test("pathspecs are relative to the current directory", async () => {
        using repo = new Repo({ a: "a\n", b: "b\n" });
        repo.write({ a: "x\n", b: "y\n" });
        await using session = repo.start(["b"]);
        const screen = stripEscapes(await session.waitFor("Quit"));
        expect(screen).toContain(" b  +1 -1");
        expect(screen).not.toContain(" a  +1 -1");
    });

    test("does not leave files in the git directory", async () => {
        using repo = new Repo({ f: "a\n" });
        repo.write({ f: "b\n" });
        await repo.stage([["s", "Staged 1 change"]]);
        const files = readdirSync(path.join(repo.path, ".git"));
        expect(files.filter((name) => name.startsWith("index"))).toEqual(["index"]);
    });
});

describe("file list", () => {
    test("stages files", async () => {
        using repo = new Repo({ a: "a\n", b: "b\n" });
        repo.write({ a: "x\n", b: "y\nz\n" });
        await using session = repo.start();
        await session.waitFor("Quit");
        session.type("\t");
        const screen = stripEscapes(await session.waitFor("Back to diff"));
        expect(screen).toContain("[ ] a | 2 +-");
        expect(screen).toContain("[ ] b | 3 ++-");

        session.type("js");
        await session.waitFor("[+]");
        await session.waitFor("Staged 3 changes");
        expect(repo.git("status", "--short")).toBe(" M a\nM  b\n");

        session.type("s");
        await session.waitFor("Unstaged 3 changes");
        expect(repo.git("status", "--short")).toBe(" M a\n M b\n");
    });

    test("opens a file", async () => {
        using repo = new Repo({ a: "a\n", b: "b\n" });
        repo.write({ a: "x\n", b: "y\n" });
        await using session = repo.start();
        await session.waitFor("Quit");
        session.type("\tj\rs");
        await session.waitFor("Staged 1 change");
        expect(repo.staged("a")).toBe("a\n");
        expect(repo.staged("b")).toBe("");

        // The list starts from the file of the cursor, and shows its state.
        session.type("\t");
        await session.waitFor("[-]");
        session.type("s");
        await session.waitFor("Staged 1 change");
        expect(repo.staged("b")).toBe("y\n");
    });
});

describe("moving", () => {
    /// A repository with changes in the lines 2 and 25 (0-origin) of a file.
    function farChangesRepo(): Repo {
        const lines = Array.from({ length: 60 }, (_, i) => `line ${i}\n`);
        const repo = new Repo({ f: lines.join("") });
        lines[2] = "first\n";
        lines[25] = "second\n";
        repo.write({ f: lines.join("") });
        return repo;
    }

    test("arrow keys only stop at changes", async () => {
        using repo = farChangesRepo();

        // -line 2, +first, -line 25, +second
        await repo.stage([["\x1b[B\x1b[B\x1b[Bs", "Staged 1 change"]]);
        expect(repo.staged("f")).toContain("line 25\nsecond\n");
        expect(repo.staged("f")).toContain("line 2\nline 3\n");

        // Going too far keeps the cursor at the last one.
        await repo.stage([["\x1b[B".repeat(9) + "\x1b[As", "Staged 1 change"]]);
        expect(repo.staged("f")).toContain("line 24\nsecond\nline 26\n");
    });

    test("staging moves to the next change", async () => {
        using repo = new Repo({ a: "1\n2\n3\n", b: "1\n", c: "1\n" });
        repo.write({ a: "x\n2\ny\nz\n", b: "x\n", c: "x\n" });

        // The lines of the first block, the second block, the file `b`, and
        // the first line of `c`.
        await repo.stage([
            ["s", "Staged 1 change"],
            ["s", "Staged 1 change"],
            ["S", "Staged 3 changes"],
            ["a", "Staged 2 changes"],
            ["s", "Staged 1 change"],
        ]);
        expect(repo.git("status", "--short")).toBe("M  a\nM  b\nMM c\n");

        // The same when unstaging.
        await repo.stage([
            ["s", "Unstaged 1 change"],
            ["s", "Unstaged 1 change"],
            ["S", "Unstaged 3 changes"],
            ["a", "Unstaged 2 changes"],
            ["s", "Unstaged 1 change"],
        ]);
        expect(repo.git("diff", "--cached")).toBe("");
    });

    test("skips files", async () => {
        using repo = new Repo({ a: "1\n", b: "1\n", c: "1\n" });
        repo.write({ a: "x\n", b: "x\n", c: "x\n" });
        await repo.stage([
            ["nna", "Staged 2 changes"],
            ["n", "This is the last file"],
            ["Na", "Staged 2 changes"],
        ]);
        expect(repo.git("status", "--short")).toBe(" M a\nM  b\nM  c\n");
    });

    test("skipping a file goes to its first change", async () => {
        // Long enough to have the second file at the top of the screen.
        using repo = new Repo({});
        const lines = Array.from({ length: 60 }, (_, i) => `line ${i}\n`);
        repo.write({ a: lines.join(""), b: lines.join("") });
        repo.git("add", "-N", "a", "b");
        await repo.stage([["ns", "Staged 1 change"]]);
        expect(repo.staged("b")).toBe("line 0\n");

        // The same when opening it from the list.
        await repo.stage([["\tj\rs", "Unstaged 1 change"]]);
        expect(repo.staged("b")).toBe("");
    });

    test("tells there are no more blocks", async () => {
        using repo = new Repo({ f: "a\n" });
        repo.write({ f: "b\n" });
        await repo.stage([
            ["\x1b[1;2B", "This is the last block"],
            ["\x1b[1;2A", "This is the first block"],
        ]);
    });

    test("the cursor is at a change after scrolling", async () => {
        using repo = farChangesRepo();
        await using session = repo.start();
        await session.waitFor("Quit");
        session.resize(80, 12);
        await session.waitFor("Quit");

        // The first block goes out of the screen.
        session.type("\x1b[<65;1;1M".repeat(9) + "s");
        await session.waitFor("Staged 1 change");
        expect(repo.git("diff", "--cached")).toContain("-line 25\n");
    });

    test("Shift and arrow keys jump between blocks", async () => {
        const lines = Array.from({ length: 30 }, (_, i) => `line ${i}\n`);
        using repo = new Repo({ f: lines.join("") });
        lines[2] = "first\n";
        lines[25] = "second\n";
        repo.write({ f: lines.join("") });
        await repo.stage([["\x1b[1;2BS", "Staged 2 changes"]]);
        expect(repo.git("diff", "--cached")).toContain("+second");
        expect(repo.git("diff")).toContain("+first");

        await repo.stage([["\x1b[1;2B\x1b[1;2AS", "Staged 2 changes"]]);
        expect(repo.git("diff")).toBe("");
    });
});

describe("screen", () => {
    test("headers have no checkboxes", async () => {
        using repo = new Repo({ f: "a\n" });
        repo.write({ f: "b\n" });
        await using session = repo.start();
        const screen = stripEscapes(await session.waitFor("Quit"));
        expect(screen.split("[ ]").length - 1).toBe(2);

        // The cursor does not go to them.
        session.type("kks");
        await session.waitFor("Staged 1 change");
        expect(repo.staged("f")).toBe("");
    });

    /// A repository with a new file of 100 lines.
    function longRepo(): Repo {
        const repo = new Repo({});
        const lines = Array.from({ length: 100 }, (_, i) => `line${i}.\n`);
        repo.write({ f: lines.join("") });
        repo.git("add", "-N", "f");
        return repo;
    }

    test("wheel scrolls by a row without redrawing others", async () => {
        using repo = longRepo();
        await using session = repo.start();

        // 22 rows for changes. The first two are headers.
        await session.waitFor("Quit");
        session.type("\x1b[<65;1;1M");
        const output = await session.waitFor("line20.");
        expect(output).toContain("\x1b[?2026h\x1b[1;22r\x1b[1S\x1b[r");
        expect(output).not.toContain("line19.");

        session.type("\x1b[<64;1;1M");
        await session.waitFor("\x1b[1T");
    });

    test("a key after the wheel does not make the screen jump", async () => {
        using repo = longRepo();
        await using session = repo.start();
        await session.waitFor("Quit");
        session.type("\x1b[<65;1;1M".repeat(10));
        await session.waitFor("line29.");
        session.type("j");
        const output = await session.waitFor("staged  15/103");
        expect(output).not.toContain("line30.");
    });

    test("scrolls to the end and back", async () => {
        using repo = longRepo();
        await using session = repo.start();
        await session.waitFor("Quit");
        session.type("G");
        await session.waitFor("line99.");
        session.type("g");
        await session.waitFor("new file");
    });

    test("follows the window size", async () => {
        using repo = longRepo();
        await using session = repo.start();
        await session.waitFor("Quit");
        session.resize(80, 40);
        await session.waitFor("line35.");
    });

    test("draws a line between files", async () => {
        using repo = new Repo({ a: "a\n", b: "b\n" });
        repo.write({ a: "x\n", b: "y\n" });
        await using session = repo.start();
        const screen = stripEscapes(await session.waitFor("Quit"));
        expect(screen.split("─".repeat(80)).length - 1).toBe(1);
    });

    test("highlights changed words", async () => {
        using repo = new Repo({ f: "call(foo);\n" });
        repo.write({ f: "call(bar);\n" });
        await using session = repo.start([], { NO_COLOR: "" });
        await session.waitFor("\x1b[0;31mcall(\x1b[0;7;31mfoo\x1b[0;31m);".slice(7));
        await session.waitFor("call(\x1b[0;7;32mbar\x1b[0;32m);");
    });

    test("escapes control characters in files", async () => {
        using repo = new Repo({ f: "a\n" });
        repo.write({ f: "\x1b]0;title\x07\n" });
        await using session = repo.start();
        await session.waitFor("^[]0;title^G");
    });

    test("restores the terminal", async () => {
        using repo = longRepo();
        for (const quit of ["q", "\x03", "SIGTERM"]) {
            await using session = repo.start();
            await session.waitFor(ENTER_SCREEN);
            await session.waitFor("Quit");
            if (quit === "SIGTERM") {
                session.kill(quit);
            } else {
                session.type(quit);
            }

            const output = await session.waitFor(LEAVE_SCREEN);
            expect(output).toContain("\x1b[?1006l\x1b[?1000l\x1b[?25h");
            expect(await session.exited()).toBe(quit === "SIGTERM" ? 143 : 0);
        }
    });

    test("says there are no changes", async () => {
        using repo = new Repo({ f: "a\n" });
        await using session = repo.start();
        await session.waitFor("No changes");
        expect(await session.exited()).toBe(0);
    });
});
