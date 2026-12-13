This is a POSIX-compatible command-line shell in Rust. POSIX.1-2024 Shell Command Language is the reference; Bash extensions come later.

## Architecture

One binary crate (no `lib.rs`, no sub-crates). Dependencies are `nix` and `libc` only: no parser generators.

- `lexer.rs`: pull lexer over a stack of input frames. Alias values are pushed as frames so that they are tokenized as if they were part of the input.
- `parser.rs`: hand-written recursive descent parser. Decides reserved words, assignments, and alias substitution by grammar position. Parses one complete command at a time so that aliases take effect in the next command.
- `expand.rs`, `arith.rs`, `pattern.rs`, `glob.rs`: word expansions.
- `eval.rs`, `process.rs`, `redirect.rs`, `signal.rs`, `shell.rs`: execution and shell state.
- `builtins/`: builtin commands.

## Coding style

Write in a "simple Rust" (see `~/ftl` for reference).

- Prefer simple `for` loops over functional programming.
- Avoid closures and combinators like `and_then` and `map`. Write in `match` / `let Some(...) = ... else`.
- Avoid too deep nested levels.
- Add blank lines properly, like after an if block.
- Add a concise 1-lined code comment per logical code block to explain what it does.
- Add a comment when your intention is not obvious from the code.

## Testing

- Unit tests: `cargo test`.
- Black-box tests: `bun test` in `tests/` (`tests/helpers/shell.ts` runs scripts with `nsh -c`). Use `expectOutput` for explicit expectations and `expectSameAsDash` to compare with dash.
- Run everything with `./test.sh`.
