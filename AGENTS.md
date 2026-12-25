This is a POSIX-compatible (with some Bash features) command-line shell in Rust.

## Architecture

`nsh` is one binary crate.

- `lexer.rs`: A pull lexer. Aliases are handled here.
- `parser.rs`: A hand-written recursive descent parser.
- `expand.rs`, `arith.rs`, `pattern.rs`, `glob.rs`: word expansions.
- `eval.rs`, `process.rs`, `redirect.rs`, `signal.rs`, `shell.rs`: execution and shell state.
- `builtins/`: builtin commands.
- `prompt/`: The shell prompt rendering and the line editor. The interactive part.

`nsh-diff/` is a separate binary crate: a less-like diff viewer to stage changes line by line.

- `diff.rs`, `words.rs`: The histogram line diff and the word diff.
- `file.rs`: Which changes are staged, and what the index should have.
- `document.rs`: All files as a list of rows. Finds files and blocks in it.
- `git.rs`: Runs `git`.
- `viewer.rs`, `pane.rs`, `screen.rs`, `scroll.rs`, `stat.rs`, `paint.rs`, `input.rs`, `terminal.rs`: The pager.

## External dependencies

Prefer implementing our own version over adding new dependencies.

## Coding style

Write in a "simple Rust".

- Prefer simple `for` loops over functional programming.
- Avoid closures and combinators like `and_then` and `map`. Write in `match` / `let Some(...) = ... else`.
- Avoid `Result<T, String>`. Define an error properly.
- Do not use top-level anonymous trait imports like `use std::fmt::Write;`. Import the trait by name inside the function instead.
- Do not write fully qualified paths like `std::ffi::OsStr::from_bytes(path)` if it appears more than twice in the file. Just `use ffi::OsStr` (not `from_bytes` it is vague).
- Avoid too deep nested levels.
- Add blank lines properly, like after an if block.
- Add a concise 1-lined code comment per logical code block to explain what it does.
- Add a comment when your intention is not obvious from the code.
- Prefer methods over top-elvel functions.

## Testing

- Unit tests: `cargo test`.
- Black-box tests: `bun test` in `tests/` . Use `expectStdout` for explicit expectations.
- Run everything with `./test.sh`.
