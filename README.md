nsh
====

A command-line shell that focuses on productivity and swiftness featuring:

- A POSIX compliant interactive shell with some Bash extensions.
- Tab completions and syntax highlighting.
- Bash completion support.
- Builtin zero configration features.
- Written in Rust :crab:

Installation
------------

```
$ cargo install nsh
```

nsh-diff
--------

A `less`-like diff viewer, and an alternative to `git add -p`: move to a line and press <kbd>s</kbd> to stage or unstage it, or <kbd>S</kbd> for the whole block of changed lines. <kbd>n</kbd> skips the file, and <kbd>Tab</kbd> shows the list of files.

```
$ cargo install --path nsh-diff
$ nsh-diff [pathspec...]
```

Why create a new shell?
-----------------------

Bash is the best for executing shell scripts but its interactive mode is not satisfactory. I am
a zsh user for the last decade but I don't need *customizability* and got tired of making my zshrc
faster. Fish is really neat but I prefer old-fashioned, traditional, and ergonomic shell syntax.

Contributing
------------

Report bugs or suggest new features on [GitHub issues](https://github.com/nuta/nsh/issues).

License
-------
MIT or Apache-2.0. Choose whichever you prefer.
