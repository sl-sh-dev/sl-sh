# Shell spec tests

Cases that check slosh's shell commands against what sh and bash do. The runner is
`slosh/tests/sh-spec.rs`, and its header describes the case format.

```sh
cargo test -p slosh --test sh-spec                  # run the cases with slosh
cargo test -p slosh --test sh-spec -- quoting       # only cases whose "file/name" contains "quoting"
SH_SPEC_SHELL="bash --posix" cargo test -p slosh --test sh-spec   # check the expectations with bash
SH_SPEC_SHELL=dash cargo test -p slosh --test sh-spec             # ... or with dash
# The shell crate's own POSIX shell (no Lisp; `cargo build -p shell --bins` first):
SH_SPEC_SHELL=$PWD/target/debug/shell cargo test -p slosh --test sh-spec
SH_SPEC_UPDATE=1 cargo test -p slosh --test sh-spec # mark new failures, unmark fixed ones
```

- Every case (except in `slosh-only` files) must pass with bash 5 (`bash --posix`) and dash,
  apart from cases marked `## skip:` for one of them. When adding a case, run it with both
  first, so the expected output is what sh really does.
- A case slosh does not pass yet is marked `## slosh-fails: reason`. The reason names the phase
  of `PRs/plans/posix-shell.md` that should fix it. When a change makes a case pass, the run
  fails until the mark is removed (by hand or with `SH_SPEC_UPDATE=1`), so the marks always
  show what works.
- `slosh-mode.test` covers how slosh decides between Lisp and shell commands
  (`doc/src/shell-or-lisp.md`). It runs only with slosh.
