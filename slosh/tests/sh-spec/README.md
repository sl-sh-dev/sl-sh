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
# How the script reaches the shell: -c (the default), a file, or stdin (three different readers):
SH_SPEC_MODE=file cargo test -p slosh --test sh-spec
SH_SPEC_MODE=stdin SH_SPEC_SHELL=$PWD/target/debug/shell cargo test -p slosh --test sh-spec
```

CI runs the cases with slosh in all three modes and with the `shell` binary in all three.

- Every case (except in `slosh-only` files) must pass with bash 5 (`bash --posix`) and dash,
  apart from cases marked `## skip:` for one of them. When adding a case, run it with both
  first, so the expected output is what sh really does.
- A case slosh does not pass yet is marked `## slosh-fails: reason`. The reason names the phase
  of `PRs/plans/posix-shell.md` that should fix it. When a change makes a case pass, the run
  fails until the mark is removed (by hand or with `SH_SPEC_UPDATE=1`), so the marks always
  show what works.
- `slosh-mode.test` covers how slosh decides between Lisp and shell commands
  (`doc/src/shell-or-lisp.md`). It runs only with slosh.
- A case that depends on how the script arrives (it reads or closes stdin, or prints `$-`)
  lists the modes it can't run in with `## skip-mode:`; `## skip: bash:file` skips one shell
  in one mode.
- `messages.test` checks the first line of stderr (`## our-stderr:`) for slosh and `shell`, so
  a change to an error message is seen.
- `review4-*.test` are the differential tables of the fourth review of the `shell` crate,
  converted once (the tables themselves are not in the repository): the cases where `shell`
  agrees with bash or dash, with platform-dependent ones (signal numbers, `/dev/fd`, `wc`'s
  padding...) left out.
