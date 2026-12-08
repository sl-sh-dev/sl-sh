# Known issues

What is left over in slosh's shell (the `shell` crate, slosh's POSIX mode and
the `shell` binary) after Phase 6: known differences from POSIX sh, bash and
dash, things not done yet, and limitations. Each item says whether it is by
design, a limitation, or open.

## Test suites

- **sh-spec** (`slosh/tests/sh-spec`): every case passes on slosh, the `shell`
  binary, `bash --posix` and dash, except one marked `slosh-fails`:
  `(exit 5)` in a script is valid Lisp, so slosh in its default (Lisp-first)
  mode runs it as Lisp, not as a subshell. **By design** (see
  `doc/src/shell-vs-lisp.md`); in POSIX mode it is a subshell.
- **yash POSIX tests** (`*-p.tst`): 5978 pass, 40 fail. dash, for scale,
  fails 692 of them.
  - 13 "function cannot override special built-in" (`break`, `eval`,
    `exit`, `export`, `set`, `trap` ...): slosh follows bash, where defining
    such a function is an error that ends a script. **By design.**
  - 15 alias cases: an alias for a reserved word, `(`, `)`, `|` or `in` in
    the middle of `for`/`case` or a function definition, an alias ending in
    a blank, aliases inside `$(...)`. **Open**, low value: scripts rarely do
    this, and bash and dash fail several of these too.
  - 12 others, listed below under "Not done" and "Differences".
- **Oils spec** (61 POSIX-relevant files): 1384 of 1448 pass. Most of the 64
  failures are bash-only features (arrays, `declare`/`typeset`, `wait -n`,
  `ulimit`, `printf %q`, `shopt`, locale handling) or Oils' own extensions.
  19 are cases where bash and dash agree with each other and slosh doesn't;
  the ones that matter are under "Differences".

## Not done

- **POSIX 2024 "intrinsic utilities"**: `PATH= echo` should fail because
  `echo` isn't intrinsic, and `command -v echo` should print a path. dash
  and bash don't do this either. **Open**, low value.
- **Aliases inside `$(...)` are not line-wise**: `$(alias x=y⏎x)` doesn't use
  the alias on the next line. It needs the command substitution's text
  parsed when it runs. **Open.**
- **A trap on EXIT in a background job** (`trap ... EXIT >/dev/null &`)
  doesn't behave as in yash's test. **Open.**
- **The slosh REPL parses a pasted block as one unit**: an alias defined on
  one pasted line isn't used on the next, and a syntax error anywhere in it
  runs none of it. The `shell` binary runs pasted text one command line at
  a time. Changing the REPL touches its Lisp path. **Open.**
- **`!` in `$PS1`** counts commands from 1, not from the history number.
  **Open**, cosmetic.
- **Completion and colouring that know POSIX keywords**, and Lisp access to
  shell variables and functions: Phase 6e, not started.

## Differences from bash and dash (chosen or minor)

- `echo` and `printf` follow dash: `echo` always does backslash escapes and
  takes only `-n` (`echo -e x` prints `-e x`); `printf` takes no options
  (`printf -v` is an error). **By design.**
- `read` ends (with 128 plus the signal, and the trap runs) for a trapped
  signal or Ctrl-C that came after it started, even before it blocked, for
  example while its arguments were expanded. bash and dash only see such a
  signal once input comes. **By design** (it is how the signal window is
  closed: the shell's handlers write to a pipe that `read` and `wait` watch).
- `command -v ./foo` prints an absolute path, as POSIX says (bash and dash
  print `./foo`). **By design.**
- `continue 1 2` and `return` outside a function are status 2, as bash.
  **By design.**
- `printf` with a `*` width or precision out of int's range is an error, as
  bash (dash wraps it). `printf %d "'é"` is the first byte (195), as dash.
  **By design.**
- `umask -S 077` sets the mask and prints nothing (dash; bash prints it).
  `pwd extra` is an error (both ignore it); `cd a b` is status 1 (bash: 2).
  **Minor.**
- `cd ..` from a directory that was removed fails, as bash does; dash goes
  on. **By design.**
- `set -o emacs` is accepted but slosh's own line editor always uses vi keys
  (the `shell` binary switches). **Open.**
- `$0` in a Lisp script, and in `(sh "echo $0")` from it, is the full
  argv[0] (was `slosh`). **Minor.**
- `$PWD`/`pwd` corner cases that Oils tests (`unset PWD; pwd`, lying about
  `PWD` before any `cd`) differ from bash and dash. **Open**, minor.
- `getopts` with `OPTIND` reused across different option strings, `kill -l
  10 TERM`, case-insensitive signal names, and `hash` printing its cache
  differ from bash. **Open**, minor.

## Limitations

- **Variable values are Rust strings**: a non-UTF-8 byte (from
  `$(printf '\377')`, or `$'\377'`) becomes U+FFFD.
- **A NUL in `$(...)` output** is an error when assigned (bash drops it
  with a warning).
- **Whether SIGPIPE was ignored when slosh started** is recorded by an
  initializer that runs before the Rust runtime ignores it (`record_sigpipe`).
  That only works on Linux, Android, FreeBSD and Apple platforms; elsewhere
  slosh can't tell, and a SIGPIPE ignored by its parent isn't kept ignored
  for its commands.
- **Real-time signals** (`RTMIN+n`) exist only on Linux.
- **The shell's own fds are at 255 and up** (the script being read, the
  wake pipe for signals), as in bash. A script that closes or reuses them
  (`exec 256>file`) can break the shell; a high fd for `read -u` (1024 and
  up) can't be watched, so a signal can wait for input there.
- **Long multi-line commands read from stdin** (other than here-documents)
  are still parsed again for each line, so a very long function piped into
  the shell is slow (quadratic). Here-documents and `-c` text are linear.
- **The slosh debugger** (after a Lisp error at the interactive prompt)
  writes its history to `./history_debug` in the current directory.

## Repository (also on `main`)

- CI's fmt and clippy checks failed on `main` with rustc 1.100 (new
  rustfmt and clippy rules); fixed at the bottom of the stack
  (`liner-modernize-2024`). Every branch of the stack passes them.
- Cargo warns that `bridge_macros` doesn't use its `slvm` dependency (a
  cargo lint, not a CI failure).
- The build scripts run `git`, so building a source tree without `.git`
  (a `git archive` copy) panics.
