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
- **A trap doesn't run while the interactive shell waits at its prompt**: it
  runs when the next line has been read. A trapped signal while a command
  runs, or while a script waits for more of its input (a pipe, a FIFO), runs
  it at once; bash and dash run that one only once the next command has been
  read, before it runs. **Open** (the prompt); **by design** (a script).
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
- A CHLD trap runs once for the children that end while it runs, not once
  per child as in bash. **Minor.**
- `command -v ./foo` prints an absolute path, as POSIX says (bash and dash
  print `./foo`). **By design.**
- `continue 1 2` and `return` outside a function are status 2, as bash.
  **By design.**
- An expansion error (`${x?}`, `$((1/0))`, `set -u`) is status 2, and a
  non-interactive shell exits with it, as in dash. So is an assignment to a
  readonly variable with no command, before a special built-in, or as a
  `for` variable. bash `--posix` gives 127 at the top and 1 in a subshell
  for all of these; POSIX asks for 1 to 125. Other errors that end a
  script stay 1, as in bash (dash: 2). **By decision.**
- `printf` with a `*` width or precision out of int's range is an error, as
  bash (dash wraps it). `printf %d "'é"` is the first byte (195), as dash.
  **By design.**
- `umask -S 077` sets the mask and prints nothing (dash; bash prints it).
  `pwd extra` is an error (both ignore it); `cd a b` is status 1 (bash: 2).
  **Minor.**
- `cd ..` from a directory that was removed fails, as bash does; dash goes
  on. **By design.**
- `$0` in a Lisp script, and in `(sh "echo $0")` from it, is the full
  argv[0] (was `slosh`). **Minor.**
- A syntax error inside backquotes is found when the script is parsed, so
  it ends a script even in a branch that doesn't run (bash and dash find it
  when the substitution runs). `$(...)` behaves the same in all three.
  **Open**: it needs backquote text kept unparsed until it runs.
- bash's `${x//a/b}`, `${x:0:1}`, `${!x}` and arrays are not supported. A
  `${...}` the shell doesn't know is a "bad substitution" error when it is
  expanded (as in dash), so a script can keep them in code only bash runs.
  **By design.**
- `!` must be followed by a pipeline: `! ;` and `true | ! false` are syntax
  errors, as in dash (bash takes a lone `!` as false). `! ! cmd` is `cmd`,
  as in bash (dash: an error). **By design.**
- `exit 1 2` and `shift 1 2` warn ("too many arguments") and the rest of
  the line runs; bash `--posix` drops the rest of that line, dash exits.
  `unalias` with no operands is status 0 (dash; bash: 2). **Minor.**
- Brace expansion (not in POSIX) has no `{01..03}` zero padding or
  `{a..e..2}` step, and a word that would expand to more than about a
  million words, or 64 MiB of text, stays as it is (counted before any
  word is made). Braces nested thousands deep are an error ("nesting too
  deep"; bash runs out of stack). **By design.**
- The order of expansion before a program and before a built-in differs:
  for a program, redirection targets are expanded before the assignments
  (as dash); for a built-in, after them (as bash). It only shows when both
  have side effects (`x=$((i+=1)) true > g$((i+=10))`). **Minor.**
- `slosh -i script` ends at a syntax error, as bash does with a script; the
  `shell` binary's `sh -i script` goes on after that line, as dash.
  **Minor.**
- The line number in the "here-document delimited by end-of-file" warning
  is not always the last line (bash's). In `-c` text without a final
  newline, an unquoted here-document whose last line is `E\` gets `E` in its
  body; bash and dash keep `E\`. **Open**, cosmetic.
- `$PWD`/`pwd` corner cases that Oils tests (`unset PWD; pwd`, lying about
  `PWD` before any `cd`) differ from bash and dash. **Open**, minor.
- `getopts` with `OPTIND` reused across different option strings, `kill -l
  10 TERM`, case-insensitive signal names, and `hash` printing its cache
  differ from bash. **Open**, minor.

## Limitations

- **Variable values are Rust strings**: a non-UTF-8 byte (from
  `$(printf '\377')`, `$'\377'`, or a Latin-1 file name in `for f in *`)
  becomes U+FFFD. A glob used directly as arguments (`rm caf*`) keeps the
  file names as they are.
- **A NUL in `$(...)` output** is an error when assigned (bash drops it
  with a warning).
- **Whether SIGPIPE was ignored when slosh started** is recorded by an
  initializer that runs before the Rust runtime ignores it (`record_sigpipe`).
  That only works on Linux, Android, FreeBSD and Apple platforms; elsewhere
  slosh can't tell, and a SIGPIPE ignored by its parent isn't kept ignored
  for its commands.
- **Real-time signals** (`RTMIN+n`) exist only on Linux.
- **fds 0, 1 and 2 closed when the shell starts** are opened on `/dev/null`
  by the Rust runtime before the shell's code runs, so the shell can't tell
  they were closed. `shell -c 'echo hi' >&-` succeeds, writing nothing
  (bash and dash: a write error, status 1), and `read` with stdin closed
  sees end of file, not an error. **By decision**: harmless, and changing it
  would mean replacing the runtime's start-up.
- **The shell's own fds are at 255 and up** (the script being read, the
  wake pipe for signals), as in bash. A script that closes or reuses them
  (`exec 256>file`) can break the shell; a high fd for `read -u` (1024 and
  up) can't be watched, so a signal can wait for input there. Under an fd
  limit below 256, they take the highest free fds under it (the wake pipe
  none if those are below 64).
- **Copies of fds a redirection replaces are kept at 10 and up** while the
  command runs, so a script using fds 10 and up inside a redirected group
  (`{ exec 10>f; ...; } 3>/dev/null`) can collide with them. POSIX only
  promises fds 0 to 9; bash is also odd here.
- **One kind of long command read a line at a time is parsed again for
  each line** (a script on a pipe), from where it starts, so a very long
  one is slow (quadratic): text after a `((` or `$((` that is read as
  commands because a `'` in it never ends as arithmetic (`x=$((echo 'a' &&`
  and many lines after it): a later `))` could still make it arithmetic.
  Other long commands (quotes, continued lines, functions, `case` arms,
  `elif`s, `&&`, `||` and `|` chains, also in `(...)` and `$(...)`,
  arithmetic) and here-documents are linear, as are script files, `-c`
  text and a script on stdin from a file. Parsing is slower than bash's: a
  long compound command in a script is parsed about twice, at about 0.06 s
  per MB in all in a release build (bash about 0.04 s, dash 0.015 s).
- **A trap that runs a built-in while another built-in waits** (`fg`,
  `wait`) clears a write error the outer one had recorded, so it doesn't
  report it. **Open**, edge case.
- **In a script, finished background jobs stay on the jobs list** until
  `wait` or `jobs` reports them, as in bash and dash (POSIX: `wait` must
  still give their statuses); an interactive shell drops them once it has
  reported them at the prompt. Starting a job scans the list, so a script
  that starts thousands of jobs without `wait` slows down, as bash does
  (8000 jobs: 2.2 s of CPU in a debug build; bash 2.7 s, dash 0.5 s).
- **`read` from a pipe or terminal is slower with a trap set** (or at an
  interactive prompt): it checks for signals before each byte, about 40%
  slower for `while read` over a pipe.

## Repository (also on `main`)

- CI's fmt and clippy checks failed on `main` with rustc 1.100 (new
  rustfmt and clippy rules); fixed at the bottom of the stack
  (`liner-modernize-2024`). Every branch of the stack passes them.
- Cargo warns that `bridge_macros` doesn't use its `slvm` dependency (a
  cargo lint, not a CI failure).
- The build scripts run `git`, so building a source tree without `.git`
  (a `git archive` copy) panics.
