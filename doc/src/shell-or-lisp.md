# Shell or Lisp: how slosh reads a line

At the prompt, slosh runs both shell commands and Lisp. The aim is for shell commands to work
as they do in sh or bash, while anything starting with `(` is Lisp.

## The rule

- A line whose first non-blank character is `(` is **Lisp**.
- Any other line is a **shell command**, including a line that starts with `$(`.
- One exception: if a `(` line does not read and compile as Lisp, but is a complete shell
  command, it runs as a shell command. So a pasted subshell such as `(cd src && make)` works.
  A form that uses a special form (`if`, `def`, `let`, `car`, `+`...) or a macro (`defn`,
  `when`...) anywhere is always Lisp: no shell command looks like that.
- A line that starts with bash's arithmetic command, `(( expression ))`, is a **shell
  command**: `((n > 3)) && echo big`, and `((1 +))` (to show the arithmetic error). Two
  kinds stay **Lisp**:
  - a line that is only `((f))` or `((f args))`, where `f` names a Lisp function and is no
    shell variable: `((make-counter))` calls what `(make-counter)` returns, and so does
    `((make-adder 5))`. With arguments the text must also not be valid arithmetic
    (`((f + 1))` is arithmetic). `((verbose))`, `((max))` (with `max` set in the shell) and
    `((f)) && echo yes` are arithmetic;
  - text that is not valid arithmetic and has parentheses of its own, such as
    `((fn () (prn "hi")))`. `((fn (x) (* x 2)) 21)` is no arithmetic command at all.

```
λ > (prn (+ 1 2))           ; Lisp
3
λ > ls -l | wc -l           ; shell
λ > (cd /tmp && pwd)        ; not valid Lisp, so it runs as a shell subshell
/tmp
λ > $(echo echo) hi         ; shell: command substitution
hi
```

The same rule is used everywhere slosh reads input:

- the interactive prompt,
- `slosh -c '...'`,
- input that is not a terminal (`slosh < file`, `cmd | slosh`),
- the Enter key (which runs the line or starts a new line),
- tab completion, and
- syntax colouring (the `input-mode` function returns `:lisp` or `:posix` for some text).

## Forcing one or the other

- **Lisp:** wrap the form in `do`. A `(do ...)` line is always Lisp, and a mistake in it is
  reported as a Lisp error:

  ```
  λ > (do (car))
  Compile error, line 1: [compile]: takes one argument, got 0
  ```

- **Shell:** start the line with something other than `(`. For example, use `true; (cd /tmp)`
  for a subshell `cd` (which leaves slosh's own directory alone), or `{ (cd /tmp); }`.

## Gotchas

**A subshell that is also valid Lisp runs as Lisp.** For example, `(exit 3)` is the Lisp
`exit`, so it exits slosh instead of a subshell. And `(cd /tmp)` is the Lisp `cd`, which
changes slosh's own directory, where a sh subshell would leave it alone. Lisp functions that
share a name with a shell command are the usual cause: `exit`, `cd`, and anything your
`init.slosh` defines.

**A mistyped Lisp call runs as a shell command.** `(prnn 1)` is not valid Lisp (there is no
`prnn`), so slosh runs it as a subshell, and the shell reports `prnn: command not found`. When
that happens (status 127), slosh also prints the Lisp error, so you can see that the line was
meant to be Lisp:

```
λ > (prnn 1)
slosh: prnn: command not found
slosh: this ran as a shell command because it is not valid Lisp: Compile error: ...
```

**Only reading and names decide.** A `(` line falls back to the shell when it does not read
as Lisp, or when it calls something that is not defined (and uses no special form or macro).
Any other mistake, such as the wrong number of arguments or `(car 1)`, is a Lisp error. Use
`(do ...)` to see the Lisp error for a line that ran as a shell command.

**Only the first form decides.** For `(prn 1) (nosuch)`, slosh compiles `(prn 1)`, sees valid
Lisp, and runs the whole line as Lisp. The error from `(nosuch)` is then a Lisp error.

**Deciding runs nothing.** To decide, slosh reads the line and, for a form made only of
function calls, compiles it (without running it). A form with a macro or special form is not
compiled, so macro code (and `load` or `comp-time`) runs only when the line runs, not while
slosh decides or while syntax colouring checks the line as you type.

**A Lisp comment that contains `)`.** `(defn f (x) ; returns x)` looks like a complete
subshell (`;` ends a shell command but starts a Lisp comment). Enter continues the line because
`defn` is not a command. A `(` line counts as a complete shell command only if its first word
is a built-in or a program on `PATH`.

**A subshell with an open quote is Lisp.** `(echo it's)` is balanced Lisp, so Enter runs it.
It is not valid Lisp, but it is not a complete shell command either (the `'` is not closed).
So slosh reports the Lisp error.

## The shell language

Shell commands follow POSIX sh, with a few bash extensions:

- **Quoting:** `'...'` keeps everything. In `"..."`, `$` and backquotes expand, and a
  backslash escapes only `$`, `` ` ``, `"`, `\` and newline, so `"\n"` is a backslash and an
  `n`. Use `$'\n'` for a newline (bash's `$'...'` escapes).
- **Variables** expand when the command runs, so `x=1; echo $x` prints 1. `NAME=value cmd`
  sets `NAME` only for `cmd` (in order: `a=1 b=$a cmd` gives `b` 1). `$?`, `$$`, `$!`, `$0`, `$#`, `$PPID` and `${...}` (`:-`, `:=`,
  `:?`, `:+`, `#`, `##`, `%`, `%%`, `${#x}`) work as in sh.
- **Unquoted `$x` and `$(...)`** are split into words (on `$IFS`) and globbed, as in sh. Quote
  them to keep the value as one word: `"$x"`.
- **Redirections:** `<<` starts a here-document and `<<<` is a here string. `&>` and `&>>` send
  stdout and stderr to a file. A built-in's redirections last only while it runs, and
  built-ins work in pipes (`export -p | grep HOME`). A built-in that can't write its output
  (`echo hi >/dev/full`) says so and fails; a closed pipe just ends it.
- **Lists:** `&` puts the whole `a && b` list in the background, `!` negates a pipeline's
  status (`! ! cmd` is `cmd`), and `#` starts a comment.
- **Brace expansion** as in bash: `a{b,c}` and `{1..3}`.
- **Aliases** are replaced by their text when a line is read, so an alias can hold a pipe or
  a list (`alias up='tr a-z A-Z | cat'`). An alias defined on a line takes effect on the next.
- **Compound commands** as in sh: `{ ...; }` (runs in the shell, so `{ x=1; }` sets `x`),
  `( ... )`, `if ... then ... elif ... else ... fi`, `while` and `until ... do ... done`,
  `for x in words; do ... done` (`for x; do` loops over the arguments), `case word in pat|pat)
  ... ;; esac`, and `break [n]` and `continue [n]`. Each can be redirected or piped as a whole
  (`for f in *; do echo $f; done | sort`). At the prompt, Enter inside an unfinished one starts
  a new line, and Ctrl-C stops a whole loop.
- **`break` and `continue` in a subshell inside a loop** (`( ... )`, or a pipeline element,
  which also runs in a subshell) act as in dash: they end the subshell, and the loop
  outside goes on. So `for i in 1 2; do (break; echo no); echo $i; done` prints 1 and 2.
  bash ignores them there (the subshell is not in a loop of its own) and prints `no` too.
  POSIX leaves this unspecified.
- **Arithmetic:** `$((...))` as in sh: C's integer operators on 64-bit numbers (they wrap),
  variables with or without `$` (unset is 0), assignments (`$((x += 2))`), `?:`, and hex and
  octal constants (`0x1f`, `010`). bash's extras work too: `++`, `--`, `**`, `,`, `base#n`,
  a variable holding an expression, the `((...))` command (status 0 if the value is not 0)
  and the `for ((i = 0; i < n; i++))` loop.
- **Functions:** `name() { ...; }` (any compound command as the body, with redirections
  after it), and bash's `function name { ...; }`. A function runs in the shell with its
  arguments as `$1`...; `return [n]` leaves it and `local x[=value]` makes a variable local
  to the call (without a value it starts unset, as in bash), and `local -` the options. `break` in a function doesn't
  leave a loop in the caller. `unset -f name` removes one. A POSIX special built-in
  (`exit`, `set`, `eval`...) can't be redefined, as in bash's POSIX mode. `builtin cd`
  runs the built-in from a function named `cd`. Recursion goes as deep as the stack allows
  (thousands of calls): past that, or 10000 calls, it is an error that stops the command,
  where bash crashes. Text nested too deep to parse is a syntax error.
- **Script built-ins:** `set -- args` (and `set args`) sets the positional parameters, and
  `set` alone lists the variables; `shift [n]`; `eval`; `. file [args]` and `source`
  (a name without `/` is looked for on `PATH`, then in the current directory; `return`
  leaves the file); `exec` (with a command it replaces the shell, without one its
  redirections stay; the fds the shell itself uses, such as the line editor's terminal,
  can't be replaced); `command name` (skips functions), `command -v`/`-V`, and `type`
  (`-a`, `-t`, `-p`, `-P`).
- **`read [-r] [-p prompt] [-d delim] [-u fd] [name...]`** splits a line on `$IFS` as sh
  (the last name gets the rest; `REPLY` without names). `readonly`, `getopts`, and `test`/`[`
  are built-ins too (`test` has bash's `==`, `<`, `>`, `-nt`, `-ot`, `-ef` and `-v`).
- **Errors that end a script** (POSIX 2.8.1, as bash): an expansion error (`${x?}`,
  `$((1/0))`), an assignment to a readonly variable (alone or before a special built-in), and
  a special built-in's error (`export 1x`, a missing `.` file, a syntax error in `eval`,
  `return` outside a function, `shift abc` or another count that isn't a number, a
  redirection error on one, `exec 3</nosuch` included), and a readonly `for` variable. They
  end a script, `-c` text or piped input, or a subshell or `$(...)` (only that); `!` doesn't
  make them a success. At the prompt, an expansion or assignment error stops the rest of the
  line and a special built-in's error doesn't. These don't end anything: a command that isn't
  found, a redirection error on another command, `cd` failing, errors under `command`, a count
  out of range (`shift 3` past the end, `break 0`), too many arguments (`return 1 2`), a
  syntax error in a `.` file (the file's lines before it run; the `.` is status 2), and
  arithmetic errors in `(( ))`. A Lisp `(sh ...)` call only fails.
- **Line numbers:** `$LINENO` is the line of the command running, counted in its script (in
  a function, in the file that defines it; in `eval`, from the `eval`'s line). In a script,
  `-c` text or piped input, error messages say where, as bash: `./s: line 3: foo: command
  not found` (for `-c`, its `$0`: `slosh: line 3: ...` without one). A `.` file's errors,
  and those of a function defined in one, name the file and its line. At the prompt messages
  start with `slosh:`, and `$LINENO` counts the lines typed.
- **Options** (`set -u`, `set +u`, `set -o nounset`, `set -o` to list them, `set +o` as
  commands, `$-` for the letters on): `-a` (export what is set), `-C` (`>` doesn't overwrite
  a file, `>|` does), `-f` (no pathname expansion), `-n` (read, don't run; ignored at the
  prompt), `-u` (an unset parameter is an error, as `${x?}`), `-v` (write input as it is
  read), `-x` (write each command after `$PS4`, as bash shows it), `-e` (exit when a command
  fails; not in a condition, a `&&` or `||` list but its last command, under `!`, or anything
  run from those; a compound command other than `( )` only fails through its commands; `$(...)`
  and subshells have it too, as bash), `-o pipefail` (a pipeline's status is that of its last
  command that failed). `-e` applies to Lisp's `(sh ...)` too: a command failing there exits
  slosh, as `exit` there does. `-o ignoreeof` makes Ctrl-D at the prompt
  say to use `exit` (after ten in a row, the next exits), and `-m` turns job control on and off (in a
  script too, as bash: each job then gets its own process group and a foreground one the
  terminal, whose settings stay as a job that exits left them (`stty`), and are put back
  after one a signal killed or stopped; without a terminal it stays off, as dash, and in
  the background the shell first waits to be in the foreground, as bash and dash; `-m` and
  `+m` on the command line of an interactive shell apply after it takes the terminal). With
  job control at the prompt, `exit` or Ctrl-D with stopped jobs only says so the first time,
  as bash. A command a signal killed (other than SIGINT and SIGPIPE) is reported, as dash
  (`Killed: 9`). `-o vi` and `-o emacs` choose
  the line editor's keys (slosh starts with vi keys, the `shell` binary with emacs keys).
  `-b`, `-h` and `-o nolog` are accepted and shown, and change nothing.
- **`trap 'command' INT TERM ...`** runs command when the shell gets one of the signals (a
  name, with or without `SIG`, in any case, or a number), and `trap 'command' EXIT` (or `0`)
  when it exits: `exit`, `set -e`, the end of a script, `-c` text or piped input, a syntax
  error that ends a script, Ctrl-D at the prompt, a Lisp script's end, Lisp's `(exit)`. A
  subshell runs its own EXIT trap; `exit` or `return` without a status in a trap use `$?`
  from before it, and `set -e` applies in it wherever the signal came. `trap '' SIG` ignores the signal (in the
  commands slosh starts too; CHLD only there, so the shell still gets its children's
  statuses), `trap - SIG` (or `trap SIG`, or a number first) puts back what
  it did before. `trap` lists the traps as commands (in `$(trap)`, the shell's, as bash),
  `trap -p [SIG...]` too, and `trap -l` lists the signals. A command runs after the command
  that was running when the signal came (a foreground program, at the prompt before the line
  typed; while a script waits for piped input, at once, where bash and dash wait for the next
  command; an error in it that ends a script ends it there), with `$?` kept; `wait` and `read` are interrupted by it (status 128 plus the
  signal; not `read` by CHLD), even one that came just before they blocked (bash's and
  dash's `read` see that one only once input comes). With an INT trap, Ctrl-C runs it and the line goes on (as
  bash), Ctrl-C while typing at the prompt too. A CHLD trap doesn't run again for its own
  commands' ends. Subshells and the commands slosh starts get the signal's default action, as sh.
  KILL and STOP can't be trapped (not an error); a signal ignored when a script started stays
  ignored.

## Scripts, `-c` and piped input

- **`slosh -c`:** the text is read one unit at a time. A unit is a complete Lisp form or a
  complete shell command (lines continued with `\`, a trailing `|`, `&&` or `||`, an open
  quote, a here-document, or an unfinished `if`, loop, `case` or `{` join the next lines). Each unit runs as Lisp or as a shell command. So Lisp and shell
  lines can be mixed:

  ```sh
  slosh -c '(def n 3)
  echo shell
  (prn (* n 2))'
  ```

  `-c` loads the core Lisp library but not `init.slosh` (as `sh -c` reads no startup file).
  `-i` loads `init.slosh` too. As in sh, the operands after the text are `$0`, `$1` ...:
  `slosh -c 'echo $1' name a` prints `a`.
- **Piped input** (`slosh < file`, `cmd | slosh`, `slosh -s`): read the same way, also without
  `init.slosh` unless `-i` is given. As in sh, a command in the script that reads stdin gets
  the rest of the script (`slosh < file` moves the file offset back after each unit, and a pipe
  is read one byte at a time). `-s`'s operands are `$1` ...
- **`--posix` and `--lisp`** make `-c`'s text, piped input or a script all shell commands
  (a line starting with `(` is a subshell) or all Lisp.
- **Options** work as in sh, so other programs can start slosh as they start sh or bash:
  `-c` (or `+c`), `-i` (`+i`), `-l`/`--login`, `-s`, combined (`-lc`, `-ilc`) or after `-c`
  (`slosh -c -l 'cmd'`), `-` or `--` to end them, and a login shell from a program name
  starting with `-`. `set`'s options can be given too (`slosh -eu script`, `-o pipefail`,
  `+x`, `-v`, `-h`); `-o` or `+o` alone lists them. The version and help are `--version`
  and `--help`.
- **`-i` without a terminal** (`cmd | slosh -i`) is an interactive shell that reads its
  commands from stdin: an error doesn't end it, SIGINT, SIGTERM and SIGQUIT don't kill it,
  and in POSIX-first mode it writes `$PS1` and `$PS2` to stderr before each line, as `sh -i`.
- **The last command of `-c`'s text, of a `$(...)` or of a subshell replaces the shell**
  instead of being forked, as in bash and dash (`slosh -c 'cmd'` is one process). Not when a
  trap is set: it still has to run.
- **SIGPIPE** ends a shell that writes to a pipe nobody reads, as it does sh (`slosh -c 'while
  :; do umask; done' | head -1` stops), unless it was ignored when slosh started. Not the
  Lisp REPL or Lisp scripts, where a closed pipe is an error to handle.
- **`$PATH`**, if slosh starts without one, is set to the usual places.
- **Lisp results are printed.** In both cases, a Lisp form that returns a value other than
  `nil` prints it, as at the prompt.
- **The exit status** is that of the last shell command. A Lisp form that works leaves the
  status alone, and a Lisp error sets it to 1.
- **Script files** (`slosh script [args]`) are Lisp unless `--posix` is given, the `#!` line
  names a POSIX shell (`#!/bin/sh`, `#!/usr/bin/env bash`; also `sh`, `dash`, `ksh`, `mksh`,
  `ash`, `yash`, `posh`) or `slosh --posix`, or the name ends in `.sh`. The `#!` line is only
  looked at in a file that can be read twice: a script from a pipe (`/dev/stdin`, `<(...)`)
  needs `--posix`. A POSIX script runs as sh runs one: one command line at a time, read as
  it goes (a syntax error ends it after the lines before it; an alias defined on a line is
  there for the next), without `init.slosh`, with `$0` its name and its operands `$1` ...; a
  missing script is status 127, a directory 126. As in sh, the end of the script ends an
  unfinished here-document (with a warning), and a `\` at the very end is itself. Lisp
  scripts load `init.slosh` first, as before. A login shell (`-l`) reads `/etc/profile` and
  `~/.profile` before a POSIX script, and `-i` the file `$ENV` names, as sh.
- **POSIX-first mode.** Started as `sh` (a link named `sh`, or `-sh` for a login shell), or
  with `--posix` and no script, slosh is a POSIX shell first:
  - No `init.slosh`. A login shell reads `/etc/profile` then `~/.profile`, and an
    interactive one the file `$ENV` names (after parameter expansion), as sh.
  - The prompt is `$PS1` (expanded; default `$ `, `# ` for root; a `!` in it is the history
    number, `!!` a `!`). Every line typed is a shell command, so `(` starts a subshell. The
    editor has no continuation prompt (`$PS2`) yet: liner indents the lines that follow.
  - `-c`'s text and piped input are shell commands.
  - Lisp scripts still run as Lisp (a `#!` line naming slosh, or a name ending in `.slosh`);
    any other script is POSIX.
- **`(sh-source "file" arg ...)`** runs a POSIX shell file from Lisp in this shell, as `.`
  does: its variables, functions, aliases and `cd` stay, and the args are `$1` ... while it
  runs. It returns the status of its last command (a `return` in it ends it). An error that
  would end a script ends only the file.

## The `shell` binary: sh with no Lisp

The `shell` crate builds a binary of its own, `shell`, which is the same POSIX shell
without Lisp. It runs as sh does: `shell -c 'text' [name [arg ...]]`, `shell script
[arg ...]`, or commands from stdin (`-s`), with the same options as slosh (`-i`, `-l`, and
`set`'s, such as `-e` or `-o pipefail`; `--lisp` is an error). A login shell reads
`/etc/profile` and `~/.profile`, and an interactive one the file `$ENV` names. On a
terminal it has line editing (emacs keys, vi keys after `set -o vi`), `$PS1` and `$PS2`
prompts, history in `$HISTFILE` (default `~/.sh_history`) and job control. It exits with
the status of the last command.
