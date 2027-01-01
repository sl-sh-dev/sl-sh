//! Decides whether text from the user is Lisp or a shell (POSIX sh) command.
//!
//! The rule: text whose first non-blank character is `(` is Lisp, everything else is a shell
//! command.  Two refinements:
//! - A `(` line that does not read and compile as Lisp, but is a complete shell command, runs
//!   as a shell command, so a pasted subshell like `(cd dir && make)` works.
//! - A line that starts with bash's arithmetic command, `(( expression ))`, is a shell
//!   command (`((n > 3)) && echo big`, and `((1 +))`, to show the error), unless:
//!   - the line is only `((f))`, or `((f args))` that is not valid arithmetic, where `f`
//!     names a Lisp function that is no shell variable: it calls what `(f ...)` returns
//!     (`((make-counter))`, `((make-adder 5))`);
//!   - the expression is not valid arithmetic and has parentheses of its own: Lisp like
//!     `((fn () 1))` is then checked as Lisp, as any other `(` line.
//!
//!   `((fn (x) x) 1)` is not an arithmetic command at all, so it is Lisp.
//!
//! `(do ...)` always forces Lisp; to force a shell subshell use `{ (...); }` or start the line
//! with something other than `(`.
//!
//! The REPL, `slosh -c`, piped stdin, the editor's Enter key, completion and syntax colouring
//! all use this module so they agree.

use compile_state::state::{CompileState, SloshVm, SloshVmTrait};
use shell::posix::{self, Completeness};
use sl_compiler::pass1::pass1;
use sl_compiler::{Reader, compile};
use slvm::Value;

/// How some text will run.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Mode {
    /// Run as Lisp.
    Lisp,
    /// Run as a shell command.  If the text started with `(` but failed as Lisp, lisp_error is
    /// the Lisp error, to show if the shell command fails too (a mistyped Lisp function name
    /// would otherwise only say "command not found").
    Posix { lisp_error: Option<String> },
}

/// True if the text starts (after blanks) with `(`, so it is Lisp unless it fails as Lisp.
pub fn starts_as_lisp(text: &str) -> bool {
    text.trim_start().starts_with('(')
}

/// True if name is a global Lisp function (a lambda or closure, not a builtin or special form),
/// found as the compiler would find the symbol (namespaces and imports).
fn lisp_function(env: &mut SloshVm, name: &str) -> bool {
    // Interned first: a short name imported from a namespace is only resolved for a symbol.
    let symbol = env.intern(name);
    let Some(slot) = env.global_intern_slot(symbol) else {
        return false;
    };
    let global = env.get_global(slot);
    matches!(global, Value::Lambda(_) | Value::Closure(_))
        && !matches!(env.get_heap_property(global, ":macro"), Some(Value::True))
}

/// True if name is a set shell variable (or environment variable).
fn shell_variable(name: &str) -> bool {
    crate::SHELL_ENV.with(|jobs| posix::expand::param_value(&jobs.borrow(), name).is_some())
}

/// True if name runs something in the shell: a shell function, a built-in or a program.
fn shell_command(name: &str) -> bool {
    crate::SHELL_ENV.with(|jobs| match jobs.try_borrow() {
        Ok(jobs) => shell::builtins::is_command(name) || jobs.function(name).is_some(),
        Err(_) => shell::builtins::is_command(name),
    })
}

/// True if head (the first item of a list) names a special form or a macro.
fn special_or_macro(env: &SloshVm, head: Value) -> bool {
    let (Value::Symbol(i) | Value::Special(i)) = head else {
        return false;
    };
    let Some(slot) = env.global_intern_slot(i) else {
        return false;
    };
    let global = env.get_global(slot);
    match global {
        Value::Special(_) => true,
        Value::Lambda(_) | Value::Closure(_) => {
            matches!(env.get_heap_property(global, ":macro"), Some(Value::True))
        }
        _ => false,
    }
}

/// True if some list in form (at any depth) starts with a special form or a macro.
fn uses_special_or_macro(env: &SloshVm, form: Value) -> bool {
    match form {
        Value::Pair(_) | Value::List(_, _) => {
            if let Some((head, _)) = form.get_pair(env)
                && special_or_macro(env, head)
            {
                return true;
            }
            form.iter(env)
                .collect::<Vec<Value>>()
                .into_iter()
                .any(|item| uses_special_or_macro(env, item))
        }
        _ => false,
    }
}

/// Check that the text is Lisp, without running anything.  Returns the error if it is not.
///
/// The text must read as Lisp.  Then its first form is Lisp if it uses a special form or a
/// macro anywhere (no shell command looks like that), otherwise it must compile.  Forms with
/// macros are not compiled, because expanding a macro runs its code (and `load` and `comp-time`
/// run code while compiling).  Only the first form is checked because later forms can depend on
/// it (a function it defines, for instance).
pub fn check_lisp(text: &str, env: &mut SloshVm) -> Result<(), String> {
    env.with_scope(|env| check_lisp_inner(text, env))
}

fn check_lisp_inner(text: &str, env: &mut SloshVm) -> Result<(), String> {
    let reader = Reader::from_string(text.to_string(), env, "", 1, 0);
    let forms: Result<Vec<_>, _> = reader.collect();
    let forms = forms.map_err(|err| format!("Reader error: {err}"))?;
    let Some(first) = forms.first().copied() else {
        return Ok(());
    };
    if uses_special_or_macro(env, first) {
        return Ok(());
    }
    let line_num = env.line_num();
    let mut state = CompileState::new_state("check", line_num, None);
    pass1(env, &mut state, first).map_err(|err| format!("Compile error: {err}"))?;
    compile(env, &mut state, first, 0).map_err(|err| format!("Compile error: {err}"))?;
    Ok(())
}

/// True if the text starts with a `(do ...)` form, which is always Lisp.
fn forced_lisp(text: &str) -> bool {
    text.trim_start()
        .strip_prefix("(do")
        .and_then(|rest| rest.chars().next())
        .is_some_and(|ch| ch.is_whitespace() || ch == '(' || ch == ')')
}

/// Decide how text runs (see the module docs).
pub fn classify(text: &str, env: &mut SloshVm) -> Mode {
    if !starts_as_lisp(text) {
        return Mode::Posix { lisp_error: None };
    }
    if forced_lisp(text) {
        return Mode::Lisp;
    }
    if let Some(arith) = posix::arith_command_start(text.trim()) {
        let shell = Mode::Posix { lisp_error: None };
        // ((f)) and ((f args)) call what Lisp's (f ...) returns when f is a Lisp function (and
        // no shell variable) and the line is only that: otherwise ((f)) is shell arithmetic
        // (((verbose)), ((max)) && echo big).  With arguments it must also be invalid as
        // arithmetic (((f + 1)) is shell).
        let lisp_call = arith.alone
            && (arith.single || !arith.valid)
            && arith
                .word
                .as_deref()
                .is_some_and(|word| lisp_function(env, word) && !shell_variable(word));
        if lisp_call {
            return Mode::Lisp;
        }
        // ((fn () ...)) is Lisp: not valid arithmetic, with parentheses inside.  Other
        // invalid arithmetic (((1 +))) is shell, to show the error.
        if arith.valid || !arith.nested {
            return shell;
        }
    }
    match check_lisp(text, env) {
        Ok(()) => Mode::Lisp,
        Err(err) => {
            if shell_completeness(text.trim()) == Completeness::Complete {
                Mode::Posix {
                    lisp_error: Some(err),
                }
            } else {
                // Not a shell command either, so report the Lisp error.
                Mode::Lisp
            }
        }
    }
}

/// True if parens, brackets, braces and strings in Lisp text are balanced (or closed too
/// often), so reading it will not need more text.  Skips `;` comments, `#|...|#` comments and
/// backslash escapes (which covers character literals like `#\(`).
pub fn lisp_balanced(input: &str) -> bool {
    let mut depth: i32 = 0;
    let mut double_quote = false;
    let mut escape = false;
    let mut line_comment = false;
    let mut block_comment = 0;
    let mut chars = input.chars().peekable();
    while let Some(ch) = chars.next() {
        if escape {
            escape = false;
            continue;
        }
        if line_comment {
            line_comment = ch != '\n';
            continue;
        }
        if block_comment > 0 {
            if ch == '|' && chars.peek() == Some(&'#') {
                chars.next();
                block_comment -= 1;
            } else if ch == '#' && chars.peek() == Some(&'|') {
                chars.next();
                block_comment += 1;
            }
            continue;
        }
        if double_quote {
            match ch {
                '"' => double_quote = false,
                '\\' => escape = true,
                _ => {}
            }
            continue;
        }
        match ch {
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' => depth -= 1,
            '"' => double_quote = true,
            '\\' => escape = true,
            ';' => line_comment = true,
            '#' if chars.peek() == Some(&'|') => {
                chars.next();
                block_comment += 1;
            }
            _ => {}
        }
    }
    depth <= 0 && !double_quote && block_comment == 0
}

/// True if every line of shell text is blank or a `#` comment, so there is nothing to run.
/// (Until the POSIX parser handles comments everywhere, this lets comment lines in scripts and
/// at the prompt work as in sh.)
pub fn only_comments(text: &str) -> bool {
    text.lines().all(|line| {
        let line = line.trim_start();
        line.is_empty() || line.starts_with('#')
    })
}

/// The first word inside the leading `(` of text (`cd` for `(cd /tmp; ls)`).
fn first_word(text: &str) -> &str {
    let rest = text.trim_start().trim_start_matches('(').trim_start();
    let end = rest
        .find(|ch: char| ch.is_whitespace() || "()<>;|&\"'`".contains(ch))
        .unwrap_or(rest.len());
    &rest[..end]
}

/// posix::completeness, with the shell's aliases.
pub fn shell_completeness(text: &str) -> Completeness {
    shell_completeness_ending(text).0
}

/// shell_completeness, and how the parse ended if it needs more (see
/// shell::posix::parse::Ending).
pub fn shell_completeness_ending(text: &str) -> (Completeness, posix::parse::Ending) {
    crate::SHELL_ENV.with(|jobs| match jobs.try_borrow() {
        Ok(jobs) => posix::completeness_ending(text, &|name| jobs.get_alias(name)),
        Err(_) => posix::completeness_ending(text, &|_| None),
    })
}

/// True if the text is ready to run (the editor runs it on Enter, a piped script runs it as
/// one unit): Lisp text when its delimiters are balanced, shell text unless the shell needs
/// more (an open quote, a trailing `|`, a line ending with a backslash...).  A shell syntax
/// error counts as ready, so the error is shown.
///
/// A `(` line that is not balanced Lisp but is a complete shell command is ready if its first
/// word is a command: `(echo a; echo b)` is unbalanced Lisp only because `;` starts a Lisp
/// comment.  But `(defn f (x) ; returns x)` waits for the rest of the form, since `defn` is not
/// a command.
pub fn input_complete(text: &str) -> bool {
    let trimmed = text.trim();
    if trimmed.is_empty() {
        return true;
    }
    if starts_as_lisp(trimmed) {
        // A ; in a subshell or $(...) reads as a Lisp comment, so check the shell too.
        lisp_balanced(trimmed)
            || (shell_completeness(trimmed) == Completeness::Complete
                && shell_command(first_word(trimmed)))
            // A complete (( )) line (even an invalid one: running shows the error).
            || posix::arith_command_start(trimmed).is_some()
    } else {
        // Trailing blanks matter for a line ending in a backslash and a space ("ls \ " is a
        // complete command), so check the text as typed.
        shell_completeness(text.trim_start()) != Completeness::Incomplete
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn balanced() {
        assert!(lisp_balanced("(prn 1)"));
        assert!(!lisp_balanced("(prn 1"));
        assert!(lisp_balanced("(prn \"(\")"));
        assert!(lisp_balanced("(prn #\\()"));
        assert!(lisp_balanced("(prn 1) ; ("));
        assert!(!lisp_balanced("(prn 1 ; )\n"));
        assert!(lisp_balanced("#| ( |# (prn 1)"));
        assert!(!lisp_balanced("(let [x 1"));
    }

    #[test]
    fn comments() {
        assert!(only_comments("# a comment"));
        assert!(only_comments("  # indented\n\n# two"));
        assert!(!only_comments("# a\necho b"));
        assert!(!only_comments("echo # not only"));
    }

    #[test]
    fn words() {
        assert_eq!(first_word("(cd /tmp; ls)"), "cd");
        assert_eq!(first_word("  ( echo|cat)"), "echo");
        assert_eq!(first_word("(defn f"), "defn");
        assert_eq!(first_word("()"), "");
    }

    #[test]
    fn forced() {
        assert!(forced_lisp("(do (car))"));
        assert!(forced_lisp("  (do\n(prn 1))"));
        assert!(forced_lisp("(do)"));
        assert!(!forced_lisp("(dotimes 3 x)"));
        assert!(!forced_lisp("(echo do)"));
    }

    #[test]
    fn complete_input() {
        assert!(input_complete(""));
        assert!(input_complete("(prn 1)"));
        assert!(!input_complete("(prn 1"));
        assert!(input_complete("ls -l"));
        assert!(!input_complete("ls |"));
        // Enter inside a compound command continues the line.
        assert!(!input_complete("if true; then"));
        assert!(!input_complete("for f in *.jpg; do\n  echo $f"));
        assert!(input_complete("for f in *.jpg; do\n  echo $f\ndone"));
        assert!(!input_complete("case $x in\n  a) echo a;;"));
        assert!(input_complete("{ echo a; }"));
        assert!(input_complete("(($(sleep 1; echo 1))) && echo yes"));
        assert!(!input_complete("((1 +"));
        assert!(!input_complete("echo 'abc"));
        assert!(!input_complete("ls \\"));
        // Lisp-balanced, though not a complete shell command.
        assert!(input_complete("(echo it's)"));
        // A shell syntax error runs (to show the error).
        assert!(input_complete("echo )"));
        // Unbalanced Lisp (the ; starts a comment) but a complete subshell.
        assert!(input_complete("(echo a; echo b)"));
        assert!(input_complete("(cd /; ls)"));
        // A Lisp comment with a ) in it: wait for the rest of the form.
        assert!(!input_complete("(defn f (x) ; returns x)"));
        assert!(input_complete("(defn f (x) ; returns x)\n  (+ x 1))"));
        assert!(input_complete("  (prn 1)\n"));
    }
}
