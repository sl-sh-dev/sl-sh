//! Decides whether text from the user is Lisp or a shell (POSIX sh) command.
//!
//! The rule: text whose first non-blank character is `(` is Lisp, everything else is a shell
//! command.  One refinement: a `(` line that does not read and compile as Lisp, but is a
//! complete shell command, runs as a shell command, so a pasted subshell like
//! `(cd dir && make)` works.  `(do ...)` always forces Lisp; to force a shell subshell use
//! `{ (...); }` (a group, once the POSIX parser supports it) or start the line with something
//! other than `(`.
//!
//! The REPL, `slosh -c`, piped stdin, the editor's Enter key, completion and syntax colouring
//! all use this module so they agree.

use compile_state::state::{CompileState, SloshVm, SloshVmTrait};
use shell::scan::{self, Completeness};
use sl_compiler::pass1::pass1;
use sl_compiler::{Reader, compile};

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

/// Read the text as Lisp and compile its first form, without running anything.  Returns the
/// error if it fails.  Only the first form is compiled because later forms can depend on it
/// (a macro it defines, for instance).  Compiling expands macros, which runs the macro code.
pub fn check_lisp(text: &str, env: &mut SloshVm) -> Result<(), String> {
    let reader = Reader::from_string(text.to_string(), env, "", 1, 0);
    let forms: Result<Vec<_>, _> = reader.collect();
    let forms = forms.map_err(|err| format!("Reader error: {err}"))?;
    let Some(first) = forms.first().copied() else {
        return Ok(());
    };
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
    match check_lisp(text, env) {
        Ok(()) => Mode::Lisp,
        Err(err) => {
            if scan::completeness(text.trim()) == Completeness::Complete {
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

/// True if the text is ready to run (the editor runs it on Enter, a piped script runs it as
/// one unit): Lisp text when its delimiters are balanced or it is a complete shell command,
/// shell text unless the shell needs more (an open quote, a trailing `|`, a line ending with a
/// backslash...).  A shell syntax error counts as ready, so the error is shown.
pub fn input_complete(text: &str) -> bool {
    let trimmed = text.trim();
    if trimmed.is_empty() {
        return true;
    }
    if starts_as_lisp(trimmed) {
        lisp_balanced(trimmed) || scan::completeness(trimmed) == Completeness::Complete
    } else {
        // Trailing blanks matter for a line ending in a backslash and a space ("ls \ " is a
        // complete command), so scan the text as typed.
        scan::completeness(text.trim_start()) != Completeness::Incomplete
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
        assert!(!input_complete("echo 'abc"));
        assert!(!input_complete("ls \\"));
        // Lisp-balanced, though not a complete shell command.
        assert!(input_complete("(echo it's)"));
        // A shell syntax error runs (to show the error).
        assert!(input_complete("echo )"));
        assert!(input_complete("  (prn 1)\n"));
    }
}
