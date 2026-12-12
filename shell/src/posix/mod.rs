//! The POSIX shell language: parser, expansions and executor.

mod arith;
pub(crate) mod ast;
pub mod exec;
pub mod expand;
mod fds;
pub mod parse;
mod source;

pub use parse::{ParseError, parse, parse_at};

/// Whether text is a complete shell command (for the REPL's Enter key and for reading a script a
/// unit at a time).
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Completeness {
    Complete,
    /// More input would complete it (an open quote, a trailing `|`, ...).
    Incomplete,
    /// It can never be valid: the syntax error.
    Error(String),
}

/// What a command line that starts with bash's `(( expression ))` holds (see
/// arith_command_start).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ArithStart {
    /// The expression is valid (checked, not run).
    pub valid: bool,
    /// The expression's first word, if it is plain text with no parentheses (`f` in `((f))`,
    /// `((make-adder 5))`); None if the expression has expansions or quotes.
    pub word: Option<String>,
    /// The expression is only that word (`((f))`).
    pub single: bool,
    /// The expression has parentheses of its own.
    pub nested: bool,
    /// The line is only the `(( ))` command: nothing after it (no `&&`, `|`, `;`, `&` or
    /// redirection).
    pub alone: bool,
}

/// If text is a complete shell command that starts with bash's `(( expression ))` (bash reads
/// `((` that way when the text up to the matching `))` has no unmatched `)`, and as a
/// subshell in a subshell otherwise): what the expression is like.  Aliases are not
/// substituted, and nothing is run.
pub fn arith_command_start(text: &str) -> Option<ArithStart> {
    let program = parse(text, &|_| None).ok()?;
    let item = program.0.first()?;
    let command = &item.and_or.first.commands[0];
    let ast::CommandKind::Arith(expr) = &command.kind else {
        return None;
    };
    let alone = program.0.len() == 1
        && !item.background
        && item.and_or.rest.is_empty()
        && item.and_or.first.commands.len() == 1
        && command.redirects.is_empty();
    // Expansions stand for a number: only the shape of the expression is checked.
    fn shape(parts: &[ast::WordPart], out: &mut String) {
        for part in parts {
            match part {
                ast::WordPart::Lit(text) | ast::WordPart::Quoted(text) => out.push_str(text),
                ast::WordPart::DQuoted(parts) => shape(parts, out),
                _ => out.push_str(" 0 "),
            }
        }
    }
    let mut text = String::new();
    shape(&expr.0, &mut text);
    // The first word: plain text at the start, ending at a blank (or the expression's end).
    let (word, single) = match expr.0.first() {
        Some(ast::WordPart::Lit(lit)) => {
            let lit = lit.trim_start();
            let end = lit.find(char::is_whitespace).unwrap_or(lit.len());
            let first = &lit[..end];
            let ends_word = end < lit.len() || expr.0.len() == 1;
            let ok = !first.is_empty() && ends_word && !first.contains(['(', ')']);
            let single = ok && expr.0.len() == 1 && lit.trim_end() == first;
            (ok.then(|| first.to_string()), single)
        }
        _ => (None, false),
    };
    Some(ArithStart {
        valid: arith::check(&text),
        single,
        word,
        nested: text.contains('('),
        alone,
    })
}

/// Whether text is a complete shell command.  Aliases are not substituted.
pub fn completeness(text: &str) -> Completeness {
    completeness_with(text, &|_| None)
}

/// completeness, with aliases (an alias's text can need more: alias a=''; `echo | a`).
pub fn completeness_with(text: &str, aliases: parse::Aliases) -> Completeness {
    completeness_ending(text, aliases).0
}

/// completeness_with, and how the parse ended if it needs more (for a reader that checks a
/// command a line at a time: see parse::LineByLine and parse::Ending).
pub fn completeness_ending(text: &str, aliases: parse::Aliases) -> (Completeness, parse::Ending) {
    let (result, ending) = parse::parse_ending(text, aliases);
    let completeness = match result {
        Ok(_) => Completeness::Complete,
        Err(ParseError::Incomplete) => Completeness::Incomplete,
        Err(ParseError::Syntax(msg)) => Completeness::Error(msg),
    };
    (completeness, ending)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn start(text: &str) -> ArithStart {
        arith_command_start(text).unwrap_or_else(|| panic!("{text:?}: no (( command"))
    }

    #[test]
    fn arith_start() {
        let f = start("((f))");
        assert!(f.valid && f.single && f.alone && !f.nested);
        assert_eq!(f.word.as_deref(), Some("f"));
        let call = start("((make-adder 5))");
        assert!(!call.valid && !call.single && call.alone);
        assert_eq!(call.word.as_deref(), Some("make-adder"));
        let quoted = start("((greet \"bob\"))");
        assert!(!quoted.single);
        assert_eq!(quoted.word.as_deref(), Some("greet"));
        assert_eq!(start("(( f ))").word.as_deref(), Some("f"));
        assert!(start("(( f ))").single);
        // Not plain text at the start, or no blank after the word.
        assert_eq!(start("(($x))").word, None);
        assert_eq!(start("((f$x))").word, None);
        assert_eq!(start("((f(1)))").word, None);
        // Something after it.
        for text in [
            "((f)) && echo y",
            "((f)) | cat",
            "((f)) >out",
            "((f)); echo",
            "((f)) &",
        ] {
            assert!(!start(text).alone, "{text:?}");
        }
        let lisp = start("((fn () (prn \"hi\")))");
        assert!(!lisp.valid && lisp.nested);
        assert_eq!(arith_command_start("((fn (x) x) 1)"), None);
        assert_eq!(arith_command_start("(echo a)"), None);
    }
}
