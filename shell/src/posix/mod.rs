//! The POSIX shell language: parser, expansions and executor.

pub mod arith;
pub mod ast;
pub mod exec;
pub mod expand;
pub mod parse;

pub use parse::{ParseError, parse};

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
    /// The expression is one word with no blanks or parentheses (`((f))`, `((make-counter))`).
    pub word: Option<String>,
    /// The expression has parentheses of its own.
    pub nested: bool,
}

/// If text is a complete shell command that starts with bash's `(( expression ))` (bash reads
/// `((` that way when the text up to the matching `))` has no unmatched `)`, and as a
/// subshell in a subshell otherwise): what the expression is like.  Aliases are not
/// substituted, and nothing is run.
pub fn arith_command_start(text: &str) -> Option<ArithStart> {
    let program = parse(text, &|_| None).ok()?;
    let ast::CommandKind::Arith(expr) = &program.0.first()?.and_or.first.commands[0].kind else {
        return None;
    };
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
    let trimmed = text.trim();
    let only_text = expr
        .0
        .iter()
        .all(|part| matches!(part, ast::WordPart::Lit(_)));
    let word = (only_text
        && !trimmed.is_empty()
        && !trimmed.contains(|ch: char| ch.is_whitespace() || ch == '(' || ch == ')'))
    .then(|| trimmed.to_string());
    Some(ArithStart {
        valid: arith::check(&text),
        word,
        nested: text.contains('('),
    })
}

/// Whether text is a complete shell command.  Aliases are not substituted.
pub fn completeness(text: &str) -> Completeness {
    match parse(text, &|_| None) {
        Ok(_) => Completeness::Complete,
        Err(ParseError::Incomplete) => Completeness::Incomplete,
        Err(ParseError::Syntax(msg)) => Completeness::Error(msg),
    }
}
