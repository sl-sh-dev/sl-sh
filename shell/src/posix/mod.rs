//! The POSIX shell language: parser, expansions and executor.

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

/// Whether text is a complete shell command.  Aliases are not substituted.
pub fn completeness(text: &str) -> Completeness {
    match parse(text, &|_| None) {
        Ok(_) => Completeness::Complete,
        Err(ParseError::Incomplete) => Completeness::Incomplete,
        Err(ParseError::Syntax(msg)) => Completeness::Error(msg),
    }
}
