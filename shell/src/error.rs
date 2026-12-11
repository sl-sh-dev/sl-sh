//! The errors of running commands: expansions, redirections and the system calls that start
//! them.  Each is printed once, by report, as sh does: the shell's name and line, then the
//! message (`sh: line 3: x: parameter not set`).
//!
//! (A built-in prints its own errors as it finds them, since it can go on after one: see
//! builtins::builtin_error.)

use std::fmt;
use std::io::{self, Write};

/// An error that stops a command.
#[derive(Debug)]
pub enum ShellError {
    /// A message about the command (`x: parameter not set`, `f: No such file or directory`).
    Message(String),
    /// A system call failed: what the shell was doing (`cannot fork`), and why.  Printed with
    /// the system's text for the error, as sh does (`Too many open files`).
    Os(&'static str, io::Error),
}

impl ShellError {
    /// A system call failed on subject (a file, an fd): `subject: No such file or directory`.
    pub(crate) fn about(subject: impl fmt::Display, err: &io::Error) -> Self {
        ShellError::Message(format!("{subject}: {}", crate::error_reason(err)))
    }

    /// Print the error (after the shell's name and line), and return the status of a command
    /// it stopped: 1.
    pub(crate) fn report(&self) -> i32 {
        let _ = io::stdout().flush();
        errln!("{}: {self}", crate::msg_prefix());
        1
    }
}

impl fmt::Display for ShellError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            ShellError::Message(message) => f.write_str(message),
            ShellError::Os(doing, err) => write!(f, "{doing}: {}", crate::error_reason(err)),
        }
    }
}

impl From<String> for ShellError {
    fn from(message: String) -> Self {
        ShellError::Message(message)
    }
}

impl From<crate::posix::parse::ParseError> for ShellError {
    fn from(err: crate::posix::parse::ParseError) -> Self {
        ShellError::Message(err.to_string())
    }
}

impl From<&str> for ShellError {
    fn from(message: &str) -> Self {
        ShellError::Message(message.to_string())
    }
}

/// Add what the shell was doing to a system call's error (see ShellError::Os).
pub(crate) trait Doing<T> {
    fn doing(self, doing: &'static str) -> Result<T, ShellError>;
}

impl<T> Doing<T> for io::Result<T> {
    fn doing(self, doing: &'static str) -> Result<T, ShellError> {
        self.map_err(|err| ShellError::Os(doing, err))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn messages() {
        let err = ShellError::from("x: parameter not set");
        assert_eq!(err.to_string(), "x: parameter not set");
        let err: Result<(), _> = Err(io::Error::from_raw_os_error(nix::libc::EMFILE));
        let err = err.doing("cannot make a pipe").unwrap_err();
        // The system's text, without Rust's " (os error 24)".
        assert_eq!(err.to_string(), "cannot make a pipe: Too many open files");
    }
}
