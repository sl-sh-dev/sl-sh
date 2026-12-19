//! A POSIX shell: parser, expansion, execution, built-ins and job control.  slosh embeds it for
//! its shell commands, and the `shell` binary runs it on its own.
//!
//! Only what those two use is `pub`; everything else is `pub(crate)`, so the compiler reports
//! code nothing calls.  Making an item `pub` adds it to what slosh may depend on: prefer adding
//! a function here over opening up a module's internals.

/// println! for built-ins: never panics (stdout closed, or a pipe with no reader), and a failed
/// write makes the built-in fail with a write error, as in sh (see write_stdout).
macro_rules! outln {
    ($($arg:tt)*) => {{
        let mut line = format!($($arg)*);
        line.push('\n');
        $crate::write_stdout(line.as_bytes());
    }};
}

/// eprintln! that ignores a failed write (2>&-), as outln! does.
macro_rules! errln {
    ($($arg:tt)*) => {{
        use std::io::Write as _;
        let _ = writeln!(std::io::stderr(), $($arg)*);
    }};
}

pub mod builtins;
pub mod config;
mod error;
pub mod glob;
pub mod input;
mod job_table;
pub mod jobs;
pub mod options;
pub mod platform;
pub mod posix;
mod printf;
pub mod run;
pub mod signals;
mod stack;
pub mod startup;
mod test_builtin;
pub mod traps;
pub mod vars;

pub use error::ShellError;

/// The program's name when argv is empty: "slosh", or "shell" (see config::get_config).
static PROGRAM: std::sync::OnceLock<&'static str> = std::sync::OnceLock::new();

/// Name the program, for when argv is empty (I15).
pub(crate) fn set_program(name: &'static str) {
    let _ = PROGRAM.set(name);
}

fn program() -> String {
    PROGRAM.get().copied().unwrap_or("slosh").to_string()
}

/// The shell's argv\[0\] as it was started (`$0` of `sh -c` without a name, or of a script
/// read from stdin): `/bin/sh`, `-sh` ...
pub fn shell_arg0() -> String {
    std::env::args_os()
        .next()
        .map(|arg0| arg0.to_string_lossy().into_owned())
        .unwrap_or_else(program)
}

/// The name to start error messages with, as sh and bash do ("bash: foo: command not found").
/// This is the file name of the running program (argv\[0\]), or the program's name if that is
/// not available.
pub fn shell_name() -> String {
    std::env::args_os()
        .next()
        .and_then(|arg0| {
            std::path::Path::new(&arg0)
                .file_name()
                .map(|name| name.to_string_lossy().to_string())
        })
        .unwrap_or_else(program)
}

thread_local! {
    /// The script running (see set_script_name): its name, for error messages.
    static SCRIPT_NAME: std::cell::RefCell<Option<String>> = const { std::cell::RefCell::new(None) };
    /// The line of the command running (`$LINENO`).
    static LINENO: std::cell::Cell<usize> = const { std::cell::Cell::new(1) };
}

/// Name the script being run (a file, or the shell's name for `-c` text and piped input), so
/// error messages say where ("./s: line 3: foo: command not found", as bash); None at the
/// prompt.  Returns the name before.
pub fn set_script_name(name: Option<String>) -> Option<String> {
    SCRIPT_NAME.with(|script| script.replace(name))
}

/// The name of the script running (see set_script_name).
pub(crate) fn script_name() -> Option<String> {
    SCRIPT_NAME.with(|script| script.borrow().clone())
}

/// The line of the command running, counted in its script (`$LINENO`).
pub fn lineno() -> usize {
    LINENO.with(|line| line.get())
}

pub fn set_lineno(line: usize) {
    LINENO.with(|cell| cell.set(line));
}

/// What error messages start with: the shell's name, or in a script its name and the line.
pub fn msg_prefix() -> String {
    SCRIPT_NAME.with(|script| match &*script.borrow() {
        Some(name) => format!("{name}: line {}", lineno()),
        None => shell_name(),
    })
}

thread_local! {
    /// The first write to stdout that failed since take_write_error (see write_stdout).
    static WRITE_ERROR: std::cell::RefCell<Option<std::io::Error>> =
        const { std::cell::RefCell::new(None) };
}

/// Write bytes to fd 1, after what Rust's stdout holds.  Written to the fd itself: Rust's stdout
/// takes a closed fd 1 (`pwd >&-`) as success.  A failure is kept for take_write_error.
pub(crate) fn write_stdout(bytes: &[u8]) {
    use std::io::Write as _;
    let _ = std::io::stdout().flush();
    let mut rest = bytes;
    while !rest.is_empty() {
        // Safety: rest is a valid buffer of rest.len() bytes.
        let written = unsafe { nix::libc::write(1, rest.as_ptr().cast(), rest.len()) };
        if written < 0 {
            let err = std::io::Error::last_os_error();
            // A write that waits (a full pipe nobody reads) gives up on Ctrl-C at an
            // interactive shell (L23).  A script's trap waits for it, as in dash: no output is
            // lost.
            if err.kind() == std::io::ErrorKind::Interrupted && !crate::signals::sigint_pending() {
                continue;
            }
            WRITE_ERROR.with(|error| {
                error.borrow_mut().get_or_insert(err);
            });
            return;
        }
        rest = &rest[written as usize..];
    }
}

/// Has a write to stdout failed since take_write_error (see write_stdout)?
pub(crate) fn write_failed() -> bool {
    WRITE_ERROR.with(|error| error.borrow().is_some())
}

/// The write to stdout that failed since the last call, if one did (see write_stdout).
pub(crate) fn take_write_error() -> Option<std::io::Error> {
    WRITE_ERROR.with(|error| error.borrow_mut().take())
}

/// The text of an error as sh prints it: "No such file or directory" rather than Rust's
/// "No such file or directory (os error 2)".
pub fn error_reason(err: &std::io::Error) -> String {
    match err.raw_os_error() {
        // The system's text (strerror), as sh writes it, without Rust's " (os error N)".
        Some(errno) => {
            let text = std::io::Error::from_raw_os_error(errno).to_string();
            match text.rfind(" (os error ") {
                Some(end) => text[..end].to_string(),
                None => text,
            }
        }
        None => err.to_string(),
    }
}
