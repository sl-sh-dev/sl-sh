/// println! that ignores a failed write (stdout closed or a pipe with no reader) instead of
/// panicking: a built-in's output must never bring the shell down.
macro_rules! outln {
    ($($arg:tt)*) => {{
        use std::io::Write as _;
        let _ = writeln!(std::io::stdout(), $($arg)*);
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
pub mod glob;
pub mod input;
pub mod jobs;
pub mod options;
pub mod platform;
pub mod posix;
mod printf;
pub mod run;
pub mod signals;
pub mod stack;
pub mod startup;
pub mod test_builtin;
pub mod traps;

/// The shell's argv\[0\] as it was started (`$0` of `sh -c` without a name, or of a script
/// read from stdin): `/bin/sh`, `-sh` ...
pub fn shell_arg0() -> String {
    std::env::args_os()
        .next()
        .map(|arg0| arg0.to_string_lossy().into_owned())
        .unwrap_or_else(|| "slosh".to_string())
}

/// The name to start error messages with, as sh and bash do ("bash: foo: command not found").
/// This is the file name of the running program (argv\[0\]), or "slosh" if that is not available.
pub fn shell_name() -> String {
    std::env::args_os()
        .next()
        .and_then(|arg0| {
            std::path::Path::new(&arg0)
                .file_name()
                .map(|name| name.to_string_lossy().to_string())
        })
        .unwrap_or_else(|| "slosh".to_string())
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
pub fn script_name() -> Option<String> {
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
