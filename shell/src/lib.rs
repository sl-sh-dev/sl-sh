pub mod builtins;
pub mod command_data;
pub mod config;
pub mod glob;
pub mod jobs;
pub mod parse;
pub mod platform;
pub mod run;
pub mod scan;
pub mod signals;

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

/// The text of an error as sh prints it: "No such file or directory" rather than Rust's
/// "No such file or directory (os error 2)".
pub fn error_reason(err: &std::io::Error) -> String {
    match err.raw_os_error() {
        Some(errno) => nix::errno::Errno::from_raw(errno).desc().to_string(),
        None => err.to_string(),
    }
}
