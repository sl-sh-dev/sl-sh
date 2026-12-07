//! A small shell that runs only the shell language (no Lisp), for testing the shell crate on
//! its own.  `shell -c COMMAND`, `shell < FILE` (one command per line) or an interactive
//! prompt.  It exits with the status of the last command, as sh does.
use shell::config::get_config;
use shell::jobs::Jobs;
use shell::platform::{Platform, STDIN_FILENO, Sys};
use shell::run::{run_one_command, setup_shell_tty};
use sl_liner::Prompt;
use std::env;
use std::ffi::OsString;
use std::io::{BufRead, ErrorKind};

/// Run one command line, reporting an error the way sh does.  Returns its status.
fn run_line(line: &str, jobs: &mut Jobs) -> i32 {
    run_one_command(line, jobs).unwrap_or_else(|err| {
        eprintln!("{}: {err}", shell::shell_name());
        2
    })
}

fn main() {
    shell::signals::save_startup_signals();
    let Some(config) = get_config() else {
        return;
    };
    let status = if let Some(mut command) = config.command {
        if !config.args.is_empty() {
            command.push(' ');
            command.push_str(&config.args.join(" "));
        }
        // No job control for -c (as in sh): commands stay in this process group.
        let mut jobs = Jobs::new(false);
        let status = run_line(&command, &mut jobs);
        jobs.reap_procs();
        status
    } else if Sys::is_tty(STDIN_FILENO) {
        setup_shell_tty(STDIN_FILENO);
        start_interactive()
    } else {
        // Not a terminal: run stdin one line at a time.
        let mut jobs = Jobs::new(false);
        let mut status = 0;
        for line in std::io::stdin().lock().lines() {
            let Ok(line) = line else {
                break;
            };
            jobs.reap_procs();
            if !line.trim().is_empty() {
                status = run_line(&line, &mut jobs);
            }
        }
        jobs.reap_procs();
        status
    };
    std::process::exit(status);
}

pub fn start_interactive() -> i32 {
    let uid = Sys::current_uid();
    let euid = Sys::effective_uid();
    unsafe {
        env::set_var("UID", format!("{}", uid));
    }
    unsafe {
        env::set_var("EUID", format!("{}", euid));
    }
    // Initialize the HOST variable
    let host: OsString = Sys::gethostname().unwrap_or_else(|| "???".into());
    unsafe {
        env::set_var("HOST", host);
    }
    // Keep an inherited PWD that names the current directory (it keeps symbolic links), as sh does.
    if let Some(dir) = shell::builtins::logical_pwd() {
        unsafe {
            env::set_var("PWD", dir);
        }
    }

    // History is kept for this session only.
    let mut con = sl_liner::Context::new();
    let mut jobs = Jobs::new(true);
    let mut status = 0;
    let mut input_errors = 0;
    loop {
        jobs.reap_procs();
        let res = match con.read_line(Prompt::from("shell> "), None) {
            Ok(input) => {
                input_errors = 0;
                input
            }
            Err(err) => match err.kind() {
                ErrorKind::UnexpectedEof => {
                    break;
                }
                ErrorKind::Interrupted => {
                    continue;
                }
                _ => {
                    input_errors += 1;
                    if input_errors > 3 {
                        eprintln!("Error on input: {err}, exiting.");
                        return 1;
                    }
                    // Usually can just restore the tty and be back in action.
                    jobs.restore_terminal();
                    continue;
                }
            },
        };

        if res.is_empty() {
            continue;
        }

        con.history.push(&res).expect("Failed to push history.");
        status = run_line(&res, &mut jobs);
    }
    status
}
