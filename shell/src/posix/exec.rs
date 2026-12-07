//! Running parsed commands (XCU 2.9).  Built-ins and assignments run in the shell, with their
//! redirections undone afterwards; everything else runs in forked children.

use super::ast::*;
use super::expand::{expand_target, expand_text, expand_words};
use super::parse::{ParseError, parse};
use crate::builtins::{self, run_builtin};
use crate::jobs::{Job, Jobs};
use crate::platform::{Platform, Sys};
use crate::run::finish_run;
use nix::libc;
use std::collections::HashSet;
use std::env;
use std::ffi::OsString;
use std::fs::{File, OpenOptions};
use std::io::{self, Read, Seek, Write};
use std::os::fd::{FromRawFd, IntoRawFd, RawFd};

/// Special built-ins (2.14): assignments before them stay set.
const SPECIAL_BUILTINS: &[&str] = &[":", "exit", "export", "unset"];

/// Parse text (substituting aliases) and run it.  Returns the exit status, or the syntax error
/// (nothing is run then).
pub fn run_text(text: &str, jobs: &mut Jobs) -> Result<i32, ParseError> {
    let program = {
        let jobs = &*jobs;
        parse(text, &|name| jobs.get_alias(name))?
    };
    Ok(run_program(&program, jobs))
}

/// Parse text and run it with its standard output captured (as $(...) does).
pub fn capture_text(text: &str, jobs: &mut Jobs) -> Result<String, ParseError> {
    let program = {
        let jobs = &*jobs;
        parse(text, &|name| jobs.get_alias(name))?
    };
    Ok(capture(&program, jobs))
}

pub fn run_program(program: &Program, jobs: &mut Jobs) -> i32 {
    let mut status = 0;
    for item in &program.0 {
        status = if item.background {
            run_background(&item.and_or, jobs)
        } else {
            run_and_or(&item.and_or, jobs)
        };
    }
    status
}

fn run_and_or(and_or: &AndOr, jobs: &mut Jobs) -> i32 {
    let mut status = run_pipeline(&and_or.first, jobs, false);
    for (op, pipeline) in &and_or.rest {
        if (*op == AndOrOp::And) == (status == 0) {
            status = run_pipeline(pipeline, jobs, false);
        }
    }
    status
}

/// Start an and-or list in the background (`&` applies to the whole list).
fn run_background(and_or: &AndOr, jobs: &mut Jobs) -> i32 {
    let status = if and_or.rest.is_empty() {
        run_pipeline(&and_or.first, jobs, true)
    } else {
        let mut job = jobs.new_job();
        job.set_background(true);
        let job_control = job.interactive();
        let started = fork(&mut job, jobs, &and_or_text(and_or), |jobs| {
            if !job_control {
                background_child_setup(true);
            }
            run_and_or(and_or, jobs)
        });
        match started {
            Ok(()) => finish_run(true, job, jobs),
            Err(err) => report(err),
        }
    };
    jobs.set_last_status(status);
    status
}

fn and_or_text(and_or: &AndOr) -> String {
    let mut text = pipeline_text(&and_or.first);
    for (op, pipeline) in &and_or.rest {
        let op = if *op == AndOrOp::And { "&&" } else { "||" };
        text.push_str(&format!(" {op} {}", pipeline_text(pipeline)));
    }
    text
}

fn pipeline_text(pipeline: &Pipeline) -> String {
    let commands: Vec<&str> = pipeline.commands.iter().map(|c| c.text.as_str()).collect();
    let text = commands.join(" | ");
    if pipeline.bang {
        format!("! {text}")
    } else {
        text
    }
}

fn run_pipeline(pipeline: &Pipeline, jobs: &mut Jobs, background: bool) -> i32 {
    let status = if pipeline.commands.len() == 1 && !background {
        run_command(&pipeline.commands[0], jobs)
    } else {
        let mut job = jobs.new_job();
        job.set_background(background);
        match start_pipeline(&pipeline.commands, &mut job, jobs) {
            Ok(()) => finish_run(background, job, jobs),
            Err(err) => {
                // Don't leave the processes that did start behind.
                if !job.is_empty() {
                    Sys::wait_job(&mut job);
                }
                jobs.restore_terminal();
                report(err)
            }
        }
    };
    let status = if pipeline.bang && !background {
        i32::from(status == 0)
    } else {
        status
    };
    jobs.set_last_status(status);
    status
}

/// Fork every command of a pipeline, each reading the one before it.
fn start_pipeline(commands: &[Command], job: &mut Job, jobs: &mut Jobs) -> io::Result<()> {
    let unattached = job.background() && !job.interactive();
    let mut stdin: Option<RawFd> = None;
    for (i, command) in commands.iter().enumerate() {
        let (next_stdin, stdout) = if i + 1 < commands.len() {
            let (read, write) = Sys::anon_pipe()?;
            (Some(read.into()), Some(write.into()))
        } else {
            (None, None)
        };
        let result = fork(job, jobs, &command.text, |jobs| {
            if unattached {
                background_child_setup(i == 0 && stdin.is_none());
            }
            for (fd, target) in [(stdin, 0), (stdout, 1)] {
                if let Some(fd) = fd {
                    unsafe {
                        libc::dup2(fd, target);
                        libc::close(fd);
                    }
                }
            }
            if let Some(fd) = next_stdin {
                unsafe { libc::close(fd) };
            }
            run_in_child(command, jobs)
        });
        for fd in [stdin, stdout].into_iter().flatten() {
            unsafe { libc::close(fd) };
        }
        stdin = next_stdin;
        if let Err(err) = result {
            if let Some(fd) = stdin {
                unsafe { libc::close(fd) };
            }
            return Err(err);
        }
    }
    Ok(())
}

/// In a child started in the background without job control: as sh does, ignore SIGINT and
/// SIGQUIT (they are for the foreground job, which shares the process group) and (if stdin)
/// read from /dev/null.
fn background_child_setup(stdin: bool) {
    unsafe {
        libc::signal(libc::SIGINT, libc::SIG_IGN);
        libc::signal(libc::SIGQUIT, libc::SIG_IGN);
    }
    if stdin && let Ok(null) = File::open("/dev/null") {
        unsafe { libc::dup2(null.into_raw_fd(), 0) };
    }
}

/// Fork a child of job that runs child and exits with its status.
fn fork(
    job: &mut Job,
    jobs: &mut Jobs,
    name: &str,
    mut child: impl FnMut(&mut Jobs) -> i32,
) -> io::Result<()> {
    // Output still buffered would be written by both processes.
    let _ = io::stdout().flush();
    Sys::fork_child(name, job, jobs, &mut child)
}

/// Run a command (not in a pipeline) in the foreground.
fn run_command(command: &Command, jobs: &mut Jobs) -> i32 {
    let (assigns, words) = match &command.kind {
        CommandKind::Simple { assigns, words } => (assigns, words),
        CommandKind::Subshell(_) => {
            return fork_and_wait(command, jobs, |jobs| run_in_child(command, jobs));
        }
    };
    let argv = match expand_words(words, jobs) {
        Ok(argv) => argv,
        Err(err) => return report(err),
    };
    let Some(name) = argv.first() else {
        return assign_only(assigns, &command.redirects, jobs);
    };
    let name = name.to_string_lossy();
    if builtins::BUILTIN_NAMES.contains(&&*name) {
        run_builtin_here(&argv, assigns, &command.redirects, jobs)
    } else {
        fork_and_wait(command, jobs, |jobs| {
            exec_simple(&argv, assigns, &command.redirects, jobs)
        })
    }
}

fn fork_and_wait(command: &Command, jobs: &mut Jobs, child: impl FnMut(&mut Jobs) -> i32) -> i32 {
    let mut job = jobs.new_job();
    match fork(&mut job, jobs, &command.text, child) {
        Ok(()) => finish_run(false, job, jobs),
        Err(err) => {
            jobs.restore_terminal();
            report(err)
        }
    }
}

/// Run a command in a forked child (a pipeline element, a subshell): returns the status to exit
/// with, if it doesn't exec.
fn run_in_child(command: &Command, jobs: &mut Jobs) -> i32 {
    match &command.kind {
        CommandKind::Subshell(program) => match apply_redirects(&command.redirects, jobs, None) {
            Ok(_) => run_program(program, jobs),
            Err(err) => report(err),
        },
        CommandKind::Simple { assigns, words } => match expand_words(words, jobs) {
            Ok(argv) => exec_simple(&argv, assigns, &command.redirects, jobs),
            Err(err) => report(err),
        },
    }
}

/// In a forked child: set the assignments in the environment, redirect, then run a built-in or
/// exec the program.
fn exec_simple(
    argv: &[OsString],
    assigns: &[Assign],
    redirects: &[Redirect],
    jobs: &mut Jobs,
) -> i32 {
    for assign in assigns {
        match expand_text(&assign.value, jobs) {
            Ok(value) => unsafe { env::set_var(&assign.name, value) },
            Err(err) => return report(err),
        }
    }
    let keep = match apply_redirects(redirects, jobs, None) {
        Ok(keep) => keep,
        Err(err) => return report(err),
    };
    if argv.is_empty() {
        return 0;
    }
    if let Some(status) = run_builtin(argv, jobs) {
        return status;
    }
    Sys::close_fds_except(&keep);
    Sys::exec_argv(argv)
}

/// Run a built-in in the shell: its redirections and (for a regular built-in) assignments last
/// only while it runs.
fn run_builtin_here(
    argv: &[OsString],
    assigns: &[Assign],
    redirects: &[Redirect],
    jobs: &mut Jobs,
) -> i32 {
    let special = SPECIAL_BUILTINS.contains(&&*argv[0].to_string_lossy());
    let mut old_env = Vec::new();
    for assign in assigns {
        let value = match expand_text(&assign.value, jobs) {
            Ok(value) => value,
            Err(err) => return report(err),
        };
        if special {
            builtins::set_var(jobs, assign.name.clone().into(), value.into());
        } else {
            old_env.push((&assign.name, env::var_os(&assign.name)));
            unsafe { env::set_var(&assign.name, value) };
        }
    }
    let mut saved = Vec::new();
    let status = match apply_redirects(redirects, jobs, Some(&mut saved)) {
        Ok(_) => run_builtin(argv, jobs).unwrap_or(127),
        Err(err) => report(err),
    };
    restore_fds(saved);
    for (name, value) in old_env.into_iter().rev() {
        match value {
            Some(value) => unsafe { env::set_var(name, value) },
            None => unsafe { env::remove_var(name) },
        }
    }
    status
}

/// Assignments and redirections with no command: the assignments set shell variables, the
/// redirections are done (creating files) and undone.  The status is that of the last command
/// substitution, or 0.
fn assign_only(assigns: &[Assign], redirects: &[Redirect], jobs: &mut Jobs) -> i32 {
    jobs.take_subst_status();
    for assign in assigns {
        match expand_text(&assign.value, jobs) {
            Ok(value) => {
                if builtins::set_var(jobs, assign.name.clone().into(), value.into()) != 0 {
                    return 1;
                }
            }
            Err(err) => return report(err),
        }
    }
    let mut saved = Vec::new();
    let status = match apply_redirects(redirects, jobs, Some(&mut saved)) {
        Ok(_) => jobs.take_subst_status().unwrap_or(0),
        Err(err) => report(err),
    };
    restore_fds(saved);
    status
}

/// Run program in a child with its standard output read back (command substitution).  Sets
/// `$?` to its status.
pub fn capture(program: &Program, jobs: &mut Jobs) -> String {
    let mut output = Vec::new();
    let mut job = jobs.new_job();
    // As in sh, a command substitution has no job control: it stays in the shell's process
    // group and never takes the terminal.
    job.set_no_job_control();
    let started = Sys::anon_pipe().and_then(|(read, write)| {
        let (read, write): (RawFd, RawFd) = (read.into(), write.into());
        let result = fork(&mut job, jobs, "$(...)", |jobs| {
            unsafe {
                libc::close(read);
                libc::dup2(write, 1);
                libc::close(write);
            }
            run_program(program, jobs)
        });
        unsafe { libc::close(write) };
        let mut file = unsafe { File::from_raw_fd(read) };
        result.and_then(|()| file.read_to_end(&mut output).map(|_| ()))
    });
    let status = match started {
        Ok(()) => Sys::wait_job(&mut job).unwrap_or(0),
        Err(err) => {
            if !job.is_empty() {
                Sys::wait_job(&mut job);
            }
            report(err)
        }
    };
    jobs.set_last_status(status);
    jobs.set_subst_status(status);
    String::from_utf8_lossy(&output).into_owned()
}

/// Print an error the way sh does and return status 1.
fn report(err: impl std::fmt::Display) -> i32 {
    let _ = io::stdout().flush();
    eprintln!("{}: {err}", crate::shell_name());
    1
}

/// An fd saved before a redirection changed it: (fd, a copy of it or None if it was closed).
type Saved = Vec<(RawFd, Option<RawFd>)>;

/// Remember fd before a redirection changes it (if saved is given and it isn't saved yet).
fn save_fd(fd: RawFd, saved: &mut Option<&mut Saved>) {
    if let Some(saved) = saved
        && !saved.iter().any(|(f, _)| *f == fd)
    {
        if fd == 1 {
            let _ = io::stdout().flush();
        }
        let copy = unsafe { libc::fcntl(fd, libc::F_DUPFD_CLOEXEC, 10) };
        saved.push((fd, (copy >= 0).then_some(copy)));
    }
}

/// Put back the fds changed by redirections (in reverse order).
fn restore_fds(saved: Saved) {
    let _ = io::stdout().flush();
    for (fd, copy) in saved.into_iter().rev() {
        unsafe {
            match copy {
                Some(copy) => {
                    libc::dup2(copy, fd);
                    libc::close(copy);
                }
                None => {
                    libc::close(fd);
                }
            }
        }
    }
}

/// Make fd a copy of source (closing source if close_source).
fn dup_to(
    source: RawFd,
    fd: RawFd,
    close_source: bool,
    saved: &mut Option<&mut Saved>,
) -> Result<(), String> {
    save_fd(fd, saved);
    if source != fd {
        if unsafe { libc::dup2(source, fd) } < 0 {
            return Err(format!(
                "{source}: {}",
                crate::error_reason(&io::Error::last_os_error())
            ));
        }
        if close_source {
            unsafe { libc::close(source) };
        }
    }
    Ok(())
}

/// Do the redirections in order.  If saved is given, the fds they change are saved there first
/// (to be put back with restore_fds).  Returns the fds redirected.
fn apply_redirects(
    redirects: &[Redirect],
    jobs: &mut Jobs,
    mut saved: Option<&mut Saved>,
) -> Result<HashSet<RawFd>, String> {
    let mut fds = HashSet::new();
    for redirect in redirects {
        let fd = redirect.fd.unwrap_or(redirect.op.default_fd());
        let open = |path: &OsString, options: &mut OpenOptions| {
            let file = options.open(path).map_err(|err| {
                format!("{}: {}", path.to_string_lossy(), crate::error_reason(&err))
            })?;
            Ok::<RawFd, String>(file.into_raw_fd())
        };
        let mut options = OpenOptions::new();
        let source = match redirect.op {
            RedirOp::In => open(&expand_target(&redirect.target, jobs)?, options.read(true))?,
            RedirOp::Out | RedirOp::Clobber | RedirOp::OutErr => {
                let path = expand_target(&redirect.target, jobs)?;
                open(&path, options.write(true).create(true).truncate(true))?
            }
            RedirOp::Append | RedirOp::AppendOutErr => {
                let path = expand_target(&redirect.target, jobs)?;
                open(&path, options.append(true).create(true))?
            }
            RedirOp::InOut => {
                let path = expand_target(&redirect.target, jobs)?;
                open(&path, options.read(true).write(true).create(true))?
            }
            RedirOp::DupIn | RedirOp::DupOut => {
                let target = expand_target(&redirect.target, jobs)?
                    .to_string_lossy()
                    .into_owned();
                if target == "-" {
                    save_fd(fd, &mut saved);
                    unsafe { libc::close(fd) };
                    fds.insert(fd);
                    continue;
                }
                let (number, close) = match target.strip_suffix('-') {
                    Some(number) => (number, true),
                    None => (target.as_str(), false),
                };
                match number.parse::<RawFd>() {
                    Ok(source) => {
                        dup_to(source, fd, close, &mut saved)?;
                        fds.insert(fd);
                        continue;
                    }
                    // >&file (without an fd) is &>file, as in bash.
                    Err(_) if redirect.op == RedirOp::DupOut && redirect.fd.is_none() => {
                        let source = open(
                            &target.into(),
                            options.write(true).create(true).truncate(true),
                        )?;
                        dup_to(source, 1, true, &mut saved)?;
                        dup_to(1, 2, false, &mut saved)?;
                        fds.extend([1, 2]);
                        continue;
                    }
                    Err(_) => return Err(format!("{target}: ambiguous redirect")),
                }
            }
            RedirOp::HereString | RedirOp::HereDoc | RedirOp::HereDocTabs => {
                let mut body = expand_text(&redirect.target, jobs)?;
                if redirect.op == RedirOp::HereString {
                    body.push('\n');
                }
                here_fd(&body)?
            }
        };
        dup_to(source, fd, true, &mut saved)?;
        fds.insert(fd);
        if matches!(redirect.op, RedirOp::OutErr | RedirOp::AppendOutErr) {
            dup_to(fd, 2, false, &mut saved)?;
            fds.insert(2);
        }
    }
    Ok(fds)
}

/// An fd to read a here-document from: a pipe holding it, or for a body too big for a pipe
/// (writing it would block), an unlinked temporary file.
fn here_fd(body: &str) -> Result<RawFd, String> {
    let error = |err: io::Error| format!("here-document: {}", crate::error_reason(&err));
    if body.len() <= 4096 {
        let (read, write) = Sys::anon_pipe().map_err(error)?;
        let mut write = unsafe { File::from_raw_fd(write.into()) };
        write.write_all(body.as_bytes()).map_err(error)?;
        return Ok(read.into());
    }
    static COUNT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    let count = COUNT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let path = env::temp_dir().join(format!("slosh-here-{}-{count}", std::process::id()));
    let mut file = OpenOptions::new()
        .read(true)
        .write(true)
        .create_new(true)
        .open(&path)
        .map_err(error)?;
    let _ = std::fs::remove_file(&path);
    file.write_all(body.as_bytes()).map_err(error)?;
    file.rewind().map_err(error)?;
    Ok(file.into_raw_fd())
}
