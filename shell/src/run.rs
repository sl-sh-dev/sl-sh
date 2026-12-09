use crate::builtins::run_builtin;
use crate::command_data::{CommandWithArgs, Run};
use crate::jobs::{Job, JobStatus, Jobs};
use crate::parse::parse_line;
use crate::platform::{FileDesc, Platform, Sys};
use crate::signals::{install_sigint_handler, mask_signals};
use std::io;

pub fn setup_shell_tty(shell_terminal: FileDesc) {
    Sys::terminal_foreground(shell_terminal);

    mask_signals();

    if let Err(err) = Sys::set_self_pgroup() {
        eprintln!("Couldn't put the shell in its own process group: {}\n", err)
    }
    /* Grab control of the terminal.  */
    if let Err(err) = Sys::grab_terminal(shell_terminal) {
        eprintln!("Couldn't grab control of terminal: {err}");
        return;
    }

    if !install_sigint_handler() {
        std::process::exit(1)
    }
}

/// Finish a job run.
///
/// For a foreground job, wait for it and return its exit status (128 plus the signal number if
/// it was killed by a signal).  If it stops (Ctrl-Z) it goes on the jobs list and the status is
/// 128 plus the stop signal, as in sh.  A background job goes on the jobs list and the status is
/// 0, as in sh; its last pid is recorded (see Jobs::last_background_pid).
fn finish_run(background: bool, mut job: Job, jobs: &mut Jobs) -> i32 {
    job.mark_running();
    let status = if background {
        let last_pid = job.pids().last().map(|pid| pid.pid());
        let stealth = job.stealth();
        let id = jobs.push_job(job);
        if let Some(pid) = last_pid {
            jobs.set_last_background_pid(pid);
            // An interactive shell shows the job number and pid: [1] 12345
            if jobs.interactive() && !stealth {
                eprintln!("[{id}] {pid}");
            }
        }
        0
    } else {
        // wait_job only returns None for a job with no processes.
        let status = Sys::wait_job(&mut job).unwrap_or(0);
        if job.status() == JobStatus::Stopped {
            let id = jobs.push_job(job);
            // The terminal shows ^Z, start a new line for the report.
            if jobs.interactive() {
                eprintln!();
            }
            jobs.report_job(id);
        }
        status
    };
    jobs.restore_terminal();
    status
}

/// Run one element of a list (;, && or ||).  As in sh, an error stops only that element: it is
/// reported and counts as status 1, and the rest of the list still runs.
fn run_list_element(run: &Run, jobs: &mut Jobs, force_background: bool) -> i32 {
    run_job(run, jobs, force_background).unwrap_or_else(|err| {
        eprintln!("{}: {err}", crate::shell_name());
        1
    })
}

fn run_command(
    command: &CommandWithArgs,
    jobs: &mut Jobs,
    background: bool,
    stealth: bool,
) -> Result<i32, io::Error> {
    Ok(if let Some(command_name) = command.command(jobs) {
        let command_name = command_name?;
        if let Some(init_alias_run) = jobs.remove_alias(command_name.to_string_lossy()) {
            // need to remove the alias so we don't recurse for alias with a command the same name
            let mut alias_run = init_alias_run.clone();
            for arg in command.args_iter() {
                alias_run.push_arg_end(arg.clone());
            }
            if let Some(stdios) = command.stdios() {
                alias_run.extend_redirs_end(stdios)
            }
            let r = run_job(&alias_run, jobs, background);
            jobs.add_alias_run(command_name.to_string_lossy().to_string(), init_alias_run);
            r?
        } else {
            let mut args = command.args_iter();
            match run_builtin(&command_name, &mut args, jobs) {
                Some(status) => status,
                None => {
                    let mut job = jobs.new_job();
                    job.set_stealth(stealth);
                    job.set_background(background);
                    match Sys::fork_exec(command, &mut job, jobs) {
                        Ok(()) => finish_run(background, job, jobs),
                        Err(err) => {
                            // Make sure we restore the terminal...
                            jobs.restore_terminal();
                            return Err(err);
                        }
                    }
                }
            }
        }
    } else {
        0
    })
}

pub fn run_job(run: &Run, jobs: &mut Jobs, force_background: bool) -> Result<i32, io::Error> {
    let status = match run {
        Run::Command(command) => run_command(command, jobs, force_background, force_background)?,
        Run::BackgroundCommand(command) => run_command(command, jobs, true, false)?,
        Run::Pipe(pipe) => {
            let mut job = jobs.new_job();
            job.set_stealth(force_background);
            // The pipeline is in the background if its last command ends with &.  This has
            // to be known before the first process starts, so it doesn't take the terminal.
            let background = matches!(pipe.last(), Some(Run::BackgroundCommand(_)));
            job.set_background(force_background || background);
            match run_pipe(&pipe[..], &mut job, jobs) {
                Ok(background) => finish_run(force_background || background, job, jobs),
                Err(err) => {
                    // Make sure we restore the terminal...
                    jobs.restore_terminal();
                    return Err(err);
                }
            }
        }
        Run::Sequence(seq) => {
            let mut status = 0;
            for r in seq {
                status = run_list_element(r, jobs, force_background);
            }
            status
        }
        Run::And(seq) => {
            // XXXX should background == true be an error?
            let mut status = 0;
            for r in seq {
                status = run_list_element(r, jobs, force_background);
                if status != 0 {
                    break;
                }
            }
            status
        }
        Run::Or(seq) => {
            // XXXX should background == true be an error?
            let mut status = 0;
            for r in seq {
                status = run_list_element(r, jobs, force_background);
                if status == 0 {
                    break;
                }
            }
            status
        }
        Run::Subshell(sub_run) => {
            let mut job = jobs.new_job();
            job.set_stealth(force_background);
            job.set_background(force_background);
            match Sys::fork_run(sub_run, &mut job, jobs) {
                Ok(()) => finish_run(force_background, job, jobs),
                Err(err) => {
                    // Make sure we restore the terminal...
                    jobs.restore_terminal();
                    return Err(err);
                }
            }
        }
        Run::Empty => 0,
    };
    Ok(status)
}

pub fn run_one_command(command: &str, jobs: &mut Jobs) -> Result<i32, io::Error> {
    // Try to make sense out of whatever crap we get (looking at you fzf-tmux)
    // and make it work.
    let commands = parse_line(jobs, command)?;

    run_job(commands.commands(), jobs, false)
}

fn pipe_command(
    command: &CommandWithArgs,
    next_in: Option<FileDesc>,
    next_out: Option<FileDesc>,
    job: &mut Job,
    jobs: &mut Jobs,
) -> Result<(), io::Error> {
    let mut command = command.clone();
    if let Some(command_name) = command.command(jobs) {
        let command_name = command_name?;
        let name = command_name.to_string_lossy().to_string();
        if let Some(init_alias_run) = jobs.remove_alias(&name) {
            // Remove the alias while it runs, so an alias that uses its own name (alias
            // ls='ls | cat') runs the command instead of expanding again (forever, in a subshell).
            let mut alias_run = init_alias_run.clone();
            alias_run.push_stdin_front(next_in);
            alias_run.push_stdout_front(next_out);
            for arg in command.args_iter() {
                alias_run.push_arg_end(arg.clone());
            }
            if let Some(stdios) = command.stdios() {
                alias_run.extend_redirs_end(stdios)
            }
            let result = match alias_run {
                Run::Command(command) | Run::BackgroundCommand(command) => {
                    Sys::fork_exec(&command, job, jobs)
                }
                _ => Sys::fork_run(&alias_run, job, jobs),
            };
            jobs.add_alias_run(name, init_alias_run);
            result?;
        } else {
            command.push_stdin_front(next_in);
            command.push_stdout_front(next_out);
            Sys::fork_exec(&command, job, jobs)?;
        }
    }
    Ok(())
}

fn run_pipe(new_job: &[Run], job: &mut Job, jobs: &mut Jobs) -> Result<bool, io::Error> {
    let progs = new_job.len();
    let (p_in, p_out) = Sys::anon_pipe()?;
    let mut next_in = Some(p_in);
    let mut next_out = None;
    let mut upcoming_out = p_out;
    let mut background = false;
    for (i, program) in new_job.iter().rev().enumerate() {
        match program {
            Run::Command(command) => {
                pipe_command(command, next_in, next_out, job, jobs)?;
            }
            Run::BackgroundCommand(command) => {
                pipe_command(command, next_in, next_out, job, jobs)?;
                if i == 0 {
                    background = true;
                }
            }
            Run::Subshell(_) => {
                let mut program = program.clone();
                program.push_stdin_front(next_in);
                program.push_stdout_front(next_out);
                if let Run::Subshell(sub_run) = &mut program {
                    // The job keeps the terminal until it is done (finish_run gives it back).
                    match Sys::fork_run(&*sub_run, job, jobs) {
                        Ok(()) => {}
                        Err(err) => {
                            // Make sure we restore the terminal...
                            jobs.restore_terminal();
                            return Err(err);
                        }
                    }
                }
            }
            Run::Pipe(_) | Run::Sequence(_) | Run::And(_) | Run::Or(_) => {
                // Don't think this is expressible with the parser and maybe should be an error?
                let mut program = program.clone();
                program.push_stdin_front(next_in);
                program.push_stdout_front(next_out);
                run_job(&program, jobs, true)?;
            }
            Run::Empty => {}
        }
        // The next command (going backwards) writes into the pipe this one reads.  It reads
        // from a new pipe, unless it is the first command of the pipeline.
        next_out = Some(upcoming_out);
        if i + 2 < progs {
            let (p_in, p_out) = Sys::anon_pipe()?;
            upcoming_out = p_out;
            next_in = Some(p_in);
        } else {
            next_in = None;
        }
    }
    if job.is_empty() {
        Err(io::Error::other("no processes started"))
    } else {
        job.reverse();
        Ok(background)
    }
}
