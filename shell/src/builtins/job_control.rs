//! The job-control built-ins: fg, bg, jobs, wait and kill.

use super::{builtin_error, builtin_warning};
use crate::jobs::{JobStatus, Jobs};
use crate::platform::{Pid, Platform, Sys};
use nix::libc;
use std::ffi::OsString;

/// Turn the arguments into strings (job specs and options are always text).
fn lossy_args(args: Vec<OsString>) -> Vec<String> {
    args.iter()
        .map(|arg| arg.to_string_lossy().to_string())
        .collect()
}

/// fg [job], as in bash: continue the job (the current one by default) in the foreground and
/// wait for it.  Returns its exit status.
pub(super) fn fg(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    if !jobs.job_control() {
        builtin_error("fg", "no job control");
        return 1;
    }
    let args = lossy_args(args);
    let spec = match args.as_slice() {
        [] => "%+",
        [spec] => spec.as_str(),
        _ => {
            builtin_error("fg", "too many arguments");
            return 2;
        }
    };
    jobs.update_jobs();
    let id = match jobs.job_table().find_own(spec) {
        Ok(id) => id,
        Err(err) => {
            builtin_error("fg", err);
            return 1;
        }
    };
    let Some(mut job) = jobs.take_job(id) else {
        builtin_error("fg", format!("{spec}: no such job"));
        return 1;
    };
    if job.all_finished() {
        // It ended before it could be brought back.
        return job.exit_status();
    }
    outln!("{}", job.command());
    let status = match Sys::foreground_job(&mut job) {
        Ok(status) => {
            jobs.terminal_back(&job);
            job.report_killed();
            if job.killed_by(libc::SIGINT) {
                crate::signals::note_interrupt();
                crate::run::interrupt_script(jobs);
            }
            status
        }
        Err(err) => {
            builtin_error("fg", crate::error_reason(&err));
            jobs.restore_terminal();
            jobs.push_job(job);
            return 1;
        }
    };
    if job.status() == JobStatus::Stopped {
        let id = jobs.push_job(job);
        errln!();
        jobs.report_job(id);
    }
    status
}

/// bg [job...], as in bash: continue stopped jobs (the current one by default) in the
/// background.
pub(super) fn bg(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    if !jobs.job_control() {
        builtin_error("bg", "no job control");
        return 1;
    }
    let mut specs = lossy_args(args);
    if specs.is_empty() {
        specs.push("%+".to_string());
    }
    jobs.update_jobs();
    let mut status = 0;
    for spec in specs {
        let id = match jobs.job_table().find_own(&spec) {
            Ok(id) => id,
            Err(err) => {
                builtin_error("bg", err);
                status = 1;
                continue;
            }
        };
        let Some(job) = jobs.get_job_mut(id) else {
            continue;
        };
        if job.status() == JobStatus::Running {
            builtin_error("bg", format!("job {id} already in background"));
            continue;
        }
        if let Err(err) = Sys::background_job(job) {
            builtin_error("bg", crate::error_reason(&err));
            status = 1;
            continue;
        }
        let command = job.command();
        outln!("[{id}]+ {command} &");
    }
    status
}

/// jobs [-lp] [job...], as in bash: list the jobs.
pub(super) fn jobs_builtin(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut long = false;
    let mut pids_only = false;
    let mut specs = Vec::new();
    let mut options = true;
    for arg in lossy_args(args) {
        match arg.strip_prefix('-') {
            // `--` ends the options (L18).
            Some("-") if options && specs.is_empty() => options = false,
            Some(opts) if !opts.is_empty() && options && specs.is_empty() => {
                for opt in opts.chars() {
                    match opt {
                        'l' => long = true,
                        'p' => pids_only = true,
                        _ => {
                            builtin_error("jobs", format!("-{opt}: invalid option"));
                            errln!("jobs: usage: jobs [-lp] [jobspec ...]");
                            return 2;
                        }
                    }
                }
            }
            _ => specs.push(arg),
        }
    }
    jobs.update_jobs();
    let mut status = 0;
    let ids = if specs.is_empty() {
        jobs.job_ids()
    } else {
        let mut ids = Vec::new();
        for spec in specs {
            match jobs.job_table().find(&spec) {
                Ok(id) => ids.push(id),
                Err(err) => {
                    builtin_error("jobs", err);
                    status = 1;
                }
            }
        }
        ids
    };
    jobs.print_jobs(&ids, long, pids_only);
    status
}

/// wait [pid|job...], as in sh: wait for the given jobs (every job by default).  Returns the
/// status of the last operand (0 with no arguments): 127 for an unknown pid or job, 1 for one
/// that isn't a pid, 130 if interrupted.
pub(super) fn wait(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    jobs.update_jobs();
    let mut args = lossy_args(args);
    // No options; `--` ends them (L18), as in bash and dash.
    match args.first().map(String::as_str) {
        Some("--") => {
            args.remove(0);
        }
        Some(arg) if arg.len() > 1 && arg.starts_with('-') => {
            builtin_error("wait", format!("{arg}: invalid option"));
            errln!("wait: usage: wait [id ...]");
            return 2;
        }
        _ => {}
    }
    if args.is_empty() {
        for id in jobs.job_table().own_ids() {
            if let Err(status) = wait_for(id, jobs) {
                return status;
            }
        }
        return 0;
    }
    // The last operand's status is wait's (POSIX, bash).  Each operand is looked up when its
    // turn comes, after the waits before it, as in bash: a job waited for by pid is gone
    // (`wait $p $p` is 127), one waited for by a job spec is found again, by the spec or a pid
    // (`wait %1 %1`, `wait %1 $p`).
    let mut status = 0;
    let mut by_spec: Vec<(&str, Vec<Pid>, i32)> = Vec::new();
    for arg in &args {
        let id = if arg.starts_with('%') {
            match jobs.job_table().find_own(arg) {
                Ok(id) => id,
                Err(err) => {
                    status = match by_spec.iter().find(|(spec, _, _)| spec == arg) {
                        Some(&(_, _, again)) => again,
                        None => {
                            builtin_error("wait", err);
                            127
                        }
                    };
                    continue;
                }
            }
        } else {
            let Ok(pid) = arg.parse::<i32>() else {
                // Not a pid at all: 1, as bash (127 is for a pid it doesn't know).
                builtin_error("wait", format!("`{arg}': not a pid or valid job spec"));
                status = 1;
                continue;
            };
            let pid = Sys::pid_from_raw(pid);
            let table = jobs.job_table_mut();
            match table.job_for_pid(pid) {
                Some(id) => id,
                None if let Some(&(_, _, again)) =
                    by_spec.iter().find(|(_, pids, _)| pids.contains(&pid)) =>
                {
                    status = again;
                    continue;
                }
                None => {
                    // A pid whose job already left the list keeps its status for one wait.
                    status = table.take_finished_status(pid).unwrap_or_else(|| {
                        builtin_error("wait", format!("pid {pid} is not a child of this shell"));
                        127
                    });
                    continue;
                }
            }
        };
        let pids: Vec<Pid> = jobs
            .job_table()
            .get(id)
            .map(|job| job.pids().iter().map(|proc| proc.pid()).collect())
            .unwrap_or_default();
        match wait_for(id, jobs) {
            Ok(job_status) => status = job_status,
            Err(interrupted) => return interrupted,
        }
        if arg.starts_with('%') {
            by_spec.push((arg, pids, status));
        }
    }
    status
}

/// Wait for job id (for the wait built-in): Ok with its status, or Err with wait's status if a
/// signal interrupted it.
fn wait_for(id: u32, jobs: &mut Jobs) -> Result<i32, i32> {
    let Some(mut job) = jobs.take_job(id) else {
        return Ok(0);
    };
    if job.all_finished() {
        return Ok(job.exit_status());
    }
    if job.status() == JobStatus::Stopped {
        // It would never end (until continued): don't wait, as bash.  (Its stop was already
        // reported, so waitpid wouldn't see it again.)
        builtin_warning("wait", format!("job {id} stopped"));
        let status = 128 + job.stop_signal();
        jobs.push_job(job);
        return Ok(status);
    }
    match Sys::wait_job_interruptible(&mut job) {
        Some(status) => {
            if job.status() == JobStatus::Stopped {
                jobs.push_job(job);
            }
            Ok(status)
        }
        None => {
            jobs.push_job(job);
            // A trapped signal: wait returns 128 plus it, and its trap runs (after wait).
            if let Some(sig) = crate::signals::pending_trap()
                && sig != libc::SIGINT
            {
                return Err(128 + sig);
            }
            // Interrupted (SIGINT); the job keeps running, and the shell stops what it is
            // running (a loop, the rest of the line).
            crate::signals::note_interrupt();
            Err(130)
        }
    }
}

/// Print the signal names for `kill -l`: the bare names, as POSIX asks, on one line as in
/// `bash --posix` (L19; bash's table is for `trap -l`, see print_signal_table).
fn print_signal_names() {
    let names: Vec<String> = Sys::signal_names()
        .iter()
        .map(|(_, name)| name.clone())
        .collect();
    outln!("{}", names.join(" "));
}

/// Print the signals for `trap -l`, as bash does (` 1) SIGHUP` in columns).
pub(crate) fn print_signal_table() {
    let names = Sys::signal_names();
    for row in names.chunks(5) {
        let line: Vec<String> = row
            .iter()
            .map(|(num, name)| format!("{num:>2}) SIG{name:<10}"))
            .collect();
        outln!("{}", line.join("\t").trim_end());
    }
}

/// kill [-s SIG | -n NUM | -SIG] pid|job...  or  kill -l [status], as in bash.  A job is
/// signalled as a whole (its process group); a stopped job is also continued so it gets the
/// signal.
pub(super) fn kill(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    const USAGE: &str = "kill: usage: kill [-s sigspec | -n signum | -sigspec] pid | jobspec ... or kill -l [sigspec]";
    let args = lossy_args(args);
    let mut signal = Sys::signal_number("TERM").unwrap_or(15);
    let mut rest = args.as_slice();
    match rest {
        [] => {
            errln!("{USAGE}");
            return 2;
        }
        [opt, more @ ..] if opt == "-l" || opt == "-L" => {
            if more.is_empty() {
                print_signal_names();
                return 0;
            }
            let mut status = 0;
            for spec in more {
                // A number is a signal number or an exit status (128 + signal).
                let num = spec
                    .parse::<i32>()
                    .map(|n| if n > 128 { n - 128 } else { n });
                match num {
                    // 0 is the EXIT condition (as bash and yash).
                    Ok(0) => outln!("EXIT"),
                    Ok(num) => match Sys::signal_names().iter().find(|(n, _)| *n == num) {
                        Some((_, name)) => outln!("{name}"),
                        None => {
                            builtin_error("kill", format!("{spec}: invalid signal specification"));
                            status = 1;
                        }
                    },
                    Err(_) => match Sys::signal_number(spec) {
                        Some(num) => outln!("{num}"),
                        None => {
                            builtin_error("kill", format!("{spec}: invalid signal specification"));
                            status = 1;
                        }
                    },
                }
            }
            return status;
        }
        [opt, sig, more @ ..] if opt == "-s" || opt == "-n" => {
            match Sys::signal_number(sig) {
                Some(num) => signal = num,
                None => {
                    builtin_error("kill", format!("{sig}: invalid signal specification"));
                    return 1;
                }
            }
            rest = more;
        }
        [opt, more @ ..] if opt == "--" => rest = more,
        // -sKILL, -n9: the operand in the same word (L18), if it is a signal (-sys isn't).
        [opt, more @ ..]
            if (opt.starts_with("-s") || opt.starts_with("-n"))
                && opt.len() > 2
                && Sys::signal_number(&opt[2..]).is_some() =>
        {
            signal = Sys::signal_number(&opt[2..]).unwrap_or(signal);
            rest = more;
        }
        // -9 and -KILL are signals (a negative pid, a process group, needs -- first).
        [opt, more @ ..] if opt.len() > 1 && opt.starts_with('-') => {
            match Sys::signal_number(&opt[1..]) {
                Some(num) => signal = num,
                None => {
                    builtin_error(
                        "kill",
                        format!("{}: invalid signal specification", &opt[1..]),
                    );
                    return 1;
                }
            }
            rest = more;
        }
        _ => {}
    }
    if let [opt, more @ ..] = rest
        && opt == "--"
    {
        rest = more;
    }
    if rest.is_empty() {
        errln!("{USAGE}");
        return 2;
    }
    let cont = Sys::signal_number("CONT").unwrap_or(0);
    // A stopped job is continued after TERM or HUP (as bash), so it can act on them; not after
    // others (kill -STOP %1 on a stopped job leaves it stopped).
    let wakes = [
        Sys::signal_number("TERM").unwrap_or(0),
        Sys::signal_number("HUP").unwrap_or(0),
    ];
    let mut status = 0;
    for target in rest {
        let result = if target.starts_with('%') {
            jobs.update_jobs();
            match jobs.job_table().find_own(target) {
                Ok(id) => match jobs.get_job_mut(id) {
                    Some(job) => {
                        let stopped = job.status() == JobStatus::Stopped && wakes.contains(&signal);
                        let pids: Vec<i32> = if job.interactive() {
                            vec![-i32::from(job.pgid())]
                        } else {
                            job.pids()
                                .iter()
                                .filter(|proc| !proc.finished())
                                .map(|proc| i32::from(proc.pid()))
                                .collect()
                        };
                        let mut result = Ok(());
                        for pid in pids {
                            result = result.and(Sys::send_signal(pid, signal));
                            if stopped {
                                let _ = Sys::send_signal(pid, cont);
                            }
                        }
                        result.map_err(|err| format!("{target}: {}", crate::error_reason(&err)))
                    }
                    None => Err(format!("{target}: no such job")),
                },
                Err(err) => Err(err),
            }
        } else {
            match target.parse::<i32>() {
                Ok(pid) => Sys::send_signal(pid, signal)
                    .map_err(|err| format!("({pid}) - {}", crate::error_reason(&err))),
                Err(_) => Err(format!("`{target}': not a pid or valid job spec")),
            }
        };
        if let Err(err) = result {
            builtin_error("kill", err);
            status = 1;
        }
    }
    status
}
