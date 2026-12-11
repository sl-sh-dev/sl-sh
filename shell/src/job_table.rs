//! The job table: the jobs the shell started in the background or that stopped, which `jobs`,
//! `fg`, `bg`, `kill %n` and `wait` work on, and the statuses of finished ones that `wait pid`
//! can still collect.
//!
//! It knows nothing of processes itself: JobTable::update is given the function that polls one
//! (Platform::try_wait_pid in the shell, a stand-in in the tests).

use crate::platform::{OsSignal, Pid, Platform, Sys};
use std::collections::VecDeque;
use std::fmt;

/// Status of a Job.
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub(crate) enum JobStatus {
    /// New job, not initialized.
    New,
    /// Running job.
    Running,
    /// Job is paused in background.
    Stopped,
    /// Job is done.
    Done,
}

impl fmt::Display for JobStatus {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            JobStatus::New => write!(f, "New"),
            JobStatus::Running => write!(f, "Running"),
            JobStatus::Stopped => write!(f, "Stopped"),
            JobStatus::Done => write!(f, "Done"),
        }
    }
}

/// Status of a process that is part of a job.
#[derive(Copy, Clone, Debug)]
pub(crate) enum PidStatus {
    /// Process is running (or stopped), contains the pid.
    Running(Pid),
    /// Process is done, contains the pid and status code.
    Done(Pid, i32), // pid, status
    /// Process had an error, no status code available.  Contains the pid.
    Error(Pid),
    /// Process was killed by a signal.  Contains the pid and the signal.
    Signaled(Pid, OsSignal),
}

impl PidStatus {
    pub(crate) fn pid(&self) -> Pid {
        match self {
            PidStatus::Running(pid) => *pid,
            PidStatus::Done(pid, _) => *pid,
            PidStatus::Error(pid) => *pid,
            PidStatus::Signaled(pid, _) => *pid,
        }
    }

    /// True if the process has finished (exited, was killed or can't be waited for).
    pub(crate) fn finished(&self) -> bool {
        !matches!(self, PidStatus::Running(_))
    }

    /// The sh exit status of a finished process: its exit code, or 128 plus the signal that
    /// killed it.
    pub(crate) fn exit_status(&self) -> i32 {
        match self {
            PidStatus::Done(_, status) => *status,
            PidStatus::Signaled(_, signal) => 128 + signal,
            // The status was lost (the wait failed), treat it as a failure.
            PidStatus::Error(_) | PidStatus::Running(_) => 1,
        }
    }
}

#[derive(Clone, Debug)]
pub struct Job {
    /// The job number shown to the user, 0 until the job goes on the jobs list (and always 0
    /// for a stealth job).
    id: u32,
    pgid: Pid,
    pids: Vec<PidStatus>,
    names: Vec<String>,
    status: JobStatus,
    /// Job control: the job gets its own process group (and the terminal, if in the
    /// foreground).  Without it the processes stay in the shell's process group.
    interactive: bool,
    /// The signal that stopped it last (SIGTSTP, SIGSTOP...).
    stop_signal: i32,
    background: bool,
    stealth: bool, // If true don't report when background job ends.
    /// set -o pipefail when it started: its status is that of its last process that failed.
    pub(crate) pipefail: bool,
    /// The parent shell's job, seen from a subshell: listed by `jobs`, but not this shell's
    /// child, so it can't be waited for, signalled as `%n`, or polled (see
    /// JobTable::enter_subshell).
    inherited: bool,
}

impl Job {
    /// Create a new empty job.
    pub(crate) fn new(shell_pid: Pid, interactive: bool) -> Self {
        Self {
            id: 0,
            pgid: shell_pid,
            pids: vec![],
            names: vec![],
            status: JobStatus::New,
            interactive,
            stop_signal: nix::libc::SIGTSTP,
            background: false,
            stealth: false,
            pipefail: false,
            inherited: false,
        }
    }

    /// The job number (0 until it goes on the list, and for a stealth job).
    pub(crate) fn id(&self) -> u32 {
        self.id
    }

    /// True if this job is empty (contains no processes).
    pub(crate) fn is_empty(&self) -> bool {
        self.pids.is_empty()
    }

    /// The process group id for the job.  Should be equal to the first pid.
    pub(crate) fn pgid(&self) -> Pid {
        self.pgid
    }

    /// Pids with status that make up a job.
    pub(crate) fn pids(&self) -> &[PidStatus] {
        &self.pids[..]
    }

    /// Status of this job.
    pub(crate) fn status(&self) -> JobStatus {
        self.status
    }

    /// Mark the job as stopped.
    pub(crate) fn mark_stopped(&mut self, signal: i32) {
        self.status = JobStatus::Stopped;
        self.stop_signal = signal;
    }

    /// The signal that stopped the job (for its status, 128 plus it).
    pub(crate) fn stop_signal(&self) -> i32 {
        self.stop_signal
    }

    /// After a foreground job: if a signal killed it (its last process), other than SIGINT
    /// and SIGPIPE, say so on stderr, as dash (`Killed: 9`).
    pub(crate) fn report_killed(&self) {
        if let Some(PidStatus::Signaled(_, signal)) = self.pids.last()
            && *signal != nix::libc::SIGINT
            && *signal != nix::libc::SIGPIPE
        {
            errln!("{}", Sys::signal_description(*signal));
        }
    }

    /// True if a process of the job was killed by a signal.
    pub(crate) fn signaled(&self) -> bool {
        self.pids
            .iter()
            .any(|pid| matches!(pid, PidStatus::Signaled(..)))
    }

    /// Mark the job as running.
    pub(crate) fn mark_running(&mut self) {
        self.status = JobStatus::Running;
    }

    /// Mark the job status to done.
    pub(crate) fn mark_done(&mut self) {
        self.status = JobStatus::Done;
    }

    /// Add pid to list of pids as Running with name (the command text).
    /// If the pid list is currently empty record this pid as the pgid (process group) for the job.
    pub(crate) fn add_process(&mut self, pid: Pid, name: impl Into<String>) {
        if self.pids.is_empty() {
            self.pgid = pid;
        }
        self.pids.push(PidStatus::Running(pid));
        self.names.push(name.into());
    }

    fn set_pid_status(&mut self, pid: Pid, status: PidStatus) {
        // A pid that is not part of the job is ignored (it can't be updated).
        if let Some(proc) = self.pids.iter_mut().find(|proc| proc.pid() == pid) {
            *proc = status;
        }
    }

    /// Move the process pid to the done state with status.
    pub(crate) fn process_done(&mut self, pid: Pid, status: i32) {
        self.set_pid_status(pid, PidStatus::Done(pid, status));
    }

    /// Move the process pid to the error state.
    pub(crate) fn process_error(&mut self, pid: Pid) {
        self.set_pid_status(pid, PidStatus::Error(pid));
    }

    /// Move the process pid to the signaled (killed) state.
    pub(crate) fn process_signaled(&mut self, pid: Pid, signal: OsSignal) {
        self.set_pid_status(pid, PidStatus::Signaled(pid, signal));
    }

    /// True if a process of the job was killed by signal.
    pub(crate) fn killed_by(&self, signal: OsSignal) -> bool {
        self.pids
            .iter()
            .any(|pid| matches!(pid, PidStatus::Signaled(_, sig) if *sig == signal))
    }

    /// True if every process in the job has finished.
    pub(crate) fn all_finished(&self) -> bool {
        self.pids.iter().all(PidStatus::finished)
    }

    /// The exit status of a finished job: the status of its last process, as sh does for a
    /// pipeline; with pipefail, of its last process that failed (0 if none did).
    pub(crate) fn exit_status(&self) -> i32 {
        if self.pipefail {
            self.pids
                .iter()
                .rev()
                .map(PidStatus::exit_status)
                .find(|status| *status != 0)
                .unwrap_or(0)
        } else {
            self.pids.last().map(PidStatus::exit_status).unwrap_or(0)
        }
    }

    /// Set the stealth flag, if true then do NOT print out when a background job ends (be stealthy...).
    /// A stealth job is not shown by `jobs` and has no job number.
    pub(crate) fn set_stealth(&mut self, stealth: bool) {
        self.stealth = stealth;
    }

    /// Is this a stealth job (do not report when complete if in the background)?
    pub(crate) fn stealth(&self) -> bool {
        self.stealth
    }

    /// Is this job under job control (its own process group)?
    pub(crate) fn interactive(&self) -> bool {
        self.interactive
    }

    /// Turn job control off for this job: its processes stay in the shell's process group and
    /// never take the terminal (used for command substitution, as in sh).
    pub(crate) fn set_no_job_control(&mut self) {
        self.interactive = false;
    }

    /// Set whether the job runs in the background (a background job never takes the terminal).
    pub(crate) fn set_background(&mut self, background: bool) {
        self.background = background;
    }

    /// Does this job run in the background?
    pub(crate) fn background(&self) -> bool {
        self.background
    }

    /// The command line of the job (the commands of a pipeline joined with `|`).
    pub(crate) fn command(&self) -> String {
        self.names.join(" | ")
    }

    /// The status as bash shows it: Running, Stopped, Done, `Exit 2`, or the description of the
    /// signal that killed the job.
    pub(crate) fn status_text(&self) -> String {
        match self.status {
            JobStatus::New | JobStatus::Running => "Running".to_string(),
            JobStatus::Stopped => "Stopped".to_string(),
            JobStatus::Done => match self.pids.last() {
                Some(PidStatus::Done(_, 0)) | None => "Done".to_string(),
                Some(PidStatus::Done(_, status)) => format!("Exit {status}"),
                Some(PidStatus::Signaled(_, signal)) => Sys::signal_description(*signal),
                Some(PidStatus::Error(_)) | Some(PidStatus::Running(_)) => "Done".to_string(),
            },
        }
    }

    /// The line `jobs` prints for this job, as in bash: `[1]+  Running    sleep 10 &`.  mark is
    /// '+' for the current job, '-' for the previous one, otherwise ' '.  With long, the process
    /// group id is shown too.
    pub(crate) fn report_line(&self, mark: char, long: bool) -> String {
        let pid = if long {
            format!(" {}", self.pgid)
        } else {
            " ".to_string()
        };
        let amp = if self.status == JobStatus::Running {
            " &"
        } else {
            ""
        };
        format!(
            "[{}]{mark}{pid} {:<22}  {}{amp}",
            self.id,
            self.status_text(),
            self.command()
        )
    }
}

/// How many statuses of finished jobs are kept for `wait pid` once the jobs have left the list
/// (bash keeps about as many as the child process limit).
const FINISHED_KEPT: usize = 1024;

/// The jobs on the list and what `%+`, `%-` and `wait pid` refer to.
#[derive(Default)]
pub(crate) struct JobTable {
    jobs: Vec<Job>,
    /// Job numbers from the oldest to the most recent use (see ranked).
    recent: Vec<u32>,
    /// (pid, status) of processes of finished jobs that left the list without `wait` collecting
    /// them (reported by `jobs`, or dropped at the prompt), oldest first: `wait pid` still
    /// returns the status once, as in bash.
    finished: VecDeque<(Pid, i32)>,
}

impl JobTable {
    /// Put a job on the list (a background or stopped job) and return its job number.  A job
    /// gets the number after the highest one in use, as in bash; a stealth job gets none.
    pub(crate) fn push(&mut self, mut job: Job) -> u32 {
        // A pid the system hands out again is the new process's now.
        self.finished
            .retain(|(pid, _)| !job.pids.iter().any(|proc| proc.pid() == *pid));
        if !job.stealth {
            if job.id == 0 {
                job.id = self.jobs.iter().map(|job| job.id).max().unwrap_or(0) + 1;
            }
            self.make_current(job.id);
        }
        let id = job.id;
        self.jobs.push(job);
        id
    }

    /// Job id was just used (started, stopped, brought back): the most recent.
    fn make_current(&mut self, id: u32) {
        self.recent.retain(|recent| *recent != id);
        self.recent.push(id);
    }

    /// The visible jobs from the current job (`%+`) down: as in sh, a stopped job comes before
    /// a running one (Ctrl-Z, then `cmd &`, then `fg` brings back the stopped job), and among
    /// those the most recently used first.
    fn ranked(&self) -> Vec<u32> {
        let stopped = |id: u32| {
            self.jobs
                .iter()
                .any(|job| job.id == id && job.status == JobStatus::Stopped)
        };
        let mut ranked: Vec<u32> = self.recent.iter().rev().copied().collect();
        // (Stable: the order of use stays within each group.)
        ranked.sort_by_key(|id| !stopped(*id));
        ranked
    }

    /// The mark `jobs` shows for job id: '+' for the current job, '-' for the previous one.
    pub(crate) fn mark(&self, id: u32) -> char {
        match self.ranked().iter().position(|ranked| *ranked == id) {
            Some(0) => '+',
            Some(1) => '-',
            _ => ' ',
        }
    }

    /// Take a job off the list (to wait for it or bring it to the foreground; push puts it
    /// back).  Its status is not kept for `wait pid`: whoever takes it reports it.
    pub(crate) fn take(&mut self, id: u32) -> Option<Job> {
        let index = self
            .jobs
            .iter()
            .position(|job| job.id == id && !job.stealth)?;
        self.recent.retain(|recent| *recent != id);
        Some(self.jobs.remove(index))
    }

    /// Take a finished job off the list once it has been reported (`jobs`, the prompt), keeping
    /// its processes' statuses for `wait pid`.
    pub(crate) fn take_reported(&mut self, id: u32) {
        if let Some(job) = self.take(id) {
            self.remember(&job);
        }
    }

    fn remember(&mut self, job: &Job) {
        if job.inherited {
            return;
        }
        for proc in &job.pids {
            self.finished.retain(|(pid, _)| *pid != proc.pid());
            self.finished.push_back((proc.pid(), proc.exit_status()));
        }
        while self.finished.len() > FINISHED_KEPT {
            self.finished.pop_front();
        }
    }

    /// The status of pid, a process of a finished job that left the list without being waited
    /// for; once (it is forgotten then).
    pub(crate) fn take_finished_status(&mut self, pid: Pid) -> Option<i32> {
        let index = self.finished.iter().position(|(p, _)| *p == pid)?;
        self.finished.remove(index).map(|(_, status)| status)
    }

    /// The visible job with number id.
    pub(crate) fn get(&self, id: u32) -> Option<&Job> {
        self.jobs.iter().find(|job| job.id == id && !job.stealth)
    }

    /// The visible job with number id.
    pub(crate) fn get_mut(&mut self, id: u32) -> Option<&mut Job> {
        self.jobs
            .iter_mut()
            .find(|job| job.id == id && !job.stealth)
    }

    /// Every job on the list, stealth ones too.
    pub(crate) fn iter(&self) -> impl Iterator<Item = &Job> {
        self.jobs.iter()
    }

    /// Is there a job whose processes haven't all been seen to finish?
    pub(crate) fn any_unfinished(&self) -> bool {
        self.jobs
            .iter()
            .any(|job| !job.inherited && job.status != JobStatus::Done)
    }

    /// The numbers of the visible jobs, in order (with the parent's in a subshell, for `jobs`).
    pub(crate) fn ids(&self) -> Vec<u32> {
        let mut ids: Vec<u32> = self
            .jobs
            .iter()
            .filter(|job| !job.stealth)
            .map(|job| job.id)
            .collect();
        ids.sort();
        ids
    }

    /// ids without the parent's jobs in a subshell: the jobs this shell can wait for.
    pub(crate) fn own_ids(&self) -> Vec<u32> {
        let mut ids = self.ids();
        ids.retain(|id| self.get(*id).is_some_and(|job| !job.inherited));
        ids
    }

    /// The number of the job with pid as one of its processes: the newest such job (a pid can
    /// come back, and an old finished job must not hide the running one).  Not the parent's
    /// jobs in a subshell.
    pub(crate) fn job_for_pid(&self, pid: Pid) -> Option<u32> {
        self.jobs
            .iter()
            .rev()
            .find(|job| {
                !job.stealth && !job.inherited && job.pids.iter().any(|proc| proc.pid() == pid)
            })
            .map(|job| job.id)
    }

    /// Find the job for a job spec, as bash does: `%n` or `n` (job number), `%%`, `%+` or `%`
    /// (current job), `%-` (previous job), `%name` (the job whose command starts with name) or
    /// `%?text` (the job whose command contains text).
    pub(crate) fn find(&self, spec: &str) -> Result<u32, String> {
        let no_job = || format!("{spec}: no such job");
        let visible = || self.jobs.iter().filter(|job| !job.stealth);
        let spec_body = spec.strip_prefix('%').unwrap_or(spec);
        if let Ok(id) = spec_body.parse::<u32>() {
            return visible()
                .find(|job| job.id == id)
                .map(|job| job.id)
                .ok_or_else(no_job);
        }
        if !spec.starts_with('%') {
            return Err(no_job());
        }
        match spec_body {
            "" | "%" | "+" => self
                .ranked()
                .first()
                .copied()
                .ok_or_else(|| "current: no such job".to_string()),
            "-" => {
                let ranked = self.ranked();
                ranked
                    .get(1)
                    .or(ranked.first())
                    .copied()
                    .ok_or_else(|| "previous: no such job".to_string())
            }
            _ => {
                let matches: Vec<u32> = if let Some(text) = spec_body.strip_prefix('?') {
                    visible()
                        .filter(|job| job.command().contains(text))
                        .map(|job| job.id)
                        .collect()
                } else {
                    visible()
                        .filter(|job| job.command().starts_with(spec_body))
                        .map(|job| job.id)
                        .collect()
                };
                match matches.as_slice() {
                    [id] => Ok(*id),
                    [] => Err(no_job()),
                    _ => Err(format!("{spec}: ambiguous job spec")),
                }
            }
        }
    }

    /// find, for `kill`, `wait`, `fg` and `bg`: in a subshell the parent's jobs are not this
    /// shell's to act on, as in bash ("no such job").
    pub(crate) fn find_own(&self, spec: &str) -> Result<u32, String> {
        let id = self.find(spec)?;
        match self.get(id) {
            Some(job) if job.inherited => Err(format!("{spec}: no such job")),
            _ => Ok(id),
        }
    }

    /// Check every job: poll(pid, job) records what happened to each of its unfinished
    /// processes (without blocking).  Returns the numbers of the jobs that stopped since the
    /// last check; they become the current job.
    pub(crate) fn update(&mut self, mut poll: impl FnMut(Pid, &mut Job)) -> Vec<u32> {
        let mut stopped = Vec::new();
        for job in self.jobs.iter_mut() {
            if job.status == JobStatus::Done || job.inherited {
                continue;
            }
            let was = job.status;
            let pids: Vec<Pid> = job
                .pids
                .iter()
                .filter(|proc| !proc.finished())
                .map(|proc| proc.pid())
                .collect();
            for pid in pids {
                poll(pid, job);
            }
            if job.all_finished() {
                job.mark_done();
            } else if job.status == JobStatus::Stopped && was != JobStatus::Stopped && !job.stealth
            {
                // A hidden job (from the Lisp sh) has no number, so it can't be current.
                stopped.push(job.id);
            }
        }
        for id in &stopped {
            self.make_current(*id);
        }
        stopped
    }

    /// Drop the finished jobs that need no report: the stealth ones, and with all every
    /// finished one (an interactive shell, after reporting them).  Their statuses are kept for
    /// `wait pid`.
    pub(crate) fn drop_done(&mut self, all: bool) {
        let done: Vec<usize> = (0..self.jobs.len())
            .filter(|i| {
                let job = &self.jobs[*i];
                job.status == JobStatus::Done && (all || job.stealth)
            })
            .collect();
        for i in done.into_iter().rev() {
            let job = self.jobs.remove(i);
            if !job.stealth {
                self.recent.retain(|recent| *recent != job.id);
            }
            self.remember(&job);
        }
    }

    /// The shell forked a subshell, which this is now: the parent's finished jobs are the
    /// parent's to report and are dropped; the others stay to be listed by `jobs` (so
    /// `$(jobs -p)` counts the jobs running, as in bash), with the status they had, but they
    /// are not this shell's children: it never polls them, and `kill %n`, `wait` and `fg` don't
    /// find them.
    pub(crate) fn enter_subshell(&mut self) {
        self.jobs
            .retain(|job| !job.stealth && job.status != JobStatus::Done);
        for job in &mut self.jobs {
            job.inherited = true;
        }
        let ids: Vec<u32> = self.jobs.iter().map(|job| job.id).collect();
        self.recent.retain(|id| ids.contains(id));
        self.finished.clear();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn pid(n: i32) -> Pid {
        Sys::pid_from_raw(n)
    }

    /// A running job of one process (pid n) named name.
    fn job(n: i32, name: &str) -> Job {
        let mut job = Job::new(pid(n), true);
        job.add_process(pid(n), name);
        job.mark_running();
        job
    }

    /// Poll as if each process in done had exited with its status, and each in stopped had
    /// stopped.
    fn poll<'a>(done: &'a [(i32, i32)], stopped: &'a [i32]) -> impl FnMut(Pid, &mut Job) + 'a {
        move |p, job| {
            if let Some((_, status)) = done.iter().find(|(n, _)| pid(*n) == p) {
                job.process_done(p, *status);
            } else if stopped.iter().any(|n| pid(*n) == p) {
                job.mark_stopped(nix::libc::SIGTSTP);
            }
        }
    }

    #[test]
    fn numbers_and_specs() {
        let mut table = JobTable::default();
        assert_eq!(table.push(job(100, "sleep 10")), 1);
        assert_eq!(table.push(job(101, "vi notes")), 2);
        assert_eq!(table.push(job(102, "sleep 20")), 3);
        assert_eq!(table.find("%%"), Ok(3));
        assert_eq!(table.find("%+"), Ok(3));
        assert_eq!(table.find("%"), Ok(3));
        assert_eq!(table.find("%-"), Ok(2));
        assert_eq!(table.find("%1"), Ok(1));
        assert_eq!(table.find("2"), Ok(2));
        assert_eq!(table.find("%vi"), Ok(2));
        assert_eq!(table.find("%?notes"), Ok(2));
        assert!(table.find("%sleep").unwrap_err().contains("ambiguous"));
        assert!(table.find("%9").unwrap_err().contains("no such job"));
        assert!(table.find("x").is_err());
        assert_eq!(table.mark(3), '+');
        assert_eq!(table.mark(2), '-');
        assert_eq!(table.mark(1), ' ');
        // The highest number goes when its job leaves, and is given again.
        table.take(3);
        assert_eq!(table.push(job(103, "make")), 3);
        assert_eq!(table.ids(), vec![1, 2, 3]);
    }

    #[test]
    fn a_stopped_job_stays_current_when_one_starts_in_the_background() {
        let mut table = JobTable::default();
        table.push(job(100, "sleep 100"));
        let stopped = table.update(poll(&[], &[100]));
        assert_eq!(stopped, vec![1]);
        // Ctrl-Z, then `sleep 200 &`: fg and bg still mean the stopped job.
        table.push(job(101, "sleep 200"));
        assert_eq!(table.find("%+"), Ok(1));
        assert_eq!(table.find("%-"), Ok(2));
        assert_eq!(table.mark(1), '+');
        // Once it runs again, the most recent job is current.
        table.get_mut(1).unwrap().mark_running();
        assert_eq!(table.find("%+"), Ok(2));
    }

    #[test]
    fn finished_statuses_are_kept_for_wait_once() {
        let mut table = JobTable::default();
        table.push(job(100, "a"));
        table.push(job(101, "b"));
        table.update(poll(&[(100, 3), (101, 4)], &[]));
        // A script keeps finished jobs until they are reported.
        table.drop_done(false);
        assert_eq!(table.ids(), vec![1, 2]);
        // `jobs` reported job 1: its status stays for `wait pid`, once.
        table.take_reported(1);
        assert_eq!(table.job_for_pid(pid(100)), None);
        assert_eq!(table.take_finished_status(pid(100)), Some(3));
        assert_eq!(table.take_finished_status(pid(100)), None);
        // `wait` took job 2 itself: nothing is kept.
        let waited = table.take(2).unwrap();
        assert_eq!(waited.exit_status(), 4);
        assert_eq!(table.take_finished_status(pid(101)), None);
        // An interactive shell drops them after reporting; the statuses stay.
        table.push(job(102, "c"));
        table.update(poll(&[(102, 0)], &[]));
        table.drop_done(true);
        assert!(table.ids().is_empty());
        assert_eq!(table.take_finished_status(pid(102)), Some(0));
    }

    #[test]
    fn stealth_jobs_are_dropped_and_not_listed() {
        let mut table = JobTable::default();
        let mut hidden = job(100, "lisp");
        hidden.set_stealth(true);
        assert_eq!(table.push(hidden), 0);
        assert!(table.ids().is_empty());
        table.update(poll(&[(100, 0)], &[]));
        table.drop_done(false);
        assert_eq!(table.iter().count(), 0);
    }

    #[test]
    fn a_reused_pid_means_the_newest_job() {
        let mut table = JobTable::default();
        table.push(job(100, "old"));
        table.update(poll(&[(100, 1)], &[]));
        // The finished job was never waited for; the system gives its pid to a new job.
        table.push(job(100, "new"));
        assert_eq!(table.job_for_pid(pid(100)), Some(2));
        // And a remembered status of that pid is the old process's, forgotten.
        table.take_reported(1);
        table.take_finished_status(pid(100));
        table.push(job(200, "x"));
        table.update(poll(&[(200, 5)], &[]));
        table.take_reported(3);
        table.push(job(200, "y"));
        assert_eq!(table.take_finished_status(pid(200)), None);
    }

    #[test]
    fn the_finished_statuses_kept_are_capped() {
        let mut table = JobTable::default();
        for n in 0..(FINISHED_KEPT as i32 + 10) {
            let id = table.push(job(1000 + n, "x"));
            table.update(poll(&[(1000 + n, 0)], &[]));
            table.take_reported(id);
        }
        assert_eq!(table.finished.len(), FINISHED_KEPT);
        assert_eq!(table.take_finished_status(pid(1000)), None);
        assert_eq!(
            table.take_finished_status(pid(1000 + FINISHED_KEPT as i32 + 9)),
            Some(0)
        );
    }

    #[test]
    fn a_subshell_lists_the_parents_jobs_but_does_not_own_them() {
        let mut table = JobTable::default();
        table.push(job(100, "running"));
        table.push(job(101, "finished"));
        table.update(poll(&[(101, 0)], &[]));
        table.take_reported(2);
        table.push(job(102, "done, not reported"));
        table.update(poll(&[(102, 0)], &[]));
        table.enter_subshell();
        // Listed (with the status it had), so $(jobs -p | wc -l) counts what runs.
        assert_eq!(table.ids(), vec![1]);
        assert!(!table.any_unfinished());
        // Not this shell's: no kill %1, wait or fg, and never polled.
        assert_eq!(table.find("%1"), Ok(1));
        assert!(table.find_own("%1").is_err());
        assert!(table.own_ids().is_empty());
        assert_eq!(table.job_for_pid(pid(100)), None);
        assert_eq!(table.take_finished_status(pid(101)), None);
        let mut polled = false;
        table.update(|_, _| polled = true);
        assert!(!polled);
        assert_eq!(table.get(1).unwrap().status(), JobStatus::Running);
        // A job the subshell starts is its own.
        let id = table.push(job(103, "mine"));
        assert_eq!(table.find_own(&format!("%{id}")), Ok(id));
    }
}
