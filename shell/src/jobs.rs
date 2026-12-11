use crate::builtins::sh_quote;
use crate::options::{Opt, Options};
use crate::platform::{OsSignal, Pid, Platform, STDIN_FILENO, Sys, TermSettings};
use crate::posix::ast::Command;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::ffi::{OsStr, OsString};
use std::rc::Rc;
use std::{env, fmt};

/// Status of a Job.
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum JobStatus {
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
pub enum PidStatus {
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
    pub fn pid(&self) -> Pid {
        match self {
            PidStatus::Running(pid) => *pid,
            PidStatus::Done(pid, _) => *pid,
            PidStatus::Error(pid) => *pid,
            PidStatus::Signaled(pid, _) => *pid,
        }
    }

    /// True if the process has finished (exited, was killed or can't be waited for).
    pub fn finished(&self) -> bool {
        !matches!(self, PidStatus::Running(_))
    }

    /// The sh exit status of a finished process: its exit code, or 128 plus the signal that
    /// killed it.
    pub fn exit_status(&self) -> i32 {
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
    shell_pid: Pid,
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
    pipefail: bool,
}

impl Job {
    /// Create a new empty job.
    fn new(shell_pid: Pid, interactive: bool) -> Self {
        Self {
            id: 0,
            shell_pid,
            pgid: shell_pid,
            pids: vec![],
            names: vec![],
            status: JobStatus::New,
            interactive,
            stop_signal: nix::libc::SIGTSTP,
            background: false,
            stealth: false,
            pipefail: false,
        }
    }

    /// The job number (0 if it has none).
    pub fn id(&self) -> u32 {
        self.id
    }

    /// True if this job is empty (contains no processes).
    pub fn is_empty(&self) -> bool {
        self.pids.is_empty()
    }

    /// The process group id for the job.  Should be equal to the first pid.
    pub fn pgid(&self) -> Pid {
        self.pgid
    }

    /// Pids with status that make up a job.
    pub fn pids(&self) -> &[PidStatus] {
        &self.pids[..]
    }

    /// Status of this job.
    pub fn status(&self) -> JobStatus {
        self.status
    }

    /// Mark the job as stopped.
    pub fn mark_stopped(&mut self, signal: i32) {
        self.status = JobStatus::Stopped;
        self.stop_signal = signal;
    }

    /// The signal that stopped the job (for its status, 128 plus it).
    pub fn stop_signal(&self) -> i32 {
        self.stop_signal
    }

    /// After a foreground job: if a signal killed it (its last process), other than SIGINT
    /// and SIGPIPE, say so on stderr, as dash (`Killed: 9`).
    pub fn report_killed(&self) {
        if let Some(PidStatus::Signaled(_, signal)) = self.pids.last()
            && *signal != nix::libc::SIGINT
            && *signal != nix::libc::SIGPIPE
        {
            errln!("{}", Sys::signal_description(*signal));
        }
    }

    /// True if a process of the job was killed by a signal.
    pub fn signaled(&self) -> bool {
        self.pids
            .iter()
            .any(|pid| matches!(pid, PidStatus::Signaled(..)))
    }

    /// Mark the job as running.
    pub fn mark_running(&mut self) {
        self.status = JobStatus::Running;
    }

    /// Mark the job status to done.
    pub fn mark_done(&mut self) {
        self.status = JobStatus::Done;
    }

    /// Add pid to list of pids as Running with name (the command text).
    /// If the pid list is currently empty record this pid as the pgid (process group) for the job.
    pub fn add_process(&mut self, pid: Pid, name: impl Into<String>) {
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
    pub fn process_done(&mut self, pid: Pid, status: i32) {
        self.set_pid_status(pid, PidStatus::Done(pid, status));
    }

    /// Move the process pid to the error state.
    pub fn process_error(&mut self, pid: Pid) {
        self.set_pid_status(pid, PidStatus::Error(pid));
    }

    /// Move the process pid to the signaled (killed) state.
    pub fn process_signaled(&mut self, pid: Pid, signal: OsSignal) {
        self.set_pid_status(pid, PidStatus::Signaled(pid, signal));
    }

    /// True if a process of the job was killed by signal.
    pub fn killed_by(&self, signal: OsSignal) -> bool {
        self.pids
            .iter()
            .any(|pid| matches!(pid, PidStatus::Signaled(_, sig) if *sig == signal))
    }

    /// True if every process in the job has finished.
    pub fn all_finished(&self) -> bool {
        self.pids.iter().all(PidStatus::finished)
    }

    /// The exit status of a finished job: the status of its last process, as sh does for a
    /// pipeline; with pipefail, of its last process that failed (0 if none did).
    pub fn exit_status(&self) -> i32 {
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

    /// Reverse the list of pids in the job.
    pub fn reverse(&mut self) {
        self.pids.reverse();
        self.names.reverse();
    }

    /// Set the stealth flag, if true then do NOT print out when a background job ends (be stealthy...).
    /// A stealth job is not shown by `jobs` and has no job number.
    pub fn set_stealth(&mut self, stealth: bool) {
        self.stealth = stealth;
    }

    /// Is this a stealth job (do not report when complete if in the background)?
    pub fn stealth(&self) -> bool {
        self.stealth
    }

    /// Is this job under job control (its own process group)?
    pub fn interactive(&self) -> bool {
        self.interactive
    }

    /// Turn job control off for this job: its processes stay in the shell's process group and
    /// never take the terminal (used for command substitution, as in sh).
    pub fn set_no_job_control(&mut self) {
        self.interactive = false;
    }

    /// Set whether the job runs in the background (a background job never takes the terminal).
    pub fn set_background(&mut self, background: bool) {
        self.background = background;
    }

    /// Does this job run in the background?
    pub fn background(&self) -> bool {
        self.background
    }

    /// The PID of the shell running this job.
    pub fn shell_pid(&self) -> Pid {
        self.shell_pid
    }

    /// The command line of the job (the commands of a pipeline joined with `|`).
    pub fn command(&self) -> String {
        self.names.join(" | ")
    }

    /// The status as bash shows it: Running, Stopped, Done, `Exit 2`, or the description of the
    /// signal that killed the job.
    pub fn status_text(&self) -> String {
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
    pub fn report_line(&self, mark: char, long: bool) -> String {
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

pub struct Jobs {
    jobs: Vec<Job>,
    /// Job numbers from the oldest to the most recent use (the last is the current job, `%+`,
    /// the one before it the previous job, `%-`).
    recent: Vec<u32>,
    shell_pid: Pid,
    /// The shell is interactive (a prompt, or -i): errors don't end it, Ctrl-C stops a command.
    interactive: bool,
    /// Job control (set -m): jobs get their own process group and the terminal.  Only with a
    /// terminal.
    job_control: bool,
    term_settings: Option<TermSettings>,
    /// Alias name to its text (substituted as text when a command is parsed).
    alias: HashMap<String, String>,
    local_vars: HashMap<OsString, OsString>,
    last_background_pid: Option<Pid>,
    /// `$?`
    last_status: i32,
    /// `$0`
    arg0: String,
    /// `$1`, `$2`, ...
    positional: Vec<String>,
    /// The status of the last command substitution (the status of a command with no name).
    subst_status: Option<i32>,
    /// How many loops are running (for break and continue).
    loop_depth: usize,
    /// A jump out of the commands being run, waiting for the loop (or the top) to take it.
    jump: Option<Jump>,
    /// Shell functions by name: the compound command (with its redirections) each runs.
    functions: HashMap<String, Rc<Command>>,
    /// The programs `hash` remembered, by name (forgotten when $PATH changes).
    hashed: BTreeMap<String, std::path::PathBuf>,
    /// The script each function was defined in (for its error messages), if any.
    function_files: HashMap<String, String>,
    /// One frame per function call running: the variables its `local` saved, to restore when
    /// it returns.
    frames: Vec<Vec<SavedVar>>,
    /// For each frame, the options `local -` saved, to restore when the call returns.
    frame_options: Vec<Option<Options>>,
    /// See defer_monitor.
    deferred_monitor: Option<bool>,
    /// See may_leave: it warned of stopped jobs in this command, or in the one before.
    stopped_warned: bool,
    stopped_warned_before: bool,
    /// How many `.` (source) files are running (`return` leaves one).
    sourcing: usize,
    /// Variables made readonly.
    readonly: HashSet<OsString>,
    /// Exported but unset variables (`export x` of an unset x, or a `local` without a value of
    /// an exported one): setting one exports it.
    export_when_set: HashSet<OsString>,
    /// Function calls, `.` and `eval` running (see MAX_NESTING).
    nesting: usize,
    /// getopts' place: the OPTIND it last set and the char in that argument it is at (0 to
    /// start a new argument).
    getopts: (usize, usize),
    /// The last program run (run_program) was stopped by Jump::Abort (see take_aborted).
    aborted: bool,
    /// The command about to run is the last thing this shell does (see take_exec_tail).
    exec_tail: bool,
    /// The options set (`set -e`, ...).
    options: Options,
    /// How many command substitutions this process is in (for set -x's prefix).
    substitutions: usize,
    /// How many places that ignore set -e are running (a condition, ...; see
    /// exec::errexit_ignored).
    errexit_ignored: usize,
    traps: crate::traps::Traps,
}

/// A variable's value before a function's `local` (or an assignment in front of a function
/// call) changed it: its shell value and its environment value.
#[derive(Clone, Debug)]
pub struct SavedVar {
    pub name: OsString,
    pub local: Option<OsString>,
    pub env: Option<OsString>,
    pub readonly: bool,
    /// Waiting to be exported when set (see Jobs::export_when_set).
    pub export_when_set: bool,
    /// For OPTIND: getopts' place, which goes with it.
    pub getopts: Option<(usize, usize)>,
}

/// How deeply function calls, `.` and `eval` can nest (bash's FUNCNEST default is unlimited;
/// dash allows about this many).  Before that, running low on stack (see crate::stack) is an
/// error too, so deep recursion never overflows the stack.
pub const MAX_NESTING: usize = 10_000;

/// A jump out of the commands being run: the rest of each list is skipped until a loop (for
/// break and continue) or the top level takes it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Jump {
    /// `break n`: leave n loops.
    Break(usize),
    /// `continue n`: leave n - 1 loops and start the next pass of the one after them.
    Continue(usize),
    /// Ctrl-C killed a foreground command: stop everything (an interactive shell).
    Interrupt,
    /// `return n`: leave the function (or `.` file) running, with status n.
    Return(i32),
    /// An error that stops everything up to the top level (too deep nesting).
    Abort,
}

/// $PPID: the shell's parent (a subshell's is the same, as sh).  A shell variable, unless the
/// environment has one: that is set to it (the environment's value would win).
fn parent_pid_var() -> HashMap<OsString, OsString> {
    let ppid = std::os::unix::process::parent_id().to_string();
    if std::env::var_os("PPID").is_some() {
        // Safety: at startup, before the shell starts threads.
        unsafe { std::env::set_var("PPID", &ppid) };
        return HashMap::new();
    }
    HashMap::from([(OsString::from("PPID"), OsString::from(ppid))])
}

impl Jobs {
    /// Create the shell's job state.  interactive turns on job control (each job gets its own
    /// process group and the terminal); it should only be true for an interactive shell on a
    /// terminal, as in sh.
    pub fn new(interactive: bool) -> Self {
        let shell_pid = Sys::getpid();
        let term_settings = if interactive {
            Sys::get_term_settings(STDIN_FILENO).ok()
        } else {
            None
        };
        Self {
            jobs: vec![],
            recent: vec![],
            shell_pid,
            interactive,
            job_control: interactive,
            term_settings,
            alias: HashMap::new(),
            local_vars: parent_pid_var(),
            last_background_pid: None,
            last_status: 0,
            arg0: crate::shell_arg0(),
            positional: Vec::new(),
            subst_status: None,
            loop_depth: 0,
            jump: None,
            functions: HashMap::new(),
            hashed: BTreeMap::new(),
            function_files: HashMap::new(),
            frames: Vec::new(),
            frame_options: Vec::new(),
            deferred_monitor: None,
            stopped_warned: false,
            stopped_warned_before: false,
            sourcing: 0,
            readonly: HashSet::new(),
            export_when_set: HashSet::new(),
            nesting: 0,
            getopts: (1, 0),
            aborted: false,
            exec_tail: false,
            options: Options::default(),
            substitutions: 0,
            errexit_ignored: 0,
            traps: Default::default(),
        }
    }

    /// How many loops are running.
    pub fn loop_depth(&self) -> usize {
        self.loop_depth
    }

    /// Set how many loops are running (a function call starts with none: break in a function
    /// doesn't leave the caller's loop), returning the old count.
    pub fn replace_loop_depth(&mut self, depth: usize) -> usize {
        std::mem::replace(&mut self.loop_depth, depth)
    }

    /// The shell function called name, if there is one.
    pub fn function(&self, name: &str) -> Option<Rc<Command>> {
        self.functions.get(name).cloned()
    }

    /// Define (or redefine) a shell function, in the script running (crate::script_name).
    pub fn set_function(&mut self, name: String, body: Rc<Command>) {
        match crate::script_name() {
            Some(file) => self.function_files.insert(name.clone(), file),
            None => self.function_files.remove(&name),
        };
        self.functions.insert(name, body);
    }

    /// The script the function called name was defined in, if it was defined in one.
    pub fn function_file(&self, name: &str) -> Option<String> {
        self.function_files.get(name).cloned()
    }

    /// Remove a shell function; true if there was one.
    pub fn remove_function(&mut self, name: &str) -> bool {
        self.function_files.remove(name);
        self.functions.remove(name).is_some()
    }

    /// The shell functions, sorted by name.
    pub fn functions(&self) -> Vec<(&String, &Rc<Command>)> {
        let mut functions: Vec<_> = self.functions.iter().collect();
        functions.sort_by(|a, b| a.0.cmp(b.0));
        functions
    }

    /// How many function calls are running.
    pub fn function_depth(&self) -> usize {
        self.frames.len()
    }

    /// Start a function call's frame for its `local` variables.
    pub fn push_frame(&mut self) {
        self.frames.push(Vec::new());
        self.frame_options.push(None);
    }

    /// End the innermost function call: the variables its `local` saved, to restore.  The
    /// options `local -` saved are restored now.
    pub fn pop_frame(&mut self) -> Vec<SavedVar> {
        if let Some(Some(saved)) = self.frame_options.pop() {
            for (name, on) in saved.list() {
                if let Some(opt) = Opt::from_name(name)
                    && self.option(opt) != on
                {
                    self.set_option(opt, on);
                }
            }
        }
        self.frames.pop().unwrap_or_default()
    }

    /// `local -`: the options come back as they are now when the innermost function call
    /// returns (once per call).
    pub fn save_local_options(&mut self) {
        let options = self.options;
        if let Some(saved @ None) = self.frame_options.last_mut() {
            *saved = Some(options);
        }
    }

    /// Record a variable's old value in the innermost function call (once per call), so it is
    /// restored when the call returns.  False if no function is running.
    pub fn save_local(&mut self, saved: SavedVar) -> bool {
        let Some(frame) = self.frames.last_mut() else {
            return false;
        };
        if !frame.iter().any(|var| var.name == saved.name) {
            frame.push(saved);
        }
        true
    }

    /// Is the variable readonly?
    pub fn is_readonly(&self, name: &OsStr) -> bool {
        self.readonly.contains(name)
    }

    /// Make a variable readonly (or not, when a function's local one goes).
    pub fn set_readonly(&mut self, name: OsString, readonly: bool) {
        if readonly {
            self.readonly.insert(name);
        } else {
            self.readonly.remove(&name);
        }
    }

    /// Mark (or unmark) a variable to be exported the next time it is set.
    pub fn set_export_when_set(&mut self, name: OsString, export: bool) {
        if export {
            self.export_when_set.insert(name);
        } else {
            self.export_when_set.remove(&name);
        }
    }

    /// Is the variable waiting to be exported when set?
    pub fn export_when_set(&self, name: &OsStr) -> bool {
        self.export_when_set.contains(name)
    }

    /// Go one level deeper (see MAX_NESTING): false (after an error message) if that is too
    /// deep.  Each true must be matched by leave().
    pub fn enter(&mut self, what: &str) -> bool {
        if !self.check_stack(what) {
            return false;
        }
        if self.nesting >= MAX_NESTING {
            errln!(
                "{}: {what}: maximum nesting level exceeded ({MAX_NESTING})",
                crate::msg_prefix()
            );
            self.jump = Some(Jump::Abort);
            return false;
        }
        self.nesting += 1;
        true
    }

    /// False (after an error message, stopping what runs) if the stack is nearly used up.
    pub fn check_stack(&mut self, what: &str) -> bool {
        if crate::stack::low() {
            errln!(
                "{}: {what}: {}",
                crate::msg_prefix(),
                crate::stack::TOO_DEEP
            );
            self.jump = Some(Jump::Abort);
            return false;
        }
        true
    }

    pub fn leave(&mut self) {
        self.nesting = self.nesting.saturating_sub(1);
    }

    /// The readonly variables, sorted.
    pub fn readonly_names(&self) -> Vec<&OsString> {
        let mut names: Vec<_> = self.readonly.iter().collect();
        names.sort();
        names
    }

    /// getopts' place (see the field).
    pub fn getopts_place(&self) -> (usize, usize) {
        self.getopts
    }

    pub fn set_getopts_place(&mut self, place: (usize, usize)) {
        self.getopts = place;
    }

    /// Is the variable local to a function that is running (this one or a caller)?
    pub fn is_local(&self, name: &OsStr) -> bool {
        self.frames.iter().flatten().any(|var| var.name == name)
    }

    /// Did the innermost function call make the variable local?
    pub fn local_here(&self, name: &OsStr) -> bool {
        self.frames
            .last()
            .is_some_and(|frame| frame.iter().any(|var| var.name == name))
    }

    /// Change what the innermost function's return puts back for a local variable.
    pub fn replace_local_saved(&mut self, saved: SavedVar) {
        if let Some(var) = self
            .frames
            .last_mut()
            .and_then(|frame| frame.iter_mut().find(|var| var.name == saved.name))
        {
            *var = saved;
        }
    }

    /// The variables waiting to be exported when set.
    pub fn export_when_set_names(&self) -> impl Iterator<Item = &OsString> {
        self.export_when_set.iter()
    }

    /// How many `.` files are running.
    pub fn sourcing(&self) -> usize {
        self.sourcing
    }

    /// Enter (true) or leave (false) a `.` file.
    pub fn set_sourcing(&mut self, entering: bool) {
        if entering {
            self.sourcing += 1;
        } else {
            self.sourcing = self.sourcing.saturating_sub(1);
        }
    }

    /// Replace the positional parameters (`$1` ...), returning the old ones.
    pub fn replace_positional(&mut self, positional: Vec<String>) -> Vec<String> {
        std::mem::replace(&mut self.positional, positional)
    }

    /// Enter (true) or leave (false) a loop.
    pub fn set_in_loop(&mut self, entering: bool) {
        if entering {
            self.loop_depth += 1;
        } else {
            self.loop_depth = self.loop_depth.saturating_sub(1);
        }
    }

    /// The jump waiting to be taken, if any.
    pub fn jump(&self) -> Option<Jump> {
        self.jump
    }

    /// Start a jump (or clear it with None).
    pub fn set_jump(&mut self, jump: Option<Jump>) {
        self.jump = jump;
    }

    /// Enter (true) or leave (false) a place where set -e is ignored.
    pub fn ignore_errexit(&mut self, entering: bool) {
        if entering {
            self.errexit_ignored += 1;
        } else {
            self.errexit_ignored -= 1;
        }
    }

    /// The shell's traps (see traps).
    pub fn traps(&mut self) -> &mut crate::traps::Traps {
        &mut self.traps
    }

    /// Leave every place where set -e is ignored (to run a trap command), returning how many
    /// there were for restore_errexit_ignored.
    pub fn take_errexit_ignored(&mut self) -> usize {
        std::mem::take(&mut self.errexit_ignored)
    }

    /// Back in the places take_errexit_ignored left.
    pub fn restore_errexit_ignored(&mut self, ignored: usize) {
        self.errexit_ignored = ignored;
    }

    /// Does set -e make the shell exit when a command fails here?
    pub fn errexit(&self) -> bool {
        self.errexit_ignored == 0 && self.option(Opt::Errexit)
    }

    /// Now in a command substitution (in its child).
    /// Mark the command about to run as the last thing the shell does (the end of -c's text,
    /// of a subshell or `$(...)`): a program it runs then replaces the shell instead of being
    /// forked (as dash and bash).
    pub(crate) fn set_exec_tail(&mut self, tail: bool) {
        self.exec_tail = tail;
    }

    /// Was the command about to run marked the last (set_exec_tail)?  Clears it, so what that
    /// command runs in turn ($(...) in its words) is not.
    pub(crate) fn take_exec_tail(&mut self) -> bool {
        std::mem::take(&mut self.exec_tail)
    }

    pub fn enter_substitution(&mut self) {
        self.substitutions += 1;
    }

    /// How many command substitutions this process is in.
    pub fn substitutions(&self) -> usize {
        self.substitutions
    }

    /// Is the option on (`set -o`)?
    pub fn option(&self, opt: Opt) -> bool {
        self.options.get(opt)
    }

    /// The options (for `$-` and `set -o`).
    pub fn options(&self) -> Options {
        self.options
    }

    /// The programs `hash` remembered, by name.
    pub fn hashed(&self) -> &BTreeMap<String, std::path::PathBuf> {
        &self.hashed
    }

    pub fn hashed_mut(&mut self) -> &mut BTreeMap<String, std::path::PathBuf> {
        &mut self.hashed
    }

    /// Turn an option on or off (`set -e`, `set +e`).
    pub fn set_option(&mut self, opt: Opt, on: bool) {
        self.options.set(opt, on);
        // One line editing mode at a time.
        match (opt, on) {
            (Opt::Vi, true) => self.options.set(Opt::Emacs, false),
            (Opt::Emacs, true) => self.options.set(Opt::Vi, false),
            _ => {}
        }
        // set -m turns job control on or off, in a shell on a terminal (cap_term).  A script
        // (or -c text) takes the terminal it is in the foreground of, as bash; without one
        // job control stays off, as dash.  An interactive shell sets up its own (see
        // crate::startup::interactive_tty).
        if opt == Opt::Monitor {
            if on && self.term_settings.is_none() && !self.interactive {
                match Sys::foreground_terminal() {
                    Some(terminal) => {
                        Sys::keep_terminal(terminal);
                        self.cap_term();
                    }
                    None => {
                        errln!(
                            "{}: can't access tty; job control turned off",
                            crate::msg_prefix()
                        );
                        self.options.set(opt, false);
                        return;
                    }
                }
            }
            if self.term_settings.is_some() {
                self.job_control = on;
            }
        }
    }

    /// Was the last program run stopped by an error that ends a script (Jump::Abort: an
    /// expansion or assignment error, a special built-in's error, nesting too deep)?  Clears it.
    pub fn take_aborted(&mut self) -> bool {
        std::mem::take(&mut self.aborted)
    }

    pub(crate) fn set_aborted(&mut self) {
        self.aborted = true;
    }

    /// The shell's pid (`$$`, the same in a subshell).
    pub fn shell_pid(&self) -> Pid {
        self.shell_pid
    }

    /// Take the status of the last command substitution since the last call.
    pub fn take_subst_status(&mut self) -> Option<i32> {
        self.subst_status.take()
    }

    pub fn set_subst_status(&mut self, status: i32) {
        self.subst_status = Some(status);
    }

    /// The exit status of the last command (`$?`).
    pub fn last_status(&self) -> i32 {
        self.last_status
    }

    pub fn set_last_status(&mut self, status: i32) {
        self.last_status = status;
    }

    /// `$0`
    pub fn arg0(&self) -> &str {
        &self.arg0
    }

    /// Set `$0` and the positional parameters (`$1` ...).
    pub fn set_args(&mut self, arg0: String, positional: Vec<String>) {
        self.arg0 = arg0;
        self.positional = positional;
    }

    /// The positional parameters (`$1` ...).
    pub fn positional(&self) -> &[String] {
        &self.positional
    }

    /// The pid of the last process of the most recent background job (sh's `$!`).
    pub fn last_background_pid(&self) -> Option<Pid> {
        self.last_background_pid
    }

    /// Record the pid of the last process of a job just started in the background.
    pub fn set_last_background_pid(&mut self, pid: Pid) {
        self.last_background_pid = Some(pid);
    }

    pub fn cap_term(&mut self) {
        self.term_settings = Sys::get_term_settings(Sys::terminal()).ok();
    }

    /// Create a new job.  It has no job number until it goes on the jobs list (push_job).
    pub fn new_job(&mut self) -> Job {
        let mut job = Job::new(self.shell_pid, self.job_control);
        job.pipefail = self.option(Opt::Pipefail);
        job
    }

    /// Put a job on the jobs list (a background or stopped job) and return its job number.  A
    /// job gets the number after the highest one in use, as in bash; a stealth job gets none.
    pub fn push_job(&mut self, mut job: Job) -> u32 {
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

    /// Make job id the current job (`%+`).
    fn make_current(&mut self, id: u32) {
        self.recent.retain(|recent| *recent != id);
        self.recent.push(id);
    }

    /// The mark `jobs` shows for job id: '+' for the current job, '-' for the previous one.
    fn mark(&self, id: u32) -> char {
        let mut recent = self.recent.iter().rev();
        if recent.next() == Some(&id) {
            '+'
        } else if recent.next() == Some(&id) {
            '-'
        } else {
            ' '
        }
    }

    /// The line to report for a job (`[1]+  Done   sleep 3`).
    pub fn report_line(&self, job: &Job, long: bool) -> String {
        job.report_line(self.mark(job.id), long)
    }

    /// Report a job's status on stderr (`[1]+  Stopped   sleep 10`) if the shell is
    /// interactive, as sh does when a job stops.
    pub fn report_job(&self, id: u32) {
        if self.interactive
            && let Some(job) = self.jobs.iter().find(|job| job.id == id && !job.stealth)
        {
            errln!("{}", self.report_line(job, false));
        }
    }

    /// Take a job off the jobs list.
    pub fn take_job(&mut self, id: u32) -> Option<Job> {
        let index = self
            .jobs
            .iter()
            .position(|job| job.id == id && !job.stealth)?;
        self.recent.retain(|recent| *recent != id);
        Some(self.jobs.remove(index))
    }

    /// Set not on a tty.
    pub fn set_no_tty(&mut self) {
        self.term_settings = None;
    }

    /// Sets whether the shell is interactive (see interactive).
    pub fn set_interactive(&mut self, interactive: bool) {
        self.interactive = interactive;
    }

    /// Is the shell interactive (a prompt, or -i): errors don't end it, Ctrl-C stops what it
    /// runs, SIGTERM doesn't kill it.
    pub fn interactive(&self) -> bool {
        self.interactive
    }

    /// Turn job control on or off (it needs a terminal).
    pub fn set_job_control(&mut self, on: bool) {
        self.job_control = on;
    }

    /// Is job control on (jobs in their own process groups, fg and bg)?
    pub fn job_control(&self) -> bool {
        self.job_control
    }

    /// The saved terminal settings of the shell (when it is interactive).
    pub fn term_settings(&self) -> &Option<TermSettings> {
        &self.term_settings
    }

    /// Get the mutable job for job_id if it exists.
    pub fn get_job_mut(&mut self, job_id: u32) -> Option<&mut Job> {
        self.jobs
            .iter_mut()
            .find(|job| job.id == job_id && !job.stealth)
    }

    /// The job numbers of the jobs on the list (not the stealth ones), in order.
    pub fn job_ids(&self) -> Vec<u32> {
        let mut ids: Vec<u32> = self
            .jobs
            .iter()
            .filter(|job| !job.stealth)
            .map(|job| job.id)
            .collect();
        ids.sort();
        ids
    }

    /// The job number of the job with pid as one of its processes.
    pub fn job_for_pid(&self, pid: Pid) -> Option<u32> {
        self.jobs
            .iter()
            .find(|job| !job.stealth && job.pids.iter().any(|proc| proc.pid() == pid))
            .map(|job| job.id)
    }

    /// Find the job for a job spec, as bash does: `%n` or `n` (job number), `%%`, `%+` or `%`
    /// (current job), `%-` (previous job), `%name` (the job whose command starts with name) or
    /// `%?text` (the job whose command contains text).
    pub fn find_job(&self, spec: &str) -> Result<u32, String> {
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
                .recent
                .last()
                .copied()
                .ok_or_else(|| "current: no such job".to_string()),
            "-" => {
                let mut recent = self.recent.iter().rev();
                let current = recent.next();
                recent
                    .next()
                    .or(current)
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

    /// Check every job without blocking and record what happened to its processes.  Returns the
    /// numbers of the jobs that stopped since the last check.
    pub fn update_jobs(&mut self) -> Vec<u32> {
        let mut stopped = Vec::new();
        for job in self.jobs.iter_mut() {
            if job.status() == JobStatus::Done {
                continue;
            }
            let was = job.status();
            let pids: Vec<Pid> = job
                .pids()
                .iter()
                .filter(|proc| !proc.finished())
                .map(|proc| proc.pid())
                .collect();
            for pid in pids {
                Sys::try_wait_pid(pid, job);
            }
            if job.all_finished() {
                job.mark_done();
            } else if job.status() == JobStatus::Stopped
                && was != JobStatus::Stopped
                && !job.stealth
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

    /// Check on the jobs (call before each prompt).  Finished jobs are removed from the list.
    /// In an interactive shell, finished and newly stopped jobs are reported, as in sh.
    pub fn reap_procs(&mut self) {
        let stopped = self.update_jobs();
        if self.interactive {
            for id in stopped {
                if let Some(job) = self.jobs.iter().find(|job| job.id == id) {
                    errln!("{}", self.report_line(job, false));
                }
            }
        }
        let done: Vec<u32> = self
            .jobs
            .iter()
            .filter(|job| job.status() == JobStatus::Done)
            .map(|job| job.id)
            .collect();
        for job in self.jobs.iter() {
            if job.status() == JobStatus::Done && !job.stealth && self.interactive {
                errln!("{}", self.report_line(job, false));
            }
        }
        // Without job control (a script), a finished job stays until `wait` collects its status,
        // as in sh.  An interactive shell drops it once reported.
        let interactive = self.interactive;
        let gone = |job: &Job| job.status() == JobStatus::Done && (interactive || job.stealth);
        let done: Vec<u32> = done
            .into_iter()
            .filter(|id| self.jobs.iter().any(|job| job.id == *id && gone(job)))
            .collect();
        self.jobs.retain(|job| !gone(job));
        self.recent.retain(|id| !done.contains(id));
    }

    /// Print the jobs (the `jobs` builtin).  Finished jobs are shown once, then removed.  With
    /// long, show process group ids.  With pids_only, print only the process group ids.
    pub fn print_jobs(&mut self, ids: &[u32], long: bool, pids_only: bool) {
        self.update_jobs();
        for id in ids {
            if let Some(job) = self.jobs.iter().find(|job| job.id == *id && !job.stealth) {
                if pids_only {
                    outln!("{}", job.pgid());
                } else {
                    outln!("{}", self.report_line(job, long));
                }
            }
        }
        let done: Vec<u32> = self
            .jobs
            .iter()
            .filter(|job| job.status() == JobStatus::Done && !job.stealth && ids.contains(&job.id))
            .map(|job| job.id)
            .collect();
        for id in done {
            self.take_job(id);
        }
    }

    /// After a foreground job under job control: the terminal back to the shell.  As bash,
    /// a job that exited leaves the terminal's settings as it set them (`stty -echo` stays,
    /// and is what the shell keeps from then on); one a signal killed or stopped gets the
    /// shell's back.
    pub fn terminal_back(&mut self, job: &Job) {
        if self.term_settings.is_none() || !job.interactive() {
            return;
        }
        if job.signaled() || job.status() == JobStatus::Stopped {
            self.restore_terminal();
        } else {
            if let Err(err) = Sys::take_terminal() {
                errln!("Error taking back the terminal: {}", err);
            }
            self.cap_term();
        }
    }

    /// A command line starts running (see may_leave).
    pub fn command_starts(&mut self) {
        self.stopped_warned_before = std::mem::take(&mut self.stopped_warned);
    }

    /// `exit`, or Ctrl-D at the prompt, in an interactive shell with job control: if jobs are
    /// stopped, the first time say so and stay, as bash (they would be killed); leave if it
    /// comes right after that (the next command, or another Ctrl-D).
    pub fn may_leave(&mut self) -> bool {
        if !self.interactive
            || !self.job_control
            || self.stopped_warned
            || self.stopped_warned_before
        {
            return true;
        }
        self.update_jobs();
        if !self
            .jobs
            .iter()
            .any(|job| job.status() == JobStatus::Stopped && !job.stealth)
        {
            return true;
        }
        errln!("There are stopped jobs.");
        self.stopped_warned = true;
        false
    }

    /// `-m` or `+m` on the command line of a shell that will be interactive on a terminal:
    /// it is set after that (see crate::startup::interactive_tty), as the terminal is only
    /// known then.
    pub fn defer_monitor(&mut self, on: bool) {
        self.deferred_monitor = Some(on);
    }

    pub(crate) fn take_deferred_monitor(&mut self) -> Option<bool> {
        self.deferred_monitor.take()
    }

    /// Restore terminal settings and put the shell back into the foreground.
    pub fn restore_terminal(&self) {
        // Move the shell back into the foreground.
        if let Some(term_settings) = &self.term_settings {
            // Restore terminal settings.
            if let Err(err) = Sys::restore_terminal(term_settings) {
                errln!("Error resetting shell terminal settings: {}", err);
            }
        }
    }

    /// The text of an alias.
    pub fn get_alias(&self, name: &str) -> Option<String> {
        self.alias.get(name).cloned()
    }

    /// Clears all the existing aliases.
    pub fn clear_aliases(&mut self) {
        self.alias.clear();
    }

    /// Removes the alias name, return the value if removed..
    pub fn remove_alias(&mut self, name: &str) -> Option<String> {
        self.alias.remove(name)
    }

    /// Add an alias.
    pub fn add_alias(&mut self, name: String, value: String) {
        self.alias.insert(name, value);
    }

    /// Print the alias for name (as `name='value'`, the POSIX format) if set, returns false if
    /// it is not.
    pub fn print_alias(&self, name: &str) -> bool {
        if let Some(value) = self.alias.get(name) {
            outln!("{name}={}", sh_quote(value));
            true
        } else {
            false
        }
    }

    /// Print all the defined aliases, sorted by name.
    pub fn print_all_alias(&self) {
        let mut names: Vec<&String> = self.alias.keys().collect();
        names.sort();
        for name in names {
            self.print_alias(name);
        }
    }

    /// The shell (unexported) variables.
    pub fn local_vars(&self) -> impl Iterator<Item = (&OsString, &OsString)> {
        self.local_vars.iter()
    }

    /// Set a local var into key.
    /// Will overwrite an existing value.
    pub fn set_local_var(&mut self, key: OsString, val: OsString) {
        self.local_vars.insert(key, val);
    }

    /// Get the local var key or None if does not exist.
    pub fn get_local_var(&self, key: &OsStr) -> Option<&OsStr> {
        self.local_vars.get(key).map(|s| s as &OsStr)
    }

    /// Remove the local var key.
    /// If key exists returns the removed value.
    pub fn remove_local_var(&mut self, key: &OsStr) -> Option<OsString> {
        self.local_vars.remove(key)
    }

    /// First tries to fin key in the environment then checks local variable and returns None if
    /// not found.
    pub fn get_env_or_local_var(&self, key: &OsStr) -> Option<OsString> {
        if let Some(val) = env::var_os(key) {
            Some(val)
        } else {
            self.get_local_var(key).map(|val| val.to_os_string())
        }
    }
}
