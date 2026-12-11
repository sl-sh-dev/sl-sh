//! Running parsed commands (XCU 2.9).  Built-ins and assignments run in the shell, with their
//! redirections undone afterwards; everything else runs in forked children.

use super::ast::*;
use super::expand::{
    arith_status, expand_arith, expand_pattern, expand_target, expand_text, expand_words,
};
use super::parse::{ParseError, parse_at, parse_first};
use crate::builtins::{self, run_builtin};
use crate::jobs::{Job, Jobs, Jump};
use crate::options::Opt;
use crate::platform::{Platform, Sys};
use crate::run::finish_run;
use nix::libc;
use std::env;
use std::ffi::{OsStr, OsString};
use std::fs::{File, OpenOptions};
use std::io::{self, Read, Seek, Write};
use std::os::fd::{AsRawFd, FromRawFd, IntoRawFd, RawFd};
use std::rc::Rc;

/// Parse text (substituting aliases) and run it.  Returns the exit status, or the syntax error
/// (nothing is run then).
pub(crate) fn run_text(text: &str, jobs: &mut Jobs) -> Result<i32, ParseError> {
    // Its lines are counted from the line it starts on (set by whatever reads the script).
    let program = {
        let jobs = &*jobs;
        parse_at(text, &|name| jobs.get_alias(name), crate::lineno())?
    };
    if program.0.is_empty() {
        // Only an alias for nothing (or a comment): $? stays.
        return Ok(jobs.last_status());
    }
    Ok(run_program(&program, jobs))
}

/// run_text for the last text the shell runs before it exits (the end of `sh -c`'s text): its
/// last command, a program, replaces the shell rather than being forked (see run_program_last).
pub fn run_text_last(text: &str, jobs: &mut Jobs) -> Result<i32, ParseError> {
    let program = {
        let jobs = &*jobs;
        parse_at(text, &|name| jobs.get_alias(name), crate::lineno())?
    };
    if program.0.is_empty() {
        return Ok(jobs.last_status());
    }
    Ok(run_program_last(&program, jobs))
}

/// Run a script read from input as sh runs one: a command line at a time, reading only as
/// far as the next line needs (so it isn't read again and again for a long here-document or
/// function, and what comes after an `exit` isn't read).  A syntax error (status 2) or an
/// error that ends a script (POSIX 2.8.1) ends it.  Returns the exit status.
pub fn run_script(input: &mut impl Read, jobs: &mut Jobs) -> i32 {
    run_input(input, jobs, false)
}

/// run_script, for input that may be typed (sh -i reading stdin): when the shell is
/// interactive an error doesn't end it (a syntax error skips the line it is on), and with
/// prompts it writes $PS1 (or $PS2 for more of a command) to standard error before each read.
/// input should then give one line a read (see crate::input::StdinInput).
pub fn run_input(input: &mut impl Read, jobs: &mut Jobs, prompts: bool) -> i32 {
    let mut commands = 1;
    let mut bytes = Vec::new();
    let mut text = String::new();
    // Where in text what is not run yet starts, and its line.
    let mut at = 0;
    let mut line = 1;
    let mut eof = false;
    let mut status = 0;
    let mut chunk = vec![0u8; 64 * 1024];
    // End-of-file in a row that set -o ignoreeof ignored (see crate::startup::ignore_eof).
    let mut eofs = 0;
    // While a here-document body waits for its delimiter: what it waits for, and where in text
    // the lines not looked at yet start.
    let mut waiting: Option<crate::posix::parse::HereDocWait> = None;
    let mut scanned = 0;
    // A command read a line at a time (StdinInput): see LineByLine.
    let mut lines = crate::posix::parse::LineByLine::default();
    loop {
        // More of a here-document body that can't end it: no need to parse it all again.
        if let Some(wait) = &mut waiting
            && !eof
        {
            let lines_end = text
                .rfind('\n')
                .map_or(scanned, |end| (end + 1).max(scanned));
            let mut may_end = false;
            for piece in text[scanned..lines_end].split_inclusive('\n') {
                may_end |= wait.line_may_end(piece);
            }
            scanned = lines_end;
            if may_end {
                waiting = None;
            }
        }
        let rest = &text[at..];
        if !rest.is_empty() && (waiting.is_none() || eof) {
            waiting = None;
            let result = if !eof && lines.still_incomplete(rest, &|name| jobs.get_alias(name)) {
                Ok(None)
            } else {
                let result = parse_window_to(rest, line, eof, jobs);
                lines.parsed(rest, matches!(result, Ok(None)));
                result
            };
            if !matches!(result, Ok(None)) {
                lines.reset();
            }
            match result {
                // (A line always takes some text; if not, stop rather than run it forever.)
                Ok(Some((_, 0))) => break,
                Ok(Some((program, used))) => {
                    if jobs.option(Opt::Verbose) {
                        verbose(&rest[..used]);
                    }
                    line += rest[..used].matches('\n').count();
                    at += used;
                    if !program.0.is_empty() {
                        commands += 1;
                        status = run_program(&program, jobs);
                        jobs.reap_procs();
                        if jobs.take_aborted() && !jobs.interactive() {
                            break;
                        }
                    }
                    continue;
                }
                // The line goes on in text not read yet.
                Ok(None) => {
                    waiting = crate::posix::parse::heredoc_wait();
                    scanned = text.rfind('\n').map_or(at, |end| end + 1).max(at);
                }
                Err((err, end)) => {
                    report(err);
                    status = 2;
                    if !jobs.interactive() {
                        break;
                    }
                    // Go on after the line the error was found on (see parse_window_to).
                    let skip = if end == 0 { rest.len() } else { end };
                    line += rest[..skip].matches('\n').count();
                    at += skip;
                    continue;
                }
            }
        } else if eof {
            break;
        }
        if prompts && !eof {
            let kind = if text[at..].trim().is_empty() {
                crate::startup::PromptKind::Primary
            } else {
                crate::startup::PromptKind::Continuation
            };
            let prompt = crate::startup::prompt(kind, commands, jobs);
            let _ = io::stdout().flush();
            let mut err = io::stderr();
            let _ = err.write_all(prompt.as_bytes());
            let _ = err.flush();
        }
        scanned = scanned.saturating_sub(at);
        text.drain(..at);
        at = 0;
        // A command that goes on past all the text read: read at least as much again, so that
        // parsing it again after each read is linear overall, not quadratic.  (Input that
        // gives a line a read, StdinInput, still is.)
        if text.len() > chunk.len() {
            chunk.resize(text.len().next_power_of_two(), 0);
        }
        match input.read(&mut chunk) {
            // sh -i with ignoreeof: end-of-file between commands is ignored (10 times).
            Ok(0)
                if prompts
                    && jobs.interactive()
                    && text.trim().is_empty()
                    && crate::startup::ignore_eof(jobs, &mut eofs) => {}
            Ok(0) => eof = true,
            Ok(n) => {
                eofs = 0;
                bytes.extend_from_slice(&chunk[..n]);
            }
            Err(err) if err.kind() == io::ErrorKind::Interrupted => {
                // A trapped signal came while the shell waited for more of its input (a pipe,
                // a FIFO): its command runs now (see run_pending_at_read).
                if crate::signals::pending_trap().is_some()
                    && crate::traps::run_pending_at_read(jobs)
                {
                    jobs.take_aborted();
                    status = jobs.last_status();
                    if !jobs.interactive() {
                        break;
                    }
                }
                continue;
            }
            Err(err) => {
                report(format!(
                    "error reading input: {}",
                    crate::error_reason(&err)
                ));
                status = 2;
                break;
            }
        }
        decode(&mut bytes, &mut text, eof);
    }
    status
}

/// Run text typed at an interactive shell's prompt (all of one command, or several lines
/// pasted at once) a command line at a time, as sh reads it: an alias defined on one is there
/// for the next, and an error in one (a syntax error too) doesn't stop the rest.  Its first line is line first_line.  Returns the status of the last command.
pub fn run_typed(text: &str, first_line: usize, jobs: &mut Jobs) -> i32 {
    let mut rest = text;
    let mut line = first_line;
    let mut status = jobs.last_status();
    while !rest.is_empty() {
        match parse_window_to(rest, line, true, jobs) {
            Ok(Some((_, 0))) | Ok(None) => break,
            Ok(Some((program, used))) => {
                if jobs.option(Opt::Verbose) {
                    verbose(&rest[..used]);
                }
                line += rest[..used].matches('\n').count();
                rest = &rest[used..];
                if !program.0.is_empty() {
                    status = run_program(&program, jobs);
                    jobs.reap_procs();
                    jobs.take_aborted();
                }
            }
            Err((err, end)) => {
                report(err);
                status = 2;
                jobs.set_last_status(status);
                // Go on after the line the error was found on (see parse_window_to).
                let skip = if end == 0 { rest.len() } else { end };
                line += rest[..skip].matches('\n').count();
                rest = &rest[skip..];
            }
        }
    }
    status
}

/// Run text that is all there (`sh -c`'s) as run_script runs a script, except that a program
/// its last command runs replaces the shell (see run_program_last), as sh -c does.
pub fn run_script_text(text: &str, jobs: &mut Jobs) -> i32 {
    let mut rest = text;
    let mut line = 1;
    let mut status = 0;
    while !rest.is_empty() {
        match parse_window(rest, line, true, jobs) {
            Ok(Some((_, 0))) | Ok(None) => break,
            Ok(Some((program, used))) => {
                if jobs.option(Opt::Verbose) {
                    verbose(&rest[..used]);
                }
                line += rest[..used].matches('\n').count();
                rest = &rest[used..];
                if !program.0.is_empty() {
                    status = if rest.trim().is_empty() {
                        run_program_last(&program, jobs)
                    } else {
                        run_program(&program, jobs)
                    };
                    jobs.reap_procs();
                    if jobs.take_aborted() {
                        break;
                    }
                }
            }
            Err(err) => {
                report(err);
                status = 2;
                break;
            }
        }
    }
    status
}

/// Parse the first command line of rest (parse_first), which starts on line `line`, looking
/// only at whole lines of it: as few as the command needs (a parse costs as much as the text it
/// is given, so not all the rest each time), and never a line cut short where a read stopped
/// (`echo a >` is an error, `echo a > file` isn't).  The lines looked at double while the
/// command needs more.  None if it needs more than rest has and rest isn't all (eof).
fn parse_window(
    rest: &str,
    line: usize,
    eof: bool,
    jobs: &Jobs,
) -> Result<Option<(Program, usize)>, ParseError> {
    parse_window_to(rest, line, eof, jobs).map_err(|(err, _)| err)
}

/// parse_window, with an error also giving how much of rest to skip: an interactive shell goes
/// on after the line the error was found on, as bash (the rest of that line is dropped, the
/// lines after it are read again), or after all of rest if it ended too soon.
fn parse_window_to(
    rest: &str,
    line: usize,
    eof: bool,
    jobs: &Jobs,
) -> Result<Option<(Program, usize)>, (ParseError, usize)> {
    let mut want = 1;
    // The end of the text the last parse looked at.
    let mut tried = 0;
    loop {
        // Up to the first newline at or after want bytes (a char boundary: UTF-8 has no '\n'
        // byte inside a char).  If there is none, all the lines there are, if that is more
        // than was looked at: the caller then waits for what may end a here-document in them
        // (see crate::posix::parse::heredoc_wait), so they must all be read.
        let end = match rest.as_bytes()[want - 1..].iter().position(|&b| b == b'\n') {
            Some(at) => want + at,
            None if eof => rest.len(),
            None => match rest.rfind('\n') {
                Some(last) if last + 1 > tried => last + 1,
                _ => return Ok(None),
            },
        };
        tried = end;
        let whole = eof && end == rest.len();
        match parse_first(&rest[..end], &|name| jobs.get_alias(name), line, whole) {
            Err(ParseError::Incomplete) if end < rest.len() => want = end * 2,
            Err(ParseError::Incomplete) if !eof => return Ok(None),
            Err(ParseError::Incomplete) => return Err((ParseError::Incomplete, end)),
            Err(err) => {
                // parse_first noted the error's line.
                let lines = crate::lineno().saturating_sub(line);
                let skip = rest[..end]
                    .match_indices('\n')
                    .nth(lines)
                    .map_or(end, |(at, _)| at + 1);
                return Err((err, skip));
            }
            Ok(result) => return Ok(Some(result)),
        }
        want = want.min(rest.len());
    }
}

/// How long the first command line of text (starting on line `line`) is: Ok(Some(bytes)) if
/// it ends in text, Ok(None) if it may go on past it (unless eof: text is all there is), or
/// the syntax error.  For a reader that collects a command's lines itself (slosh's units),
/// so it needn't check the text again after every line (see parse_window).
pub fn command_line_len(
    text: &str,
    line: usize,
    eof: bool,
    jobs: &Jobs,
) -> Result<Option<usize>, ParseError> {
    Ok(parse_window(text, line, eof, jobs)?.map(|(_, used)| used))
}

/// set -v: write input to standard error as it is read.
pub fn verbose(text: &str) {
    let _ = io::stdout().flush();
    // A failed write (2>&-, a full disk) is ignored, as errln! does.
    let mut stderr = io::stderr().lock();
    let _ = stderr.write_all(text.as_bytes());
    if !text.ends_with('\n') {
        let _ = stderr.write_all(b"\n");
    }
}

/// Move what bytes holds to text, as UTF-8 (a byte that isn't is U+FFFD, as sh doesn't stop
/// for one), leaving a char cut off at the end of bytes there for the next read (unless eof).
fn decode(bytes: &mut Vec<u8>, text: &mut String, eof: bool) {
    loop {
        match std::str::from_utf8(bytes) {
            Ok(valid) => {
                text.push_str(valid);
                bytes.clear();
                return;
            }
            Err(err) => {
                let valid = err.valid_up_to();
                text.push_str(&String::from_utf8_lossy(&bytes[..valid]));
                match err.error_len() {
                    Some(bad) => {
                        text.push(char::REPLACEMENT_CHARACTER);
                        bytes.drain(..valid + bad);
                    }
                    None if eof => {
                        text.push(char::REPLACEMENT_CHARACTER);
                        bytes.clear();
                        return;
                    }
                    None => {
                        bytes.drain(..valid);
                        return;
                    }
                }
            }
        }
    }
}

/// Run text a command line at a time (as run_script, but it is all there): for eval and `.`,
/// so the lines before a syntax error run and an alias defined on one line is there for the
/// next (as sh).  Its first line is line first_line.  Stops at a jump (break, return, an error
/// that ends a script).  Returns the status of the last command, or the syntax error.
fn run_lines(
    text: &str,
    first_line: usize,
    input: bool,
    jobs: &mut Jobs,
) -> Result<i32, ParseError> {
    let mut status = 0;
    let mut rest = text;
    let mut line = first_line;
    while !rest.is_empty() {
        let Some((program, used)) = parse_window(rest, line, true, jobs)? else {
            break;
        };
        // set -v writes shell input (a `.` file's, not eval's, as dash) as it is read.
        if input && used > 0 && jobs.option(Opt::Verbose) {
            verbose(&rest[..used]);
        }
        if !program.0.is_empty() {
            status = run_list(&program, jobs);
        }
        line += rest[..used].matches('\n').count();
        rest = &rest[used..];
        if jobs.jump().is_some() || used == 0 {
            break;
        }
    }
    Ok(status)
}

/// eval: run text as part of what is running, so a break, continue or return in it acts on
/// the loop or function around the eval.  A syntax error is status 2, as in bash.
pub(crate) fn eval_text(text: &str, jobs: &mut Jobs) -> i32 {
    if !jobs.enter("eval") {
        return 1;
    }
    // Its lines are counted from eval's (as bash).
    let result = run_lines(text, crate::lineno(), false, jobs);
    jobs.leave();
    result.unwrap_or_else(|err| {
        report(err);
        builtins::note_error();
        abort_if_deep(jobs);
        2
    })
}

/// After an error, stop everything if it was for too deep nesting (the stack check fired, even
/// in a deeper call that has returned): a loop around it would only fail again.
fn abort_if_deep(jobs: &mut Jobs) {
    if crate::stack::take_hit() {
        jobs.set_jump(Some(Jump::Abort));
    }
}

/// The shell's $PATH (exported or not).
pub(crate) fn shell_path(jobs: &Jobs) -> Option<OsString> {
    jobs.get_env_or_local_var(OsStr::new("PATH"))
}

/// `. file [args]`: run a file's commands in this shell.  A name without a `/` is looked for
/// in $PATH, then (as bash does outside POSIX mode) in the current directory.  args, if any,
/// are the positional parameters while it runs.  `return` leaves the file.
pub(crate) fn source_file(name: &str, args: Vec<String>, jobs: &mut Jobs) -> i32 {
    let path = if name.contains('/') {
        Some(std::path::PathBuf::from(name))
    } else {
        shell_path(jobs)
            .iter()
            .flat_map(env::split_paths)
            .map(|dir| dir.join(name))
            .find(|path| path.is_file())
            .or_else(|| std::path::Path::new(name).is_file().then(|| name.into()))
    };
    // Bytes, not a String: a line that isn't UTF-8 (a Latin-1 comment) doesn't stop it.
    let text = match path.map(std::fs::read) {
        Some(Ok(bytes)) => String::from_utf8_lossy(&bytes).into_owned(),
        Some(Err(err)) => {
            builtins::note_error();
            return report(format!("{name}: {}", crate::error_reason(&err)));
        }
        None => {
            builtins::note_error();
            return report(format!(".: {name}: file not found"));
        }
    };
    // Errors in the file say where in it (as bash: "file: line 3: ...").
    let old_name = crate::set_script_name(Some(name.to_string()));
    let old_line = crate::lineno();
    crate::set_lineno(1);
    let status = source_text(name, &text, args, jobs);
    crate::set_script_name(old_name);
    crate::set_lineno(old_line);
    status
}

/// `. file args` from outside the shell (Lisp's sh-source): as source_file, then a break,
/// continue or error that reached the top ends there, as for run_program.
pub fn source(name: &str, args: Vec<String>, jobs: &mut Jobs) -> i32 {
    crate::stack::take_hit();
    let status = source_file(name, args, jobs);
    jobs.set_jump(None);
    status
}

/// Run the text of a `.` file (see source_file).
fn source_text(name: &str, text: &str, args: Vec<String>, jobs: &mut Jobs) -> i32 {
    if !jobs.enter(name) {
        return 1;
    }
    let old_args = (!args.is_empty()).then(|| jobs.replace_positional(args));
    jobs.set_sourcing(true);
    // A syntax error ends the file after the lines before it ran, with status 2; as bash, not
    // the script that ran it.
    let mut status = run_lines(text, 1, true, jobs).unwrap_or_else(|err| {
        report(err);
        abort_if_deep(jobs);
        2
    });
    jobs.set_sourcing(false);
    jobs.leave();
    // Functions called in the file take their own returns: this one is the file's.
    if let Some(Jump::Return(n)) = jobs.jump() {
        jobs.set_jump(None);
        status = n;
    }
    if let Some(old_args) = old_args {
        jobs.replace_positional(old_args);
    }
    status
}

/// Parse text and run it with its standard output captured (as $(...) does).
pub fn capture_text(text: &str, jobs: &mut Jobs) -> Result<String, ParseError> {
    let program = {
        let jobs = &*jobs;
        parse_at(text, &|name| jobs.get_alias(name), crate::lineno())?
    };
    Ok(capture(&program, jobs))
}

/// Run a program (a whole command line or script unit): a break, continue or Ctrl-C that
/// reaches the top ends here.
pub fn run_program(program: &Program, jobs: &mut Jobs) -> i32 {
    jobs.command_starts();
    // Forget a Ctrl-C from before (while Lisp code ran, for instance).
    if jobs.interactive() {
        crate::signals::take_interrupt();
    }
    // And a stack check that fired before (parsing text that was too deep, which isn't run;
    // classifying a line): it is about that, not this.
    crate::stack::take_hit();
    let mut status = run_list(program, jobs);
    if jobs.jump() == Some(Jump::Abort) {
        jobs.set_aborted();
        // The error's status: it may have been in a trap that ran after the last command.
        status = jobs.last_status();
    }
    jobs.set_jump(None);
    status
}

/// run_program for the last thing a shell process does before it exits (`sh -c`'s text, a
/// forked `$(...)`): the program its last command runs replaces the shell instead of being
/// forked, as in dash and bash (`sh -c 'cmd'` is one process, not two).  Not with a trap set,
/// which still has to run (see run_command).
pub(crate) fn run_program_last(program: &Program, jobs: &mut Jobs) -> i32 {
    if jobs.interactive() {
        crate::signals::take_interrupt();
    }
    crate::stack::take_hit();
    let mut status = run_list_tail(program, jobs, true);
    if jobs.jump() == Some(Jump::Abort) {
        jobs.set_aborted();
        status = jobs.last_status();
    }
    jobs.set_jump(None);
    status
}

/// Run a list, stopping early for a jump (break, continue, Ctrl-C).
fn run_list(program: &Program, jobs: &mut Jobs) -> i32 {
    run_list_tail(program, jobs, false)
}

/// run_list; tail: the list is the last thing the shell does (see run_program_last).
fn run_list_tail(program: &Program, jobs: &mut Jobs, tail: bool) -> i32 {
    let mut status = 0;
    let count = program.0.len();
    for (i, item) in program.0.iter().enumerate() {
        // set -n: read commands, but don't run them (not at the prompt, as sh).
        if jobs.option(Opt::Noexec) && !jobs.interactive() {
            break;
        }
        status = if item.background {
            run_background(&item.and_or, jobs)
        } else {
            run_and_or(&item.and_or, jobs, tail && i + 1 == count)
        };
        // Something failed for running out of stack: stop, as for too deep recursion (going
        // on would fail the same way, perhaps over and over).
        if crate::stack::take_hit() {
            jobs.set_jump(Some(Jump::Abort));
        }
        if jobs.jump().is_some() {
            break;
        }
    }
    status
}

/// Run an and-or list; tail: it is the last thing the shell does (see run_program_last), so
/// its last pipeline is too.
fn run_and_or(and_or: &AndOr, jobs: &mut Jobs, tail: bool) -> i32 {
    // set -e is ignored for each pipeline but the last (POSIX 2.8.1).
    let last = and_or.rest.len();
    let run = |i: usize, pipeline: &Pipeline, jobs: &mut Jobs| {
        if i < last {
            return errexit_ignored(jobs, |jobs| run_pipeline(pipeline, jobs, false));
        }
        jobs.set_exec_tail(tail);
        let status = run_pipeline(pipeline, jobs, false);
        if errexit_applies(pipeline) {
            errexit_check(status, jobs);
        }
        status
    };
    let mut status = run(0, &and_or.first, jobs);
    for (i, (op, pipeline)) in and_or.rest.iter().enumerate() {
        if jobs.jump().is_some() {
            break;
        }
        if (*op == AndOrOp::And) == (status == 0) {
            status = run(i + 1, pipeline, jobs);
        }
    }
    status
}

/// Run f with set -e ignored: in a condition (if, while, until), a pipeline of an and-or list
/// but the last, a `!` pipeline, and in all they run (functions called there too).
fn errexit_ignored<T>(jobs: &mut Jobs, f: impl FnOnce(&mut Jobs) -> T) -> T {
    jobs.ignore_errexit(true);
    let result = f(jobs);
    jobs.ignore_errexit(false);
    result
}

/// Does set -e look at this pipeline's status?  Not a `!` pipeline's, and not a compound
/// command's other than a subshell: it fails only for a command in it that failed where set -e
/// is ignored (`{ false && true; }`), as the others end the shell themselves.
fn errexit_applies(pipeline: &Pipeline) -> bool {
    !pipeline.bang
        && !matches!(
            pipeline.commands.as_slice(),
            [Command {
                kind: CommandKind::Group(_)
                    | CommandKind::If { .. }
                    | CommandKind::Loop { .. }
                    | CommandKind::For { .. }
                    | CommandKind::ArithFor { .. }
                    | CommandKind::Case { .. },
                ..
            }]
        )
}

/// set -e: a command failed with status; exit with it, unless set -e is ignored here (or is
/// off).  Not for a Ctrl-C or an error that is already ending things.
fn errexit_check(status: i32, jobs: &mut Jobs) {
    if status != 0 && jobs.errexit() && matches!(jobs.jump(), None | Some(Jump::Return(_))) {
        exit_shell(status, jobs);
    }
}

/// Exit the shell (exit, set -e) with status, after its EXIT trap.
pub(crate) fn exit_shell(status: i32, jobs: &mut Jobs) -> ! {
    let status = crate::traps::run_exit_trap(status, jobs);
    let _ = io::stdout().flush();
    std::process::exit(status);
}

/// Start program in the background for Lisp, connected to pipes: each (fd, pipe) puts the pipe
/// end on fd in the child (it is closed in the shell afterwards by the caller).  stdin is
/// /dev/null unless a pipe goes to fd 0.  The job has no job control (it stays in the shell's
/// process group, so Ctrl-C reaches it and it can't be stopped for reading the terminal) and
/// is a stealth job (not listed or reported).  Returns the pid of the process running program.
pub fn run_piped(program: &Program, pipes: &[(RawFd, RawFd)], jobs: &mut Jobs) -> io::Result<i32> {
    if !jobs.interactive() {
        // Collect the earlier ones (an interactive shell does at each prompt).
        jobs.reap_procs();
    }
    let mut job = jobs.new_job();
    job.set_background(true);
    job.set_no_job_control();
    job.set_stealth(true);
    let keep: Vec<RawFd> = pipes.iter().map(|(_, pipe)| *pipe).collect();
    let text = crate::posix::ast::try_text(program).unwrap_or_else(|| "...".into());
    fork(&mut job, jobs, &text, &keep, |jobs| {
        if !pipes.iter().any(|(fd, _)| *fd == 0)
            && let Ok(null) = File::open("/dev/null")
        {
            unsafe { libc::dup2(null.as_raw_fd(), 0) };
        }
        for &(fd, pipe) in pipes {
            if fd != pipe {
                unsafe {
                    libc::dup2(pipe, fd);
                    libc::close(pipe);
                }
            }
        }
        // One command (the usual case) runs in this process, so the pid is the command's.
        match &program.0[..] {
            [item]
                if !item.background
                    && item.and_or.rest.is_empty()
                    && !item.and_or.first.bang
                    && item.and_or.first.commands.len() == 1 =>
            {
                run_in_child(&item.and_or.first.commands[0], jobs)
            }
            _ => run_program(program, jobs),
        }
    })?;
    let pid = job.pids().last().map(|pid| pid.pid().into()).unwrap_or(0);
    finish_run(true, job, jobs);
    Ok(pid)
}

/// Start an and-or list in the background (`&` applies to the whole list).
fn run_background(and_or: &AndOr, jobs: &mut Jobs) -> i32 {
    // Collect the background jobs that have finished, so a script that starts many does not
    // pile up zombies (an interactive shell does this at each prompt, where it reports them).
    if !jobs.interactive() {
        jobs.update_jobs();
    }
    let status = if and_or.rest.is_empty() {
        run_pipeline(&and_or.first, jobs, true)
    } else {
        let mut job = jobs.new_job();
        job.set_background(true);
        let job_control = job.interactive();
        let started = fork(&mut job, jobs, &and_or_text(and_or), &[], |jobs| {
            if !job_control {
                background_child_setup(true);
            }
            // The child exits after it: its last command can replace it.
            run_and_or(and_or, jobs, true)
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
    // The last thing the shell does (see run_and_or) is a command that can replace it: one
    // command, not negated.
    let tail = jobs.take_exec_tail();
    if pipeline.bang && !background {
        jobs.ignore_errexit(true);
    }
    let status = if pipeline.commands.len() == 1 && !background {
        jobs.set_exec_tail(tail && !pipeline.bang);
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
    // Ctrl-C (the shell got SIGINT, or a foreground command was killed by it) stops everything
    // in an interactive shell: the rest of the line, and any loop.  A command that only exits
    // with status 130 does not.
    if !background && jobs.interactive() && crate::signals::take_interrupt() {
        jobs.set_jump(Some(Jump::Interrupt));
    }
    if pipeline.bang && !background {
        jobs.ignore_errexit(false);
    }
    // A command stopped by an error (a script ends) is not made a success by !.
    let status = if pipeline.bang && !background && jobs.jump() != Some(Jump::Abort) {
        i32::from(status == 0)
    } else {
        status
    };
    jobs.set_last_status(status);
    // Run the traps of signals that came meanwhile, with $? this pipeline's status.
    if crate::signals::pending_trap().is_some() {
        crate::traps::run_pending(jobs);
    }
    status
}

/// Fork every command of a pipeline, each reading the one before it.
fn start_pipeline(commands: &[Command], job: &mut Job, jobs: &mut Jobs) -> io::Result<()> {
    let unattached = job.background() && !job.interactive();
    let mut stdin: Option<RawFd> = None;
    for (i, command) in commands.iter().enumerate() {
        crate::set_lineno(command.line);
        let (next_stdin, stdout) = if i + 1 < commands.len() {
            let (read, write) = match Sys::anon_pipe() {
                Ok(pipe) => pipe,
                Err(err) => {
                    if let Some(fd) = stdin {
                        unsafe { libc::close(fd) };
                    }
                    return Err(err);
                }
            };
            (Some(read.into()), Some(write.into()))
        } else {
            (None, None)
        };
        let keep: Vec<RawFd> = [stdin, stdout].into_iter().flatten().collect();
        let result = fork(job, jobs, &command.text, &keep, |jobs| {
            if unattached {
                background_child_setup(i == 0 && stdin.is_none());
            }
            for (fd, target) in [(stdin, 0), (stdout, 1)] {
                if let Some(fd) = fd
                    && fd != target
                {
                    unsafe {
                        libc::dup2(fd, target);
                        libc::close(fd);
                    }
                }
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
    // Kept ignored in the commands it runs too (a subshell forks again).
    crate::signals::async_ignore(nix::sys::signal::Signal::SIGINT);
    crate::signals::async_ignore(nix::sys::signal::Signal::SIGQUIT);
    if stdin && let Ok(null) = File::open("/dev/null") {
        // null is closed when dropped (it is fd 0 only if 0 was closed, then dup2 does nothing).
        if null.as_raw_fd() != 0 {
            unsafe { libc::dup2(null.as_raw_fd(), 0) };
        } else {
            std::mem::forget(null);
        }
    }
}

/// Fork a child of job that runs child and exits with its status.  The child closes the
/// shell's private (close-on-exec) fds, except those in keep, which child sets up.
fn fork(
    job: &mut Job,
    jobs: &mut Jobs,
    name: &str,
    keep: &[RawFd],
    mut child: impl FnMut(&mut Jobs) -> i32,
) -> io::Result<()> {
    // Output still buffered would be written by both processes.
    let _ = io::stdout().flush();
    Sys::fork_child(name, job, jobs, keep, &mut child)
}

/// Run a command (not in a pipeline) in the foreground.
fn run_command(command: &Command, jobs: &mut Jobs) -> i32 {
    crate::set_lineno(command.line);
    // The last thing the shell does, with no trap that still has to run: a program replaces the
    // shell rather than being forked (see run_program_last).
    let tail = jobs.take_exec_tail()
        && !jobs.interactive()
        && jobs.traps().actions().all(|action| action.is_empty());
    let (assigns, words) = match &command.kind {
        CommandKind::Simple { assigns, words } => (assigns, words),
        CommandKind::Subshell(_) => {
            return fork_and_wait(command, jobs, |jobs| run_in_child(command, jobs));
        }
        _ => return run_compound_here(command, jobs),
    };
    // A command that is only assignments and redirections exits with the status of its last
    // command substitution ($(false) alone is 1).
    jobs.take_subst_status();
    let argv = match expand_command_words(words, jobs) {
        Ok(argv) => argv,
        Err(err) => return expansion_failed(err, jobs),
    };
    if interrupted(jobs) {
        return 128 + libc::SIGINT;
    }
    // command is a regular built-in: a function can replace it.
    let (skip, no_functions) = match argv.first() {
        Some(name) if name == "command" && jobs.function("command").is_some() => (0, false),
        _ => {
            let (skip, no_functions, _) = command_prefix(&argv);
            (skip, no_functions)
        }
    };
    let words = &argv[..];
    let argv = &argv[skip..];
    let Some(name) = argv.first() else {
        return assign_only(assigns, command, jobs);
    };
    let name = name.to_string_lossy();
    if name == "exec" {
        let redirects = &command.redirects;
        exec_builtin(&argv[1..], words, assigns, redirects, jobs, no_functions)
    } else if let Some(function) = jobs.function(&name).filter(|_| !no_functions) {
        call_function(&function, argv, assigns, &command.redirects, jobs)
    } else if builtins::BUILTIN_NAMES.contains(&&*name) {
        run_builtin_here(argv, assigns, &command.redirects, jobs, no_functions)
    } else if !assigns_writable(assigns, jobs) {
        // Checked here, not in the child, so the error can end the script.
        assign_error(jobs);
        1
    } else {
        let targets = match expand_redirect_targets(&command.redirects, jobs) {
            Ok(targets) => targets,
            Err(err) => return expansion_failed(err, jobs),
        };
        // The assignments' values too, here: an error in one ends a script, and what it
        // sets (`${y=5}`, `$((z=3))`) stays in the shell, as in sh.  Each is set while the
        // next ones expand (`f=1 x=$f cmd`), then put back.
        let mut values = Vec::new();
        let mut old_vars = Vec::new();
        let mut failed = None;
        for assign in assigns {
            match expand_text(&assign.value, jobs) {
                Ok(value) => {
                    old_vars.push(builtins::save_var(jobs, &assign.name));
                    builtins::set_exported(jobs, assign.name.clone().into(), value.clone().into());
                    values.push(value);
                }
                Err(err) => {
                    failed = Some(err);
                    break;
                }
            }
        }
        // What each variable holds now (a later one's expansion can change an earlier one:
        // `x=1 y=$((x=5)) cmd` gives cmd x=5, as in sh).
        if failed.is_none() {
            for (assign, value) in assigns.iter().zip(values.iter_mut()) {
                if let Some(now) = jobs.get_env_or_local_var(OsStr::new(&assign.name)) {
                    *value = now.to_string_lossy().into_owned();
                }
            }
        }
        for var in old_vars.into_iter().rev() {
            builtins::restore_var(jobs, var);
        }
        if let Some(err) = failed {
            return expansion_failed(err.to_string(), jobs);
        }
        // Ctrl-C in a $(...) of an assignment stops the command, as in sh.
        if interrupted(jobs) {
            return 128 + libc::SIGINT;
        }
        let redirects = (&command.redirects[..], Some(&targets[..]));
        let assigns = (&assigns[..], Some(&values[..]));
        // All the words: exec_simple takes off a `command` prefix itself (for -p).
        if tail {
            // Output still buffered would be lost.
            let _ = io::stdout().flush();
            exec_simple(words, assigns, redirects, jobs, no_functions, true)
        } else {
            fork_and_wait(command, jobs, |jobs| {
                exec_simple(words, assigns, redirects, jobs, no_functions, false)
            })
        }
    }
}

/// A simple command's words expanded into its arguments.  After a declaration utility (export,
/// readonly, local; also after `command`), an argument written NAME=value is expanded as an
/// assignment's value is: not split or globbed (POSIX 2.9.1.1).
fn expand_command_words(words: &[Word], jobs: &mut Jobs) -> Result<Vec<OsString>, String> {
    let declaration = words
        .iter()
        .find(|word| word.as_literal() != Some("command"))
        .and_then(Word::as_literal)
        .is_some_and(|name| matches!(name, "export" | "readonly" | "local"));
    if !declaration {
        return expand_words(words, jobs);
    }
    let mut argv = Vec::new();
    for word in words {
        match super::parse::assignment(word) {
            Some(assign) => {
                let value = expand_text(&assign.value, jobs)?;
                argv.push(format!("{}={value}", assign.name).into());
            }
            None => argv.extend(expand_words(std::slice::from_ref(word), jobs)?),
        }
    }
    Ok(argv)
}

/// The words of a `command name args` prefix (`command -p` too): how many to skip to reach
/// name, and whether there were any (then name is not looked for as a function).  `command
/// -v` and `-V` are left alone: they are the built-in that prints what name is.
fn command_prefix(argv: &[OsString]) -> (usize, bool, bool) {
    let mut skip = 0;
    let mut standard = false;
    loop {
        match argv.get(skip) {
            Some(word) if word == "command" => {
                let mut at = skip + 1;
                while argv.get(at).is_some_and(|word| word == "-p") {
                    standard = true;
                    at += 1;
                }
                if argv.get(at).is_some_and(|word| word == "--") {
                    at += 1;
                }
                match argv.get(at) {
                    Some(word) if !word.to_string_lossy().starts_with('-') || word == "-" => {
                        skip = at
                    }
                    _ => break,
                }
            }
            // builtin name: as command, for a built-in (the builtin built-in reports others).
            Some(word) if word == "builtin" => {
                let at = skip + 1 + usize::from(argv.get(skip + 1).is_some_and(|w| w == "--"));
                match argv.get(at) {
                    Some(name) if builtins::BUILTIN_NAMES.contains(&&*name.to_string_lossy()) => {
                        skip = at
                    }
                    _ => break,
                }
            }
            _ => break,
        }
    }
    (skip, skip > 0, standard)
}

/// exec [command args]: with a command, replace the shell with it (the assignments are
/// exported to it); a non-interactive shell exits if that fails.  Without one, the
/// redirections stay for the rest of the shell (and the assignments set shell variables).
fn exec_builtin(
    args: &[OsString],
    words: &[OsString],
    assigns: &[Assign],
    redirects: &[Redirect],
    jobs: &mut Jobs,
    after_command: bool,
) -> i32 {
    let args = match args.first() {
        Some(first) if first == "--" => &args[1..],
        _ => args,
    };
    // The shell's own fds (the line editor's terminal, saved copies, files Lisp opened) are
    // close-on-exec; fds the user opened (exec 3>file) and inherited ones are not.  Replacing
    // or closing one of the shell's for good would break it (Enter would read a closed fd).
    for redirect in redirects {
        let fd = redirect.fd.unwrap_or(redirect.op.default_fd());
        let flags = unsafe { libc::fcntl(fd, libc::F_GETFD) };
        if fd > 2 && flags != -1 && flags & libc::FD_CLOEXEC != 0 {
            return report(format!("exec: {fd}: file descriptor in use by the shell"));
        }
    }
    for assign in assigns {
        let value = match expand_text(&assign.value, jobs) {
            Ok(value) => value,
            Err(err) => return expansion_failed(err, jobs),
        };
        trace_assign(&assign.name, &value, jobs);
        if args.is_empty() && after_command {
            // command exec: no special built-in, so the assignments don't stay.
            continue;
        }
        let set = if args.is_empty() {
            builtins::set_var(jobs, assign.name.clone().into(), value.into())
        } else {
            builtins::set_exported(jobs, assign.name.clone().into(), value.into())
        };
        if set != 0 {
            // exec is a special built-in: an assignment error stops it (and ends a script).
            if !after_command {
                jobs.set_jump(Some(Jump::Abort));
            }
            return 1;
        }
    }
    // set -x: the words as given (command exec ...).
    trace(words, jobs);
    // As a special built-in's, a redirection error ends a script (not under command).
    let redirect_failed = |err: String, jobs: &mut Jobs| {
        if !after_command && !jobs.interactive() {
            jobs.set_jump(Some(Jump::Abort));
        }
        report(err)
    };
    if args.is_empty() {
        // The redirections stay.
        return match apply_redirects(redirects, jobs, None) {
            Ok(()) => jobs.take_subst_status().unwrap_or(0),
            Err(err) => redirect_failed(err, jobs),
        };
    }
    // For the command; undone if it can't be run (an interactive shell goes on).
    let mut saved = Vec::new();
    if let Err(err) = apply_redirects(redirects, jobs, Some(&mut saved)) {
        restore_fds(saved);
        return redirect_failed(err, jobs);
    }
    let _ = io::stdout().flush();
    let status = Sys::exec_shell(args, shell_path(jobs).as_deref());
    if !jobs.interactive() {
        std::process::exit(status);
    }
    restore_fds(saved);
    status
}

fn fork_and_wait(command: &Command, jobs: &mut Jobs, child: impl FnMut(&mut Jobs) -> i32) -> i32 {
    let mut job = jobs.new_job();
    match fork(&mut job, jobs, &command.text, &[], child) {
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
        CommandKind::Simple { assigns, words } => {
            jobs.take_subst_status();
            match expand_command_words(words, jobs) {
                Ok(argv) => {
                    let redirects = (&command.redirects[..], None);
                    exec_simple(&argv, (assigns, None), redirects, jobs, false, false)
                }
                Err(err) => report(err),
            }
        }
        kind => match apply_redirects(&command.redirects, jobs, None) {
            // The child exits after a subshell's or group's list: its last command can replace
            // it (see run_program_last).
            Ok(_) => match kind {
                CommandKind::Subshell(program) => {
                    if !jobs.check_stack("(") {
                        return 1;
                    }
                    run_list_tail(program, jobs, true)
                }
                CommandKind::Group(program) => {
                    if !jobs.check_stack("{") {
                        return 1;
                    }
                    run_list_tail(program, jobs, true)
                }
                _ => run_compound(kind, jobs),
            },
            Err(err) => report(err),
        },
    }
}

/// Run a compound command (not a subshell) in the shell: its redirections last while it runs.
fn run_compound_here(command: &Command, jobs: &mut Jobs) -> i32 {
    let mut saved = Vec::new();
    let status = match apply_redirects(&command.redirects, jobs, Some(&mut saved)) {
        Ok(()) => run_compound(&command.kind, jobs),
        Err(err) => {
            // Not looked at by run_and_or for a compound command (errexit_applies), but this
            // failure is the command's own.
            let status = report(err);
            restore_fds(std::mem::take(&mut saved));
            errexit_check(status, jobs);
            status
        }
    };
    restore_fds(saved);
    status
}

/// Run the commands of a compound command (2.9.4), without its redirections.
fn run_compound(kind: &CommandKind, jobs: &mut Jobs) -> i32 {
    let what = match kind {
        CommandKind::Subshell(_) => "(",
        CommandKind::Group(_) => "{",
        CommandKind::If { .. } => "if",
        CommandKind::Loop { until: true, .. } => "until",
        CommandKind::Loop { .. } => "while",
        CommandKind::For { .. } | CommandKind::ArithFor { .. } => "for",
        CommandKind::Case { .. } => "case",
        _ => "",
    };
    // Compound commands nest only as deep as the parser allows, but each level takes stack.
    if !what.is_empty() && !jobs.check_stack(what) {
        return 1;
    }
    run_compound_kind(kind, jobs)
}

fn run_compound_kind(kind: &CommandKind, jobs: &mut Jobs) -> i32 {
    let result = match kind {
        CommandKind::Simple { .. } => unreachable!("not a compound command"),
        CommandKind::Subshell(program) | CommandKind::Group(program) => Ok(run_list(program, jobs)),
        CommandKind::If {
            branches,
            otherwise,
        } => Ok(run_if(branches, otherwise.as_ref(), jobs)),
        CommandKind::Loop { until, cond, body } => Ok(run_loop(jobs, |jobs| {
            let status = errexit_ignored(jobs, |jobs| run_list(cond, jobs));
            if jobs.jump().is_none() && (status == 0) == *until {
                return None;
            }
            if jobs.jump().is_some() {
                return Some(status);
            }
            Some(run_list(body, jobs))
        })),
        CommandKind::For { name, words, body } => run_for(name, words.as_deref(), body, jobs),
        CommandKind::Case { word, arms } => run_case(word, arms, jobs),
        CommandKind::FuncDef { name, body } => define_function(name, body, jobs),
        // ((expr)): 0 if the value is not 0, else 1.
        CommandKind::Arith(expr) => {
            if jobs.option(Opt::Xtrace)
                && let Some(text) = super::ast::try_text(expr)
            {
                trace_line(&format!("(( {text} ))"), jobs);
            }
            arith_command(expr, jobs).map(|value| value.map_or(130, |value| i32::from(value == 0)))
        }
        CommandKind::ArithFor {
            init,
            cond,
            step,
            body,
        } => run_arith_for(init, cond, step, body, jobs),
    };
    result.unwrap_or_else(|err| expansion_failed(err, jobs))
}

/// if: the body of the first branch whose condition succeeds, else the else body.  The status is
/// that of the body run, or 0 if none was.
fn run_if(branches: &[(Program, Program)], otherwise: Option<&Program>, jobs: &mut Jobs) -> i32 {
    for (cond, body) in branches {
        let status = errexit_ignored(jobs, |jobs| run_list(cond, jobs));
        if jobs.jump().is_some() {
            return status;
        }
        if status == 0 {
            return run_list(body, jobs);
        }
    }
    otherwise.map_or(0, |body| run_list(body, jobs))
}

/// Run a loop.  pass runs one pass and returns its status, or None when the loop is done.  The
/// status is that of the last pass, or 0 if there was none.  Takes the break or continue meant
/// for this loop.
fn run_loop(jobs: &mut Jobs, mut pass: impl FnMut(&mut Jobs) -> Option<i32>) -> i32 {
    jobs.set_in_loop(true);
    let mut status = 0;
    while let Some(pass_status) = pass(jobs) {
        status = pass_status;
        match jobs.jump() {
            None => {}
            Some(Jump::Break(n)) => {
                jobs.set_jump((n > 1).then_some(Jump::Break(n - 1)));
                break;
            }
            Some(Jump::Continue(n)) if n > 1 => {
                jobs.set_jump(Some(Jump::Continue(n - 1)));
                break;
            }
            Some(Jump::Continue(_)) => jobs.set_jump(None),
            Some(Jump::Interrupt | Jump::Return(_) | Jump::Abort) => break,
        }
    }
    jobs.set_in_loop(false);
    status
}

/// for name in words: the words are expanded (split and globbed) first; without `in`, the
/// positional parameters.
fn run_for(
    name: &str,
    words: Option<&[Word]>,
    body: &Program,
    jobs: &mut Jobs,
) -> Result<i32, String> {
    let values: Vec<OsString> = match words {
        Some(words) => {
            let values = expand_words(words, jobs)?;
            if interrupted(jobs) {
                return Ok(128 + libc::SIGINT);
            }
            values
        }
        None => jobs.positional().iter().map(OsString::from).collect(),
    };
    // set -x shows the loop each time round, as bash.
    let header = jobs.option(Opt::Xtrace).then(|| {
        let words: Vec<String> = values
            .iter()
            .map(|value| trace_quote(&value.to_string_lossy()))
            .collect();
        format!("for {name} in {}", words.join(" "))
    });
    let mut values = values.into_iter();
    let mut failed = false;
    let status = run_loop(jobs, |jobs| {
        let value = values.next()?;
        if let Some(header) = &header {
            trace_line(header, jobs);
        }
        if builtins::set_var(jobs, name.into(), value) != 0 {
            // An assignment error (POSIX 2.8.1), as in assign_only.
            jobs.set_jump(Some(Jump::Abort));
            failed = true;
            return None;
        }
        Some(run_list(body, jobs))
    });
    Ok(if failed { 1 } else { status })
}

/// name() body: define a function.  As in bash's POSIX mode, a special built-in can't be
/// redefined, and trying ends a script.
fn define_function(name: &str, body: &Rc<Command>, jobs: &mut Jobs) -> Result<i32, String> {
    if builtins::POSIX_SPECIAL_BUILTINS.contains(&name) {
        if !jobs.interactive() {
            jobs.set_jump(Some(Jump::Abort));
        }
        // Status 2, as bash and dash.
        report(format!("`{name}': is a special builtin"));
        return Ok(2);
    }
    // Shared, not copied: a copy of a deep body could take more stack than is left.
    jobs.set_function(name.to_string(), Rc::clone(body));
    Ok(0)
}

/// Call a function: argv[0] is its name, the rest its arguments ($1 ...).  The assignments
/// before it last while it runs, as do the call's redirections; the positional parameters,
/// the loops running (break in the function doesn't leave them) and the variables it makes
/// `local` are restored when it returns.  The status is that of `return n`, or of the body.
fn call_function(
    body: &Command,
    argv: &[OsString],
    assigns: &[Assign],
    redirects: &[Redirect],
    jobs: &mut Jobs,
) -> i32 {
    let mut old_vars = Vec::new();
    let mut saved_fds = Vec::new();
    let mut set_up = |jobs: &mut Jobs| {
        for assign in assigns {
            let value = expand_text(&assign.value, jobs)?;
            trace_assign(&assign.name, &value, jobs);
            old_vars.push(builtins::save_var(jobs, &assign.name));
            if builtins::set_exported(jobs, assign.name.clone().into(), value.into()) != 0 {
                return Ok(false);
            }
        }
        trace(argv, jobs);
        apply_redirects(redirects, jobs, Some(&mut saved_fds))?;
        Ok(true)
    };
    let status = match set_up(jobs) {
        Ok(false) => {
            assign_error(jobs);
            1
        }
        Ok(true) if !jobs.enter(&argv[0].to_string_lossy()) => 1,
        Ok(true) => {
            let args = argv[1..]
                .iter()
                .map(|arg| arg.to_string_lossy().into_owned())
                .collect();
            let old_args = jobs.replace_positional(args);
            let old_loops = jobs.replace_loop_depth(0);
            jobs.push_frame();
            // Its errors say the file it was defined in (its lines are that file's), as bash.
            let name = argv[0].to_string_lossy();
            let old_file = jobs
                .function_file(&name)
                .map(|file| crate::set_script_name(Some(file)));
            // A ( ) body runs in a subshell, the others in this shell.
            let mut status = run_command(body, jobs);
            if let Some(old_file) = old_file {
                crate::set_script_name(old_file);
            }
            if let Some(Jump::Return(n)) = jobs.jump() {
                jobs.set_jump(None);
                status = n;
            }
            for var in jobs.pop_frame().into_iter().rev() {
                builtins::restore_var(jobs, var);
            }
            jobs.replace_loop_depth(old_loops);
            jobs.replace_positional(old_args);
            jobs.leave();
            status
        }
        Err(err) => expansion_failed(err, jobs),
    };
    restore_fds(saved_fds);
    for var in old_vars.into_iter().rev() {
        builtins::restore_var(jobs, var);
    }
    status
}

/// The value of the expression of a (( )) command or a for (( )), or None if Ctrl-C
/// interrupted a $(...) in it.  Its errors have bash's `((: ` in front (not the errors of its
/// expansions).
fn arith_command(expr: &Word, jobs: &mut Jobs) -> Result<Option<i64>, String> {
    let text = expand_arith(expr, jobs);
    if interrupted(jobs) {
        return Ok(None);
    }
    arith_status(&text?, jobs)
        .map(Some)
        .map_err(|err| format!("((: {err}"))
}

/// for ((init; cond; step)): init once, then the body while cond is not 0 (an empty cond is
/// 1), with step after each pass (also after continue).
fn run_arith_for(
    init: &Word,
    cond: &Word,
    step: &Word,
    body: &Program,
    jobs: &mut Jobs,
) -> Result<i32, String> {
    const INTERRUPTED: i32 = 128 + libc::SIGINT;
    if arith_command(init, jobs)?.is_none() {
        return Ok(INTERRUPTED);
    }
    let mut first = true;
    let mut stop = None;
    let status = run_loop(jobs, |jobs| {
        // None: Ctrl-C in a $(...) of the step or condition.
        let mut test = || -> Result<Option<bool>, String> {
            if !std::mem::take(&mut first) && arith_command(step, jobs)?.is_none() {
                return Ok(None);
            }
            if cond.0.is_empty() {
                return Ok(Some(true));
            }
            Ok(arith_command(cond, jobs)?.map(|value| value != 0))
        };
        match test() {
            Ok(Some(true)) => Some(run_list(body, jobs)),
            Ok(Some(false)) => None,
            Ok(None) => {
                stop = Some(Ok(INTERRUPTED));
                None
            }
            Err(err) => {
                stop = Some(Err(err));
                None
            }
        }
    });
    stop.unwrap_or(Ok(status))
}

/// case: run the body of the first arm with a pattern matching the word.  The status is the
/// body's, or 0 if no pattern matched.
fn run_case(word: &Word, arms: &[CaseArm], jobs: &mut Jobs) -> Result<i32, String> {
    let word = expand_text(word, jobs)?;
    if interrupted(jobs) {
        return Ok(128 + libc::SIGINT);
    }
    if jobs.option(Opt::Xtrace) {
        trace_line(&format!("case {} in", trace_quote(&word)), jobs);
    }
    let mut status = 0;
    let mut next = 0;
    'arms: while next < arms.len() {
        // The first arm from next whose pattern matches.
        let mut found = None;
        for (i, arm) in arms.iter().enumerate().skip(next) {
            for pattern in &arm.patterns {
                if crate::glob::matches(&expand_pattern(pattern, jobs)?, &word) {
                    found = Some(i);
                    break;
                }
            }
            if found.is_some() {
                break;
            }
        }
        let Some(mut i) = found else {
            break;
        };
        loop {
            let arm = &arms[i];
            status = run_list(&arm.body, jobs);
            if jobs.jump().is_some() {
                break 'arms;
            }
            i += 1;
            match arm.end {
                CaseEnd::Break => break 'arms,
                // The next arm's body, without matching (2.9.4.3).  ($? is what the last
                // command set: an empty body leaves it.)
                CaseEnd::FallThrough if i < arms.len() => {}
                CaseEnd::FallThrough => break 'arms,
                CaseEnd::Continue => {
                    next = i;
                    continue 'arms;
                }
            }
        }
    }
    Ok(status)
}

/// In a forked child: set the assignments in the environment, redirect, then run a built-in or
/// exec the program.
/// Can the variables of a command's assignments be set (none is readonly)?  Says which can't.
fn assigns_writable(assigns: &[Assign], jobs: &Jobs) -> bool {
    assigns
        .iter()
        .all(|assign| builtins::writable(jobs, OsStr::new(&assign.name)))
}

/// An assignment before a command failed (a readonly variable): a non-interactive shell exits
/// (POSIX 2.8.1, as bash and dash), whatever the command.
fn assign_error(jobs: &mut Jobs) {
    if !jobs.interactive() {
        jobs.set_jump(Some(Jump::Abort));
    }
}

/// Run a simple command in a process of its own: a forked child, or (in_shell) the shell, as
/// the last thing it does (see run_program_last).  A program replaces the process; a function
/// or built-in runs in it.  The assignments' values are expanded here unless given.
fn exec_simple(
    argv: &[OsString],
    (assigns, values): (&[Assign], Option<&[String]>),
    (redirects, targets): (&[Redirect], Option<&[Option<OsString>]>),
    jobs: &mut Jobs,
    mut no_functions: bool,
    in_shell: bool,
) -> i32 {
    for (i, assign) in assigns.iter().enumerate() {
        let value = match values.and_then(|values| values.get(i)) {
            Some(value) => Ok(value.clone()),
            None => expand_text(&assign.value, jobs),
        };
        match value {
            Ok(_) if !builtins::writable(jobs, assign.name.as_ref()) => return 1,
            Ok(value) => {
                trace_assign(&assign.name, &value, jobs);
                unsafe { env::set_var(&assign.name, value) }
            }
            Err(err) => return report(err),
        }
    }
    trace(argv, jobs);
    if let Err(err) = apply_redirects_with(redirects, targets, jobs, None) {
        return report(err);
    }
    // (A function named command replaces the built-in.)
    let (skip, prefixed, standard) = match argv.first() {
        Some(name) if name == "command" && !no_functions && jobs.function("command").is_some() => {
            (0, false, false)
        }
        _ => command_prefix(argv),
    };
    no_functions |= prefixed;
    let mut argv = &argv[skip..];
    // command -p: a program is looked for on the standard PATH, not $PATH.
    let resolved: Vec<OsString>;
    if standard
        && let Some(name) = argv.first().map(|name| name.to_string_lossy())
        && !name.contains('/')
        && !builtins::BUILTIN_NAMES.contains(&&*name)
        && let Some(path) = builtins::find_standard(&name)
    {
        resolved = std::iter::once(path.into_os_string())
            .chain(argv[1..].iter().cloned())
            .collect();
        argv = &resolved;
    }
    if argv.first().is_some_and(|name| name == "exec") {
        argv = &argv[1..];
        if argv.first().is_some_and(|word| word == "--") {
            argv = &argv[1..];
        }
        return Sys::exec_argv(argv, shell_path(jobs).as_deref());
    }
    if argv.is_empty() {
        return jobs.take_subst_status().unwrap_or(0);
    }
    if let Some(function) = jobs
        .function(&argv[0].to_string_lossy())
        .filter(|_| !no_functions)
    {
        return call_function(&function, argv, &[], &[], jobs);
    }
    if let Some(status) = run_builtin(argv, jobs) {
        return status;
    }
    if in_shell {
        // The shell's own signal actions (traps, an ignored SIGINT) aren't the program's.
        Sys::exec_shell(argv, shell_path(jobs).as_deref())
    } else {
        Sys::exec_argv(argv, shell_path(jobs).as_deref())
    }
}

/// Run a built-in in the shell: its redirections and (for a regular built-in) assignments last
/// only while it runs.
fn run_builtin_here(
    argv: &[OsString],
    assigns: &[Assign],
    redirects: &[Redirect],
    jobs: &mut Jobs,
    after_command: bool,
) -> i32 {
    // `command` takes a special built-in's special properties away (POSIX 2.14).
    let name = argv[0].to_string_lossy();
    let special = !after_command && builtins::POSIX_SPECIAL_BUILTINS.contains(&&*name);
    let mut old_vars = Vec::new();
    let mut saved = Vec::new();
    let mut assign_failed = false;
    builtins::take_error();
    let mut run = |jobs: &mut Jobs| {
        for assign in assigns {
            let value = expand_text(&assign.value, jobs)?;
            trace_assign(&assign.name, &value, jobs);
            let set = if special {
                builtins::set_var(jobs, assign.name.clone().into(), value.into())
            } else {
                // Exported while it runs, then the variable is as it was (even if the built-in
                // set it: y=1 read y keeps the old y, as in sh).
                let local = jobs.local_here(OsStr::new(&assign.name));
                old_vars.push((builtins::save_var(jobs, &assign.name), local));
                builtins::set_exported(jobs, assign.name.clone().into(), value.into())
            };
            if set != 0 {
                assign_failed = true;
                return Ok(1);
            }
        }
        // Ctrl-C in a $(...) of an assignment stops the command, as in sh.
        if interrupted(jobs) {
            return Ok(128 + libc::SIGINT);
        }
        trace(argv, jobs);
        apply_redirects(redirects, jobs, Some(&mut saved))?;
        Ok::<i32, String>(run_builtin(argv, jobs).unwrap_or(127))
    };
    let result = run(jobs);
    // A special built-in's error (an assignment, a redirection or the built-in itself) ends a
    // script (POSIX 2.8.1; an assignment error stops the command at the prompt too, as bash).
    // Some errors don't count (see builtins::builtin_warning).
    let failed = result.is_err() || builtins::take_error();
    if special && (assign_failed || (failed && !jobs.interactive())) {
        jobs.set_jump(Some(Jump::Abort));
    } else if assign_failed {
        assign_error(jobs);
    }
    let status = result.unwrap_or_else(report);
    restore_fds(saved);
    // x=1 local x=2: the local stays (as in bash and dash), not the variable from before.
    let declares = argv[0] == "local";
    for (var, was_local) in old_vars.into_iter().rev() {
        if declares && jobs.local_here(&var.name) {
            if !was_local {
                builtins::keep_new_local(jobs, var);
            }
        } else {
            builtins::restore_var(jobs, var);
        }
    }
    status
}

/// Assignments and redirections with no command: the assignments set shell variables, the
/// redirections are done (creating files) and undone.  The status is that of the last command
/// substitution, or 0.
fn assign_only(assigns: &[Assign], command: &Command, jobs: &mut Jobs) -> i32 {
    let redirects = &command.redirects;
    for assign in assigns {
        match expand_text(&assign.value, jobs) {
            Ok(value) => {
                trace_assign(&assign.name, &value, jobs);
                if builtins::set_var(jobs, assign.name.clone().into(), value.into()) != 0 {
                    // An assignment error stops the command (and a script, POSIX 2.8.1).
                    jobs.set_jump(Some(Jump::Abort));
                    return 1;
                }
            }
            Err(err) => return expansion_failed(err, jobs),
        }
    }
    // With no command, the redirections are done in a subshell (POSIX 2.9.1.3, bash):
    // `<${x=f}` doesn't set x.  Forked only when an expansion in them could change the shell.
    if redirects
        .iter()
        .any(|redirect| may_assign(&redirect.target.0))
    {
        return redirect_subshell(command, jobs);
    }
    let mut saved = Vec::new();
    let status = match apply_redirects(redirects, jobs, Some(&mut saved)) {
        Ok(_) => jobs.take_subst_status().unwrap_or(0),
        Err(err) => report(err),
    };
    restore_fds(saved);
    status
}

/// Could expanding these parts set a variable (${x=word}, $((x=1)))?
fn may_assign(parts: &[WordPart]) -> bool {
    parts.iter().any(|part| match part {
        WordPart::DQuoted(parts) => may_assign(parts),
        WordPart::Param(param) => param
            .op
            .as_ref()
            .is_some_and(|(op, word)| op.ends_with('=') || may_assign(&word.0)),
        WordPart::Arith(_) => true,
        WordPart::Lit(_) | WordPart::Quoted(_) | WordPart::CmdSubst(_) | WordPart::Tilde(_) => {
            false
        }
    })
}

/// A command's redirections, with no command name, done in a forked child.  An expansion error
/// in them still ends a script (POSIX 2.8.1): the child says so with a byte on a pipe.
fn redirect_subshell(command: &Command, jobs: &mut Jobs) -> i32 {
    let (read, write): (RawFd, RawFd) = match Sys::anon_pipe() {
        Ok((read, write)) => (read.into(), write.into()),
        Err(err) => return report(err),
    };
    // Safety: read and write are this function's own new fds (close-on-exec).
    let (mut read, write) = unsafe { (File::from_raw_fd(read), File::from_raw_fd(write)) };
    let mut job = jobs.new_job();
    let child = |jobs: &mut Jobs| match apply_redirects(&command.redirects, jobs, None) {
        Ok(_) => jobs.take_subst_status().unwrap_or(0),
        Err(err) => {
            if jobs.jump() == Some(Jump::Abort) {
                let _ = (&write).write_all(b"a");
            }
            report(err)
        }
    };
    let status = match fork(&mut job, jobs, &command.text, &[write.as_raw_fd()], child) {
        Ok(()) => finish_run(false, job, jobs),
        Err(err) => {
            jobs.restore_terminal();
            report(err)
        }
    };
    drop(write);
    // The child has exited: what it wrote is there.  (Non-blocking: a process it started could
    // still hold the pipe open.)
    // Safety: fcntl on an open fd.
    unsafe { libc::fcntl(read.as_raw_fd(), libc::F_SETFL, libc::O_NONBLOCK) };
    let mut byte = [0u8; 1];
    if matches!(read.read(&mut byte), Ok(1)) {
        jobs.set_jump(Some(Jump::Abort));
    }
    status
}

/// Run program in a child with its standard output read back (command substitution).  Its
/// status is kept for a command with no words (see Jobs::take_subst_status).
pub(crate) fn capture(program: &Program, jobs: &mut Jobs) -> String {
    let mut output = Vec::new();
    let mut job = jobs.new_job();
    // As in sh, a command substitution has no job control: it stays in the shell's process
    // group and never takes the terminal.
    job.set_no_job_control();
    let started = Sys::anon_pipe().and_then(|(read, write)| {
        let (read, write): (RawFd, RawFd) = (read.into(), write.into());
        let result = fork(&mut job, jobs, "$(...)", &[write], |jobs| {
            jobs.enter_substitution();
            if write != 1 {
                unsafe {
                    libc::dup2(write, 1);
                    libc::close(write);
                }
            }
            run_program_last(program, jobs)
        });
        unsafe { libc::close(write) };
        let mut file = unsafe { File::from_raw_fd(read) };
        result.and_then(|()| file.read_to_end(&mut output).map(|_| ()))
    });
    let status = match started {
        Ok(()) => {
            let status = Sys::wait_job(&mut job).unwrap_or(0);
            if job.killed_by(libc::SIGINT) {
                crate::signals::note_interrupt();
            }
            status
        }
        Err(err) => {
            if !job.is_empty() {
                Sys::wait_job(&mut job);
            }
            report(err)
        }
    };
    jobs.set_subst_status(status);
    String::from_utf8_lossy(&output).into_owned()
}

/// Before running a command whose words were just expanded: was there a Ctrl-C (while a
/// `$(...)` in them ran, or while the shell was busy)?  Then an interactive shell runs nothing
/// more of the line (`rm $(find ...)` must not run with half the output).
fn interrupted(jobs: &mut Jobs) -> bool {
    if jobs.interactive() && crate::signals::take_interrupt() {
        jobs.set_jump(Some(Jump::Interrupt));
        true
    } else {
        false
    }
}

/// An expansion failed: report it, unless Ctrl-C interrupted a $(...) in it (the error is then
/// a result of that: `$(( 2 + $(sleep 5) ))`).
fn expansion_failed(err: String, jobs: &mut Jobs) -> i32 {
    abort_if_deep(jobs);
    if interrupted(jobs) {
        128 + libc::SIGINT
    } else {
        report(err)
    }
}

/// set -x: write $PS4 and the words of a command to standard error, quoted so they could be
/// read back, as it is about to run (after the expansions, before the redirections).
fn trace(words: &[OsString], jobs: &mut Jobs) {
    if jobs.option(Opt::Xtrace) {
        let words: Vec<String> = words
            .iter()
            .map(|word| trace_quote(&word.to_string_lossy()))
            .collect();
        trace_line(&words.join(" "), jobs);
    }
}

/// set -x: an assignment, as it is made.
fn trace_assign(name: &str, value: &str, jobs: &mut Jobs) {
    if jobs.option(Opt::Xtrace) {
        trace_line(&format!("{name}={}", trace_quote(value)), jobs);
    }
}

/// set -x: write $PS4 (expanded; "+ " if unset) and text to standard error.
fn trace_line(text: &str, jobs: &mut Jobs) {
    let prefix = match super::expand::param_value(jobs, "PS4") {
        None => "+ ".to_string(),
        Some(ps4) => expand_quietly(&ps4, jobs),
    };
    // Its first char again for each $(...) it is in (bash: ++ echo in).
    let prefix = match prefix.chars().next() {
        Some(first) => first.to_string().repeat(jobs.substitutions()) + &prefix,
        None => prefix,
    };
    let _ = io::stdout().flush();
    errln!("{prefix}{text}");
}

/// Expand text as a prompt is (PS1, PS4, $ENV): parameters, `$(...)` and `$((...))`, without
/// tracing what that runs (set -x) and leaving $? alone.  An error leaves the text as it is.
pub(crate) fn expand_quietly(text: &str, jobs: &mut Jobs) -> String {
    let jump = jobs.jump();
    let xtrace = jobs.option(Opt::Xtrace);
    let status = jobs.last_status();
    jobs.set_option(Opt::Xtrace, false);
    let expanded = super::parse::parse_expandable(text)
        .ok()
        .and_then(|word| expand_text(&word, jobs).ok());
    jobs.set_option(Opt::Xtrace, xtrace);
    jobs.set_last_status(status);
    jobs.set_jump(jump);
    expanded.unwrap_or_else(|| text.to_string())
}

/// A word as set -x shows it: as it is if that reads back the same, else in single quotes.
fn trace_quote(word: &str) -> String {
    let plain = !word.is_empty()
        && word.chars().all(|ch| {
            ch.is_alphanumeric()
                || matches!(
                    ch,
                    '_' | '@' | '%' | '+' | '=' | ':' | ',' | '.' | '/' | '-'
                )
        });
    if plain {
        word.to_string()
    } else if word.chars().any(char::is_control) {
        // $'...' (bash), which can show a tab or newline as \t, \n.
        let mut quoted = String::from("$'");
        for ch in word.chars() {
            match ch {
                '\t' => quoted.push_str("\\t"),
                '\n' => quoted.push_str("\\n"),
                '\r' => quoted.push_str("\\r"),
                '\\' | '\'' => {
                    quoted.push('\\');
                    quoted.push(ch);
                }
                ch if ch.is_control() => quoted.push_str(&format!("\\{:03o}", ch as u32)),
                ch => quoted.push(ch),
            }
        }
        quoted.push('\'');
        quoted
    } else {
        format!("'{}'", word.replace('\'', r"'\''"))
    }
}

/// Print an error the way sh does and return status 1.
fn report(err: impl std::fmt::Display) -> i32 {
    let _ = io::stdout().flush();
    errln!("{}: {err}", crate::msg_prefix());
    1
}

/// An fd saved before a redirection changed it: (fd, None if it was closed, else a copy of it
/// and whether it was close-on-exec).
type Saved = Vec<(RawFd, Option<(RawFd, bool)>)>;

/// Remember fd before a redirection changes it (if saved is given and it isn't saved yet).
fn save_fd(fd: RawFd, saved: &mut Option<&mut Saved>) -> Result<(), String> {
    if let Some(saved) = saved
        && !saved.iter().any(|(f, _)| *f == fd)
    {
        if fd == 1 {
            let _ = io::stdout().flush();
        }
        let copy = unsafe { libc::fcntl(fd, libc::F_DUPFD_CLOEXEC, 10) };
        if copy < 0 {
            // A closed fd is restored by closing it; any other failure (out of fds) would
            // lose the original, so the redirection fails.
            let err = io::Error::last_os_error();
            if err.raw_os_error() != Some(libc::EBADF) {
                return Err(format!("{fd}: {}", crate::error_reason(&err)));
            }
        }
        let cloexec = unsafe { libc::fcntl(fd, libc::F_GETFD) } & libc::FD_CLOEXEC != 0;
        saved.push((fd, (copy >= 0).then_some((copy, cloexec))));
    }
    Ok(())
}

/// Put back the fds changed by redirections (in reverse order).
fn restore_fds(saved: Saved) {
    let _ = io::stdout().flush();
    for (fd, copy) in saved.into_iter().rev() {
        unsafe {
            match copy {
                Some((copy, cloexec)) => {
                    libc::dup2(copy, fd);
                    libc::close(copy);
                    if cloexec {
                        libc::fcntl(fd, libc::F_SETFD, libc::FD_CLOEXEC);
                    }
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
    if let Err(err) = save_fd(fd, saved) {
        if close_source && source != fd {
            unsafe { libc::close(source) };
        }
        return Err(err);
    }
    if source == fd {
        // A file opened onto the fd itself (it was free): it must survive exec.
        unsafe { libc::fcntl(fd, libc::F_SETFD, 0) };
        return Ok(());
    }
    let result = unsafe { libc::dup2(source, fd) };
    let err = io::Error::last_os_error();
    if close_source {
        unsafe { libc::close(source) };
    }
    if result < 0 {
        return Err(format!("{source}: {}", crate::error_reason(&err)));
    }
    Ok(())
}

/// Open path for `>` with set -C (noclobber): a new file, or one that isn't a regular file
/// (/dev/null, a FIFO), but not a regular file that exists.
fn open_new(path: &OsString) -> Result<RawFd, String> {
    let failed =
        |err: io::Error| format!("{}: {}", path.to_string_lossy(), crate::error_reason(&err));
    match OpenOptions::new().write(true).create_new(true).open(path) {
        Ok(file) => Ok(file.into_raw_fd()),
        Err(err) if err.kind() == io::ErrorKind::AlreadyExists => {
            // Opened without O_CREAT, so it can't make a regular file now; one there already
            // is checked on the fd opened (not by name, which could change in between).  A
            // symlink to nothing exists too (as bash says).
            let exists = || format!("{}: cannot overwrite existing file", path.to_string_lossy());
            let file = OpenOptions::new().write(true).open(path).map_err(|err| {
                if err.kind() == io::ErrorKind::NotFound {
                    exists()
                } else {
                    failed(err)
                }
            })?;
            if file.metadata().map_err(failed)?.is_file() {
                return Err(format!(
                    "{}: cannot overwrite existing file",
                    path.to_string_lossy()
                ));
            }
            Ok(file.into_raw_fd())
        }
        Err(err) => Err(failed(err)),
    }
}

/// Do the redirections in order.  If saved is given, the fds they change are saved there first
/// (to be put back with restore_fds).
fn apply_redirects(
    redirects: &[Redirect],
    jobs: &mut Jobs,
    saved: Option<&mut Saved>,
) -> Result<(), String> {
    apply_redirects_with(redirects, None, jobs, saved)
}

/// The targets of redirections (the file or fd; None for a here-document), expanded.  For a
/// program, this is done before the shell forks, so an expansion error in one ends a script
/// (POSIX 2.8.1) as it does for the command's other words.
fn expand_redirect_targets(
    redirects: &[Redirect],
    jobs: &mut Jobs,
) -> Result<Vec<Option<OsString>>, String> {
    redirects
        .iter()
        .map(|redirect| match redirect.op {
            RedirOp::HereString | RedirOp::HereDoc | RedirOp::HereDocTabs => Ok(None),
            _ => expand_target(&redirect.target, jobs).map(Some),
        })
        .collect()
}

/// apply_redirects, with the targets already expanded if targets is given (see
/// expand_redirect_targets).
fn apply_redirects_with(
    redirects: &[Redirect],
    targets: Option<&[Option<OsString>]>,
    jobs: &mut Jobs,
    mut saved: Option<&mut Saved>,
) -> Result<(), String> {
    for (i, redirect) in redirects.iter().enumerate() {
        let expand_target = |word: &Word, jobs: &mut Jobs| match targets
            .and_then(|targets| targets.get(i).cloned().flatten())
        {
            Some(target) => Ok(target),
            None => expand_target(word, jobs),
        };
        let fd = redirect.fd.unwrap_or(redirect.op.default_fd());
        // Save fd before opening anything: if it is free, the file opened could get its number.
        save_fd(fd, &mut saved)?;
        let open = |path: &OsString, options: &mut OpenOptions| {
            let file = options.open(path).map_err(|err| {
                format!("{}: {}", path.to_string_lossy(), crate::error_reason(&err))
            })?;
            Ok::<RawFd, String>(file.into_raw_fd())
        };
        let mut options = OpenOptions::new();
        let noclobber = jobs.option(crate::options::Opt::Noclobber);
        let source = match redirect.op {
            RedirOp::In => open(&expand_target(&redirect.target, jobs)?, options.read(true))?,
            RedirOp::Out | RedirOp::OutErr if noclobber => {
                open_new(&expand_target(&redirect.target, jobs)?)?
            }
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
                    unsafe { libc::close(fd) };
                    continue;
                }
                let (number, close) = match target.strip_suffix('-') {
                    Some(number) => (number, true),
                    None => (target.as_str(), false),
                };
                match number.parse::<RawFd>() {
                    Ok(source) => {
                        // n>&m- closes m: put it back afterwards too.
                        if close && source != fd {
                            save_fd(source, &mut saved)?;
                        }
                        dup_to(source, fd, close, &mut saved)?;
                        continue;
                    }
                    // >&file (without an fd) is &>file, as in bash.
                    Err(_) if redirect.op == RedirOp::DupOut && redirect.fd.is_none() => {
                        let target = OsString::from(target);
                        let source = if noclobber {
                            open_new(&target)?
                        } else {
                            open(&target, options.write(true).create(true).truncate(true))?
                        };
                        dup_to(source, 1, true, &mut saved)?;
                        dup_to(1, 2, false, &mut saved)?;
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
        if matches!(redirect.op, RedirOp::OutErr | RedirOp::AppendOutErr) {
            dup_to(fd, 2, false, &mut saved)?;
        }
    }
    Ok(())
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
