//! A POSIX shell with no Lisp: the `shell` crate on its own, run as sh runs.
//!
//! - `shell -c 'text' [name [arg ...]]`, `shell script [arg ...]`, `shell [-s] [arg ...]`
//!   (commands from stdin), and the `set` options (`-e`, `-o pipefail` ...) on the command line.
//! - A login shell (`-l`, or a name starting with `-`) reads `/etc/profile` and
//!   `~/.profile`; an interactive one then reads the file `$ENV` names.
//! - On a terminal: line editing (emacs keys, or vi keys after `set -o vi`), `$PS1` and `$PS2`,
//!   history in `$HISTFILE` (default `~/.sh_history`), job control.
//!
//! It exits with the status of the last command, as sh does.
use shell::config::{ScriptMode, get_config};
use shell::jobs::Jobs;
use shell::options::Opt;
use shell::platform::{Platform, STDIN_FILENO, Sys};
use shell::posix::Completeness;
use shell::startup::PromptKind;
use sl_liner::{
    Buffer, Context, DefaultEditorRules, FilenameCompleter, NewlineRule, Prompt, keymap,
};
use std::io::{ErrorKind, Write};

/// eprintln! that ignores a failed write (2>&-), as the shell crate's errln! does.
macro_rules! errln {
    ($($arg:tt)*) => {{
        let _ = writeln!(std::io::stderr(), $($arg)*);
    }};
}

fn main() {
    shell::signals::save_startup_signals();
    // A shell dies of SIGPIPE (the Rust runtime ignores it), --help into a closed pipe too.
    shell::startup::default_sigpipe();
    let Some(config) = get_config(shell::config::SHELL_HELP) else {
        return;
    };
    if config.mode == Some(ScriptMode::Lisp) {
        errln!("{}: --lisp: this shell has no Lisp", shell::shell_name());
        std::process::exit(2);
    }
    shell::startup::init_env();
    let mut jobs = Jobs::new(false);
    shell::startup::init_vars();
    // Shell options from the command line; -o alone lists them (as bash and dash, then goes
    // on).
    for (opt, on) in &config.options {
        // (See Jobs::defer_monitor.)
        if *opt == Opt::Monitor && config.interactive_on_tty() {
            jobs.defer_monitor(*on);
        } else {
            jobs.set_option(*opt, *on);
        }
    }
    if let Some(plus) = config.list_options {
        shell::builtins::print_options(&jobs, !plus);
    }
    let status = if let Some(command) = &config.command {
        // As sh -c: the operands are $0 (the shell's name without one) and $1 ...
        let mut args = config.args.clone().into_iter();
        let arg0 = args.next().unwrap_or_else(shell::shell_arg0);
        jobs.set_args(arg0.clone(), args.collect());
        if config.interactive {
            interactive_without_terminal(&mut jobs);
        }
        shell::startup::read_startup_files(config.login, config.interactive, &mut jobs);
        // Errors say "$0: line 2: ..." (as bash).  No job control (as sh).
        shell::set_script_name(Some(arg0));
        shell::posix::exec::run_script_text(command, &mut jobs)
    } else if let (Some(script), Some(path)) = (&config.script, &config.script_path) {
        match shell::input::open_script(path) {
            Ok(mut file) => {
                jobs.set_args(script.clone(), config.args.clone());
                if config.interactive {
                    interactive_without_terminal(&mut jobs);
                }
                shell::startup::read_startup_files(config.login, config.interactive, &mut jobs);
                shell::set_script_name(Some(script.clone()));
                shell::posix::exec::run_script(&mut file, &mut jobs)
            }
            Err(status) => status,
        }
    } else {
        // Commands from stdin (-s, or no operands): the operands are the positional
        // parameters.
        jobs.set_args(shell::shell_arg0(), config.args.clone());
        if Sys::is_tty(STDIN_FILENO) {
            shell::startup::interactive_tty(&mut jobs);
            shell::startup::read_startup_files(config.login, true, &mut jobs);
            interactive(&mut jobs)
        } else {
            if config.interactive {
                interactive_without_terminal(&mut jobs);
            }
            shell::startup::read_startup_files(config.login, config.interactive, &mut jobs);
            shell::set_script_name(Some(shell::shell_arg0()));
            // sh -i writes its prompts to stderr.
            let prompts = config.interactive;
            let mut input = shell::input::StdinInput::new();
            shell::posix::exec::run_input(&mut input, &mut jobs, prompts)
        }
    };
    jobs.reap_procs();
    // The shell is exiting: its EXIT trap.
    let status = shell::traps::run_exit_trap(status, &mut jobs);
    let _ = std::io::stdout().flush();
    std::process::exit(status);
}

/// -i without a terminal: an interactive shell, as sh -i.  Errors don't end it; SIGINT,
/// SIGTERM and SIGQUIT don't kill it; `$-` has i.  Job control only with -m.
fn interactive_without_terminal(jobs: &mut Jobs) {
    jobs.set_interactive(true);
    shell::startup::interactive_signals(jobs.option(Opt::Monitor));
}

/// Enter always gives the line back: the shell itself asks for more with $PS2 (as sh) when
/// the command isn't complete.
struct EnterRunsLine;

impl NewlineRule for EnterRunsLine {
    fn evaluate_on_newline(&self, _buf: &Buffer) -> bool {
        true
    }
}

/// Which keys the line editor uses (set -o vi or emacs).
#[derive(Clone, Copy, PartialEq, Eq)]
enum Keys {
    Emacs,
    Vi,
}

fn set_keys(con: &mut Context, keys: Keys) {
    match keys {
        Keys::Vi => con.set_keymap(Box::new(keymap::Vi::new())),
        Keys::Emacs => con.set_keymap(Box::new(keymap::Emacs::new())),
    };
}

/// The history file: $HISTFILE, else ~/.sh_history (shell variables: .profile may set
/// HISTFILE without exporting it).
fn history_file(jobs: &Jobs) -> Option<String> {
    let var = |name| shell::posix::expand::param_value(jobs, name).filter(|v| !v.is_empty());
    var("HISTFILE")
        .or_else(|| var("HOME").map(|home| format!("{}/.sh_history", home.trim_end_matches('/'))))
}

/// Read one line with the prompt.  None at the end of input (Ctrl-D); Some(None) for Ctrl-C.
fn read_line(con: &mut Context, prompt: String, jobs: &mut Jobs) -> Option<Option<String>> {
    let mut errors = 0;
    loop {
        match con.read_line(Prompt::from(prompt.clone()), None) {
            Ok(line) => return Some(Some(line)),
            Err(err) => match err.kind() {
                ErrorKind::UnexpectedEof => return None,
                ErrorKind::Interrupted => {
                    // Ctrl-C (read as a key): an INT trap runs, as for the signal.
                    shell::signals::note_ctrl_c();
                    return Some(None);
                }
                _ => {
                    // Usually the terminal can be put back, but don't spin forever if the
                    // input is gone.
                    errors += 1;
                    if errors > 3 {
                        let reason = shell::error_reason(&err);
                        errln!("{}: error on input: {reason}", shell::shell_name());
                        return None;
                    }
                    jobs.restore_terminal();
                }
            },
        }
    }
}

/// The interactive shell on a terminal: read commands with $PS1 (and $PS2 for more of one)
/// and run them.  Returns the last status.
fn interactive(jobs: &mut Jobs) -> i32 {
    let mut con = Context::new();
    con.set_completer(Box::new(FilenameCompleter::new(None::<String>)));
    con.set_editor_rules(Box::new(DefaultEditorRules::custom(
        sl_liner::DefaultWordDivideRule,
        EnterRunsLine,
    )));
    let mut keys = if jobs.option(Opt::Vi) {
        Keys::Vi
    } else {
        Keys::Emacs
    };
    set_keys(&mut con, keys);
    if let Some(file) = history_file(jobs)
        && let Err(err) = con.history.set_file_name_and_load_history(&file)
        // No file yet (or no home directory): nothing to load.
        && err.kind() != ErrorKind::NotFound
    {
        errln!(
            "{}: {file}: {}",
            shell::shell_name(),
            shell::error_reason(&err)
        );
    }
    // (The shell is interactive on the terminal already: see interactive_tty.)
    let mut status = 0;
    // $LINENO counts the lines typed; ! in $PS1 is the number of the next command.
    let mut next_line = 1;
    let mut eofs = 0;
    let mut commands = 1;
    'commands: loop {
        shell::traps::run_pending(jobs);
        jobs.reap_procs();
        let wanted = if jobs.option(Opt::Vi) {
            Keys::Vi
        } else {
            Keys::Emacs
        };
        if wanted != keys {
            keys = wanted;
            set_keys(&mut con, keys);
        }
        let mut text = String::new();
        let mut kind = PromptKind::Primary;
        let line = next_line;
        loop {
            let prompt = shell::startup::prompt(kind, commands, jobs);
            let Some(read) = read_line(&mut con, prompt, jobs) else {
                if text.is_empty() {
                    if shell::startup::ignore_eof(jobs, &mut eofs) || !jobs.may_leave() {
                        continue;
                    }
                    // Ctrl-D at $PS1: exit with the last status, as sh does.
                    break 'commands;
                }
                // The end in the middle of a command: run it, for its error.
                break;
            };
            eofs = 0;
            // Traps of signals that came while the line was read.
            shell::traps::run_pending(jobs);
            let Some(read) = read else {
                // Ctrl-C: forget the command; $? is 130, as bash.
                status = 130;
                jobs.set_last_status(status);
                continue 'commands;
            };
            next_line += 1 + read.matches('\n').count();
            if !text.is_empty() {
                text.push('\n');
            }
            text.push_str(&read);
            let complete = shell::posix::completeness_with(&text, &|name| jobs.get_alias(name));
            if complete != Completeness::Incomplete {
                break;
            }
            kind = PromptKind::Continuation;
        }
        if text.trim().is_empty() {
            continue;
        }
        if let Err(err) = con.history.push(text.clone()) {
            errln!(
                "{}: history: {}",
                shell::shell_name(),
                shell::error_reason(&err)
            );
        }
        commands += 1;
        status = shell::posix::exec::run_typed(&text, line, jobs);
    }
    status
}
