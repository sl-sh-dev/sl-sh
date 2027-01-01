//! The `shell` binary on a pseudo-terminal: what needs a terminal (job control, Ctrl-C and
//! Ctrl-Z, the terminal's settings and its foreground process group), which sh-spec can't
//! reach.  Each test starts `shell -i` (or a program around it) as the leader of a new session
//! whose controlling terminal is the pty, sends it keys and waits for text.

#![cfg(unix)]

use nix::libc;
use std::time::Duration;

mod term;
use term::Term;

/// The shell to test: PTY_TEST_SHELL (another build, to see a test fail without its fix), or
/// this crate's.
fn shell_path() -> String {
    std::env::var("PTY_TEST_SHELL").unwrap_or_else(|_| env!("CARGO_BIN_EXE_shell").to_owned())
}

/// `shell -i` on a new pty, at its first prompt.
fn shell(name: &str) -> Term {
    shell_ignoring(name, &[])
}

/// `shell -i` started with the signals in ignore ignored, at its first prompt.
fn shell_ignoring(name: &str, ignore: &'static [i32]) -> Term {
    let mut term = Term::start(name, &shell_path(), &["-i"], ignore);
    term.sync();
    term
}

#[test]
fn prompt_and_command() {
    let mut term = shell("prompt");
    term.run("echo hi-$((1+2))", "hi-3\r\n");
    term.send("exit\r");
    assert!(term.wait_exit().success());
}

/// M7: a shell started with SIGTTIN and SIGTTOU ignored (as some terminal programs leave them)
/// still runs its jobs with them at their defaults: a background job that reads the terminal
/// stops, instead of reading an error (EIO).
#[test]
fn background_read_stops_even_if_the_shell_started_ignoring_ttin() {
    let mut term = shell_ignoring("m7", &[libc::SIGTTIN, libc::SIGTTOU]);
    term.send("cat &\r");
    term.sync();
    term.run("sleep 1; jobs", "Stopped");
    term.send("kill -9 %1\r");
    term.sync();
    term.send("exit\r");
    term.wait_exit();
}

/// M8: with a stopped job and a newer one running in the background, the stopped job is the
/// current one (`+`), and fg continues it, as in bash and dash.
#[test]
fn the_stopped_job_is_current() {
    let mut term = shell("m8");
    term.send("sleep 30\r");
    term.pause(Duration::from_millis(500));
    term.send("\x1a");
    term.expect("Stopped");
    term.sync();
    term.send("sleep 31 &\r");
    term.sync();
    let listed = term.output_of("jobs");
    assert!(listed.contains("[1]+  Stopped"), "{listed:?}");
    assert!(listed.contains("[2]-  Running"), "{listed:?}");
    term.run("fg", "sleep 30\r\n");
    term.pause(Duration::from_millis(300));
    term.send("\x03");
    term.sync();
    term.send("kill %2; wait\r");
    term.sync();
    term.send("exit\r");
    term.wait_exit();
}

/// L23: Ctrl-C stops a built-in that waits to write to a full pipe (a FIFO nobody reads, open
/// for reading and writing so the open doesn't wait).
#[test]
fn ctrl_c_stops_a_builtin_blocked_writing() {
    let mut term = shell("l23");
    term.send("mkfifo f; exec 7<>f\r");
    term.sync();
    term.send("while :; do echo xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx; done >&7\r");
    term.pause(Duration::from_millis(500));
    term.send("\x03");
    term.sync();
    term.send("exit\r");
    term.wait_exit();
}

/// The line editor's terminal fds are out of the way of the ones a user opens at the prompt
/// (3 and up; bash's user, 10 and up).
#[test]
fn low_fds_are_the_users() {
    let mut term = shell("fd34");
    term.run(
        "exec 3>x 4>y 10>z 11>w; echo 3 >&3; echo 4 >&4; echo 10 >&10; echo 11 >&11; cat x y z w",
        "3\r\n4\r\n10\r\n11\r\n",
    );
    term.send("exit\r");
    term.wait_exit();
}

/// L25: `exec cmd` at the prompt of a shell started by another program gives the terminal back
/// to that program's process group first: when cmd ends, the program can read the terminal
/// (it stopped, SIGTTIN, as a background process).  If the exec fails, the shell takes the
/// terminal again.
#[test]
fn exec_at_the_prompt_gives_the_terminal_back() {
    let script = format!("'{}' -i; echo back; read x; echo got-$x", shell_path());
    let mut term = Term::start("l25", "/bin/sh", &["-c", &script], &[]);
    term.sync();
    // An exec that fails leaves the shell with the terminal, reading and running jobs: it is
    // still its process group's leader.  (getpgid from here: the nix build sandbox has no ps.)
    term.send("exec /nonexistent/x\r");
    term.sync();
    let pid: i32 = term
        .output_of("echo pid-$$-")
        .split("pid-")
        .filter_map(|rest| rest.split('-').next()?.parse().ok())
        .next()
        .expect("the shell's pid");
    // SAFETY: getpgid only takes an integer.
    let pgid = unsafe { libc::getpgid(pid) };
    assert_eq!(pgid, pid, "the shell is not its process group's leader");
    term.run("echo own-$((2+2))", "own-4\r\n");
    term.send("exec true\r");
    term.expect("back\r\n");
    term.pause(Duration::from_millis(300));
    term.send("yes\r");
    term.expect("got-yes");
    term.wait_exit();
}

/// L26: a signal that ends the shell while it waits at its prompt (the line editor has the
/// terminal raw) puts the terminal's settings back first: the program that started the shell
/// finds it as it was.
#[test]
fn a_signal_at_the_prompt_leaves_the_terminal_as_it_was() {
    let script = format!(
        "'{}' -i; if stty -a | grep -q -- -icanon; then echo RAW; else echo COOKED; fi",
        shell_path()
    );
    let mut term = Term::start("l26", "/bin/sh", &["-c", &script], &[]);
    let out = term.output_of("echo pid-$$-");
    let pid: i32 = out
        .split("pid-")
        .filter_map(|rest| rest.split('-').next()?.parse().ok())
        .next()
        .expect("the shell's pid");
    term.pause(Duration::from_millis(200));
    // SAFETY: kill only takes integers.
    unsafe { libc::kill(pid, libc::SIGHUP) };
    term.expect("COOKED");
    term.wait_exit();
}

/// L27: after a Ctrl-C stops a command, the next prompt starts a line of its own (the terminal
/// showed ^C), as in bash: a foreground job, one brought back with fg, a $( ), `wait`, a loop
/// in the shell.
#[test]
fn a_newline_after_ctrl_c() {
    let mut term = shell("l27");
    for line in [
        "sleep 30",
        "echo x$(sleep 30)y",
        "sleep 30 & wait",
        "while :; do :; done",
    ] {
        term.send(&format!("{line}\r"));
        term.pause(Duration::from_millis(500));
        term.send("\x03");
        term.expect("^C\r\n");
        term.sync();
    }
    term.send("kill %1 2>/dev/null; sleep 30\r");
    term.pause(Duration::from_millis(500));
    term.send("\x1a");
    term.expect("Stopped");
    term.sync();
    term.send("fg\r");
    term.pause(Duration::from_millis(500));
    term.send("\x03");
    term.expect("^C\r\n");
    term.sync();
    term.send("exit\r");
    term.wait_exit();
}

/// L25 after `set +m`: the shell still has its own process group and the terminal, and still
/// gives them back before exec.
#[test]
fn exec_after_set_plus_m_gives_the_terminal_back() {
    let script = format!("'{}' -i; echo back; read x; echo got-$x", shell_path());
    let mut term = Term::start("l25m", "/bin/sh", &["-c", &script], &[]);
    term.sync();
    term.send("set +m\r");
    term.sync();
    term.send("exec true\r");
    term.expect("back\r\n");
    term.pause(Duration::from_millis(300));
    term.send("yes\r");
    term.expect("got-yes");
    term.wait_exit();
}

/// L30: HISTFILE set at the prompt is the history file from the next command on (it was read
/// once, at start-up).
#[test]
fn histfile_set_at_the_prompt_is_used() {
    let mut term = shell("histfile");
    term.send("HISTFILE=$PWD/other_history\r");
    term.sync();
    term.send("echo marker-$((2+3))\r");
    term.sync();
    let other = term.output_of("cat other_history");
    assert!(other.contains("echo marker-$((2+3))"), "{other:?}");
    let default = term.output_of("cat .sh_history");
    assert!(!default.contains("marker"), "{default:?}");
    term.send("exit\r");
    assert!(term.wait_exit().success());
}

/// An INT trap at the prompt: Ctrl-C during a foreground command runs the trap, and the rest of
/// the line goes on (as dash; bash goes on without running it).
#[test]
fn an_int_trap_runs_and_the_line_goes_on() {
    let mut term = shell("int-trap");
    term.send("trap 'echo trapped-$((1+1))' INT\r");
    term.sync();
    term.send("sleep 30; echo after-$((2+1))\r");
    term.pause(Duration::from_millis(500));
    term.send("\x03");
    term.expect("^C\r\ntrapped-2\r\n");
    term.expect("after-3\r\n");
    term.sync();
    term.send("exit\r");
    term.wait_exit();
}

/// L30: a new HOME doesn't move the history (only HISTFILE does), and a HISTSIZE over the
/// default is set before a history file is loaded: the file keeps all its lines.
#[test]
fn history_follows_histfile_only_and_histsize() {
    let mut term = shell("histsize");
    term.send("mkdir h2; HISTSIZE=5000\r");
    term.sync();
    term.send("HOME=$PWD/h2\r");
    term.sync();
    term.send("echo after-home-$((1+1))\r");
    term.sync();
    let listing = term.output_of("ls -a h2 | wc -l");
    assert!(listing.contains("2\r\n"), "{listing:?}");
    let default = term.output_of("grep -c ^echo.after-home .sh_history");
    assert!(default.contains("1\r\n"), "{default:?}");
    term.send("i=0; while [ $i -lt 1500 ]; do echo \"echo hist$i\"; i=$((i+1)); done > big\r");
    term.sync();
    term.send("HISTFILE=$PWD/big\r");
    term.sync();
    // More than the 30 writes after which the line editor rewrites the file from memory.
    for n in 0..35 {
        term.send(&format!("echo more-{n}\r"));
    }
    term.sync();
    let first = term.output_of("head -1 big");
    assert!(first.contains("echo hist0\r\n"), "{first:?}");
    term.send("exit\r");
    assert!(term.wait_exit().success());
}
