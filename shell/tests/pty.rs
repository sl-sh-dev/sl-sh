//! The `shell` binary on a pseudo-terminal: what needs a terminal (job control, Ctrl-C and
//! Ctrl-Z, the terminal's settings and its foreground process group), which sh-spec can't
//! reach.  Each test starts `shell -i` (or a program around it) as the leader of a new session
//! whose controlling terminal is the pty, sends it keys and waits for text.

#![cfg(unix)]

use nix::libc;
use nix::pty::{OpenptyResult, openpty};
use std::io::{Read, Write};
use std::os::fd::{AsRawFd, OwnedFd};
use std::os::unix::process::CommandExt;
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

/// How long to wait for text before failing.
const WAIT: Duration = Duration::from_secs(10);

/// A program running on a pseudo-terminal, and everything it has written so far.
struct Term {
    master: std::fs::File,
    child: Child,
    out: String,
    /// How much of out expect has already matched (each expect looks after it).
    seen: usize,
    /// The number of the last sync.
    syncs: u32,
    _home: tempdir::Dir,
}

mod tempdir {
    /// A directory removed when dropped: the HOME of a test, so no real config is read.
    pub struct Dir(pub std::path::PathBuf);

    impl Dir {
        pub fn new(name: &str) -> Self {
            let dir = std::env::temp_dir().join(format!("shell-pty-{name}-{}", std::process::id()));
            let _ = std::fs::remove_dir_all(&dir);
            std::fs::create_dir_all(&dir).expect("temp dir");
            Self(dir)
        }
    }

    impl Drop for Dir {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }
}

/// The shell to test: PTY_TEST_SHELL (another build, to see a test fail without its fix), or
/// this crate's.
fn shell_path() -> String {
    std::env::var("PTY_TEST_SHELL").unwrap_or_else(|_| env!("CARGO_BIN_EXE_shell").to_owned())
}

impl Term {
    /// Start program with args on a new pty, in a new session (the pty is its controlling
    /// terminal), with HOME a fresh empty directory and a plain prompt, and the signals in
    /// ignore ignored (as a program that started it could leave them).
    fn start(name: &str, program: &str, args: &[&str], ignore: &'static [i32]) -> Self {
        let home = tempdir::Dir::new(name);
        let OpenptyResult { master, slave } = openpty(None, None).expect("openpty");
        // Not left open in the program (nor in another test's: tests run in parallel).
        for fd in [master.as_raw_fd(), slave.as_raw_fd()] {
            // SAFETY: fcntl only takes integers.
            unsafe { libc::fcntl(fd, libc::F_SETFD, libc::FD_CLOEXEC) };
        }
        let slave_fd = |fd: &OwnedFd| Stdio::from(fd.try_clone().expect("dup"));
        let mut command = Command::new(program);
        command
            .args(args)
            .env("HOME", &home.0)
            .env("PS1", "$ ")
            .env("TERM", "xterm")
            .env_remove("ENV")
            .current_dir(&home.0)
            .stdin(slave_fd(&slave))
            .stdout(slave_fd(&slave))
            .stderr(slave_fd(&slave));
        // SAFETY: setsid, ioctl and signal are async-signal-safe and only take integers.
        unsafe {
            command.pre_exec(move || {
                if libc::setsid() < 0 || libc::ioctl(0, libc::TIOCSCTTY as _, 0) < 0 {
                    return Err(std::io::Error::last_os_error());
                }
                for &sig in ignore {
                    libc::signal(sig, libc::SIG_IGN);
                }
                Ok(())
            });
        }
        let child = command.spawn().expect("start the program");
        drop(slave);
        let master = std::fs::File::from(master);
        // SAFETY: fcntl only takes integers.
        unsafe {
            let flags = libc::fcntl(master.as_raw_fd(), libc::F_GETFL);
            libc::fcntl(master.as_raw_fd(), libc::F_SETFL, flags | libc::O_NONBLOCK);
        }
        Self {
            master,
            child,
            out: String::new(),
            seen: 0,
            syncs: 0,
            _home: home,
        }
    }

    /// `shell -i` on a new pty, at its first prompt.
    fn shell(name: &str) -> Self {
        Self::shell_ignoring(name, &[])
    }

    /// `shell -i` started with the signals in ignore ignored, at its first prompt.
    fn shell_ignoring(name: &str, ignore: &'static [i32]) -> Self {
        let mut term = Self::start(name, &shell_path(), &["-i"], ignore);
        term.sync();
        term
    }

    /// Read what the program wrote, waiting up to wait for something.  Answers the line
    /// editor's cursor position queries (the cursor is said to be at the start of a line).
    fn read_some(&mut self, wait: Duration) {
        let mut fds = [libc::pollfd {
            fd: self.master.as_raw_fd(),
            events: libc::POLLIN,
            revents: 0,
        }];
        let ms = wait.as_millis().min(i32::MAX as u128) as i32;
        // SAFETY: fds is one valid pollfd.
        if unsafe { libc::poll(fds.as_mut_ptr(), 1, ms) } <= 0 {
            return;
        }
        let mut buf = [0u8; 4096];
        // (A bounded number of reads: a program that floods the terminal doesn't hold the test
        // here for good.)
        for _ in 0..256 {
            let Ok(n) = self.master.read(&mut buf) else {
                break;
            };
            if n == 0 {
                break;
            }
            let text = String::from_utf8_lossy(&buf[..n]);
            for _ in 0..text.matches("\x1b[6n").count() {
                let _ = self.master.write_all(b"\x1b[1;1R");
            }
            self.out.push_str(&text);
        }
    }

    /// Wait until the output (after what earlier expects matched) has text; fail the test
    /// with everything written so far if it doesn't come.
    fn expect(&mut self, text: &str) {
        let start = Instant::now();
        loop {
            if let Some(at) = self.out[self.seen..].find(text) {
                self.seen += at + text.len();
                return;
            }
            let left = WAIT.saturating_sub(start.elapsed());
            if left.is_zero() {
                panic!(
                    "waited for {text:?}; the terminal had (after {} bytes matched):\n{:?}",
                    self.seen,
                    &self.out[self.seen..]
                );
            }
            self.read_some(left.min(Duration::from_millis(100)));
        }
    }

    /// Wait a while, reading (and answering the line editor) meanwhile: a test must not
    /// just sleep, or the line editor waits for its answer and is still reading the line.
    fn pause(&mut self, wait: Duration) {
        let start = Instant::now();
        while start.elapsed() < wait {
            self.read_some(wait.saturating_sub(start.elapsed()));
        }
    }

    /// Type text (a line ends with \r, as the Enter key sends).
    fn send(&mut self, text: &str) {
        self.master
            .write_all(text.as_bytes())
            .expect("write to the pty");
    }

    /// Type a command line and wait for its output to have text.
    fn run(&mut self, line: &str, expect: &str) {
        self.send(&format!("{line}\r"));
        self.expect(expect);
    }

    /// Wait until the shell has run everything typed so far and is reading again: run an echo
    /// and wait for what it prints.  (The prompt can't be waited for: the line editor writes
    /// it again for each key.  The echo's own text, as typed, is not what it prints.)
    fn sync(&mut self) {
        self.syncs += 1;
        let n = self.syncs;
        self.run(&format!("echo sync-$(({n}*1))"), &format!("sync-{n}\r\n"));
    }

    /// Type a command line, sync, and return everything written in between.
    fn output_of(&mut self, line: &str) -> String {
        let from = self.seen;
        self.send(&format!("{line}\r"));
        self.sync();
        self.out[from..self.seen].to_owned()
    }

    /// Wait for the program to exit; its status.
    fn wait_exit(&mut self) -> std::process::ExitStatus {
        let start = Instant::now();
        loop {
            self.read_some(Duration::from_millis(50));
            if let Some(status) = self.child.try_wait().expect("wait") {
                return status;
            }
            assert!(
                start.elapsed() < WAIT,
                "the program didn't exit:\n{:?}",
                self.out
            );
        }
    }
}

impl Drop for Term {
    fn drop(&mut self) {
        // Everything in the program's session: the shell's jobs, and a shell started by the
        // program (the program is the session's leader: its pid is the session's id).
        let _ = Command::new("pkill")
            .args(["-9", "-s", &self.child.id().to_string()])
            .status();
        let _ = self.child.kill();
        // Read while waiting: on macOS a process exiting waits for the output it left on its
        // terminal to be read.
        let start = Instant::now();
        while start.elapsed() < WAIT {
            if let Ok(Some(_)) = self.child.try_wait() {
                return;
            }
            self.read_some(Duration::from_millis(20));
        }
    }
}

#[test]
fn prompt_and_command() {
    let mut term = Term::shell("prompt");
    term.run("echo hi-$((1+2))", "hi-3\r\n");
    term.send("exit\r");
    assert!(term.wait_exit().success());
}

/// M7: a shell started with SIGTTIN and SIGTTOU ignored (as some terminal programs leave them)
/// still runs its jobs with them at their defaults: a background job that reads the terminal
/// stops, instead of reading an error (EIO).
#[test]
fn background_read_stops_even_if_the_shell_started_ignoring_ttin() {
    let mut term = Term::shell_ignoring("m7", &[libc::SIGTTIN, libc::SIGTTOU]);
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
    let mut term = Term::shell("m8");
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
    let mut term = Term::shell("l23");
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
    let mut term = Term::shell("fd34");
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
    let mut term = Term::shell("l27");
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
    let mut term = Term::shell("histfile");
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
    let mut term = Term::shell("int-trap");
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
    let mut term = Term::shell("histsize");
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
