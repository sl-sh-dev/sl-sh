//! A program on a pseudo-terminal, for tests that need one (used by slosh's tests too).

// Each test program uses only part of this.
#![allow(dead_code)]

use nix::libc;
use nix::pty::{OpenptyResult, openpty};
use std::io::{Read, Write};
use std::os::fd::{AsRawFd, OwnedFd};
use std::os::unix::process::CommandExt;
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

/// How long to wait for text before failing.
pub const WAIT: Duration = Duration::from_secs(10);

/// A program running on a pseudo-terminal, and everything it has written so far.
pub struct Term {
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

impl Term {
    /// Start program with args on a new pty, in a new session (the pty is its controlling
    /// terminal), with HOME a fresh empty directory and a plain prompt, and the signals in
    /// ignore ignored (as a program that started it could leave them).
    pub fn start(name: &str, program: &str, args: &[&str], ignore: &'static [i32]) -> Self {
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

    /// Read what the program wrote, waiting up to wait for something.  Answers the line
    /// editor's cursor position queries (the cursor is said to be at the start of a line).
    pub fn read_some(&mut self, wait: Duration) {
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
    pub fn expect(&mut self, text: &str) {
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
    pub fn pause(&mut self, wait: Duration) {
        let start = Instant::now();
        while start.elapsed() < wait {
            self.read_some(wait.saturating_sub(start.elapsed()));
        }
    }

    /// Type text (a line ends with \r, as the Enter key sends).
    pub fn send(&mut self, text: &str) {
        self.master
            .write_all(text.as_bytes())
            .expect("write to the pty");
    }

    /// Type a command line and wait for its output to have text.
    pub fn run(&mut self, line: &str, expect: &str) {
        self.send(&format!("{line}\r"));
        self.expect(expect);
    }

    /// Wait until the shell has run everything typed so far and is reading again: run an echo
    /// and wait for what it prints.  (The prompt can't be waited for: the line editor writes
    /// it again for each key.  The echo's own text, as typed, is not what it prints.)
    pub fn sync(&mut self) {
        self.syncs += 1;
        let n = self.syncs;
        self.run(&format!("echo sync-$(({n}*1))"), &format!("sync-{n}\r\n"));
    }

    /// Type a command line, sync, and return everything written in between.
    pub fn output_of(&mut self, line: &str) -> String {
        let from = self.seen;
        self.send(&format!("{line}\r"));
        self.sync();
        self.out[from..self.seen].to_owned()
    }

    /// Wait for the program to exit; its status.
    pub fn wait_exit(&mut self) -> std::process::ExitStatus {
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
