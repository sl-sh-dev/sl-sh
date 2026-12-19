//! Shell spec tests: run the cases in tests/sh-spec/*.test with `slosh -c` and check stdout and
//! exit status against what sh/bash produce.
//!
//! The expected output in the case files was checked against bash (`bash --posix`) and dash.
//! To check the expectations against another shell, set SH_SPEC_SHELL, for instance:
//!
//!     SH_SPEC_SHELL="/opt/homebrew/bin/bash --posix" cargo test -p slosh --test sh-spec
//!     SH_SPEC_SHELL=/bin/dash cargo test -p slosh --test sh-spec
//!
//! A case slosh does not pass yet carries `## slosh-fails: reason`.  It is still run: it must
//! fail (so the list stays accurate), and when it passes the test reports it so the line can be
//! removed.  With SH_SPEC_UPDATE=1 the runner edits the case files: it adds
//! `## slosh-fails: TODO` to new failures and removes the line from cases that pass now.
//!
//! Arguments that do not start with `-` filter the cases: a case runs if "file/case name"
//! contains one of them.
//!
//! SH_SPEC_MODE says how the script reaches the shell: `c` (the default, `sh -c script`),
//! `file` (`sh path`, the file outside the case's directory) or `stdin` (`sh` reading it from
//! a pipe).  They are three different readers.  A case that depends on how the script arrives
//! (it reads stdin, or prints $0) skips the others with `## skip-mode:`.
//!
//! Case file format:
//!
//! ```text
//! ## slosh-only            (before the first case: skip this file for other shells)
//! ## skip-mode: file       (before the first case: skip this file in these modes)
//! #### case name
//! script lines (passed to -c)
//! ## stdout:               (the lines after it, up to the next ## line, are the output;
//! expected output           trailing blank lines are dropped; no stdout: means no output)
//! ## stdout: one line      (expected output on one line)
//! ## status: 2             (expected exit status, default 0; or nonzero)
//! ## stderr: empty         (or nonempty; not checked by default)
//! ## our-stderr: text      (slosh and shell only: the first line of stderr, with the shell's
//!                           or the script's path written as sh)
//! ## skip: dash            (shells, by file name, that do not run this case; bash:file is
//!                           bash in SH_SPEC_MODE file only)
//! ## skip-mode: stdin      (SH_SPEC_MODEs that do not run this case)
//! ## requires: ps          (programs the case needs on PATH; it is skipped where any is
//!                           missing, as the nix build sandbox's PATH has none by default)
//! ## requires-standard: cat (programs command -p must find on the standard PATH, /bin and
//!                           /usr/bin; skipped where any is missing, as the nix build sandbox
//!                           has no /bin and no /usr/bin)
//! ## slosh-fails: reason   (slosh does not pass this yet)
//! # a comment              (between directives)
//! ```
//!
//! Each case runs in a new empty directory, which is also HOME, with stdin from /dev/null (but
//! see SH_SPEC_MODE), a time limit of 10 seconds, LC_ALL=C, and SH set to the shell being
//! tested.

use std::collections::BTreeMap;
use std::env;
use std::fs;
use std::io::Read;
use std::os::unix::fs::PermissionsExt;
use std::os::unix::process::CommandExt;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::mpsc;
use std::sync::{Arc, Mutex};
use std::thread;
use std::time::{Duration, Instant};

const TIMEOUT: Duration = Duration::from_secs(10);

#[derive(Clone, Debug, PartialEq, Eq)]
enum StderrCheck {
    Empty,
    NonEmpty,
}

#[derive(Clone, Debug)]
struct Case {
    file: PathBuf,
    /// Line number (from 0) of the `####` line.
    line: usize,
    name: String,
    script: String,
    stdout: String,
    /// The exit status, None for any nonzero status.
    status: Option<i32>,
    stderr: Option<StderrCheck>,
    /// The first line of stderr from slosh or shell (see our_stderr).
    our_stderr: Option<String>,
    skip: Vec<String>,
    skip_mode: Vec<String>,
    /// Programs the case needs on PATH: it is skipped where any is missing.
    requires: Vec<String>,
    /// Programs command -p must find on the standard PATH: skipped where any is missing.
    requires_standard: Vec<String>,
    slosh_fails: Option<String>,
    /// Line number (from 0) of the slosh-fails line.
    slosh_fails_line: Option<usize>,
}

struct CaseFile {
    path: PathBuf,
    slosh_only: bool,
    skip_mode: Vec<String>,
    cases: Vec<Case>,
}

fn trim_blank_tail(lines: &mut Vec<&str>) {
    while lines.last().is_some_and(|l| l.trim().is_empty()) {
        lines.pop();
    }
}

fn join_lines(lines: &[&str]) -> String {
    if lines.is_empty() {
        String::new()
    } else {
        let mut s = lines.join("\n");
        s.push('\n');
        s
    }
}

fn parse_file(path: &Path) -> Result<CaseFile, String> {
    let text = fs::read_to_string(path).map_err(|e| format!("{}: {e}", path.display()))?;
    let lines: Vec<&str> = text.lines().collect();
    let mut file = CaseFile {
        path: path.to_path_buf(),
        slosh_only: false,
        skip_mode: Vec::new(),
        cases: Vec::new(),
    };
    let err = |n: usize, msg: &str| format!("{}:{}: {msg}", path.display(), n + 1);
    let mut i = 0;
    // File directives before the first case.
    while i < lines.len() && !lines[i].starts_with("####") {
        if lines[i].trim() == "## slosh-only" {
            file.slosh_only = true;
        } else if let Some(modes) = lines[i].strip_prefix("## skip-mode:") {
            file.skip_mode = modes.split_whitespace().map(String::from).collect();
            if let Some(mode) = file.skip_mode.iter().find(|m| Mode::from(m).is_none()) {
                return Err(err(i, &format!("unknown mode {mode}")));
            }
        } else if lines[i].starts_with("## ") {
            return Err(err(i, "unknown file directive"));
        }
        i += 1;
    }
    while i < lines.len() {
        let name = lines[i].trim_start_matches('#').trim().to_string();
        let mut case = Case {
            file: path.to_path_buf(),
            line: i,
            name,
            script: String::new(),
            stdout: String::new(),
            status: Some(0),
            stderr: None,
            our_stderr: None,
            skip: Vec::new(),
            skip_mode: Vec::new(),
            requires: Vec::new(),
            requires_standard: Vec::new(),
            slosh_fails: None,
            slosh_fails_line: None,
        };
        i += 1;
        let mut script = Vec::new();
        while i < lines.len() && !lines[i].starts_with("##") {
            script.push(lines[i]);
            i += 1;
        }
        trim_blank_tail(&mut script);
        case.script = script.join("\n");
        while i < lines.len() && !lines[i].starts_with("####") {
            let line = lines[i];
            if !line.starts_with("## ") {
                // Blank lines and # comments between directives.
                if line.trim().is_empty() || (line.starts_with('#') && !line.starts_with("##")) {
                    i += 1;
                    continue;
                }
                return Err(err(i, "expected a ## directive"));
            }
            let (key, value) = line[3..].split_once(':').ok_or_else(|| err(i, "no ':'"))?;
            let value = value.trim();
            match key.trim() {
                "stdout" if value.is_empty() => {
                    i += 1;
                    let mut out = Vec::new();
                    while i < lines.len() && !lines[i].starts_with("##") {
                        out.push(lines[i]);
                        i += 1;
                    }
                    trim_blank_tail(&mut out);
                    case.stdout = join_lines(&out);
                    continue;
                }
                "stdout" => case.stdout = format!("{value}\n"),
                "status" if value == "nonzero" => case.status = None,
                "status" => case.status = Some(value.parse().map_err(|_| err(i, "bad status"))?),
                "stderr" => {
                    case.stderr = Some(match value {
                        "empty" => StderrCheck::Empty,
                        "nonempty" => StderrCheck::NonEmpty,
                        _ => return Err(err(i, "stderr: is empty or nonempty")),
                    })
                }
                "our-stderr" => case.our_stderr = Some(value.to_string()),
                "skip" => case.skip = value.split_whitespace().map(String::from).collect(),
                "requires" => case.requires = value.split_whitespace().map(String::from).collect(),
                "requires-standard" => {
                    case.requires_standard = value.split_whitespace().map(String::from).collect()
                }
                "skip-mode" => {
                    case.skip_mode = value.split_whitespace().map(String::from).collect();
                    if let Some(mode) = case.skip_mode.iter().find(|m| Mode::from(m).is_none()) {
                        return Err(err(i, &format!("unknown mode {mode}")));
                    }
                }
                "slosh-fails" => {
                    case.slosh_fails = Some(value.to_string());
                    case.slosh_fails_line = Some(i);
                }
                _ => return Err(err(i, "unknown directive")),
            }
            i += 1;
        }
        file.cases.push(case);
    }
    Ok(file)
}

struct Output {
    stdout: String,
    stderr: String,
    status: Option<i32>,
    timed_out: bool,
}

fn read_all(mut r: impl Read + Send + 'static) -> mpsc::Receiver<Vec<u8>> {
    let (tx, rx) = mpsc::channel();
    thread::spawn(move || {
        let mut buf = Vec::new();
        let _ = r.read_to_end(&mut buf);
        let _ = tx.send(buf);
    });
    rx
}

fn kill_group(pid: u32) {
    let _ = Command::new("kill")
        .args(["-KILL", &format!("-{pid}")])
        .stderr(Stdio::null())
        .status();
}

/// Whether a program is on PATH, as the case's shell finds it: a case that needs a tool the
/// environment doesn't have is skipped rather than run to fail.
fn have_tool(name: &str) -> bool {
    let path = env::var_os("PATH").unwrap_or_else(|| "/usr/bin:/bin".into());
    std::env::split_paths(&path).any(|dir| {
        fs::metadata(dir.join(name))
            .is_ok_and(|m| m.is_file() && m.permissions().mode() & 0o111 != 0)
    })
}

/// Whether `command -p` would find a program: on the standard PATH (confstr's _CS_PATH), whose
/// directories are /bin and /usr/bin on Linux and macOS.
fn have_standard_tool(name: &str) -> bool {
    ["/bin", "/usr/bin"].iter().any(|dir| {
        fs::metadata(format!("{dir}/{name}"))
            .is_ok_and(|m| m.is_file() && m.permissions().mode() & 0o111 != 0)
    })
}

/// How the script reaches the shell (SH_SPEC_MODE).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Mode {
    /// sh -c script
    C,
    /// sh path
    File,
    /// sh, the script on stdin (a pipe)
    Stdin,
}

impl Mode {
    fn from(name: &str) -> Option<Mode> {
        match name {
            "c" => Some(Mode::C),
            "file" => Some(Mode::File),
            "stdin" => Some(Mode::Stdin),
            _ => None,
        }
    }

    fn name(self) -> &'static str {
        match self {
            Mode::C => "c",
            Mode::File => "file",
            Mode::Stdin => "stdin",
        }
    }
}

/// The script's file (Mode::File), in a directory of its own so the case doesn't see it.
const SCRIPT_NAME: &str = "script.sh";

fn run_case(shell: &[String], case: &Case, mode: Mode) -> Output {
    let dir = tempfile::tempdir().expect("temp dir");
    let config = dir.path().join(".config").join("slosh");
    fs::create_dir_all(&config).expect("config dir");
    fs::write(config.join("init.slosh"), "").expect("init.slosh");
    let script_dir = tempfile::tempdir().expect("temp dir");
    let script_path = script_dir.path().join(SCRIPT_NAME);
    let mut cmd = Command::new(&shell[0]);
    cmd.args(&shell[1..]);
    match mode {
        Mode::C => {
            cmd.arg("-c").arg(&case.script);
        }
        Mode::File => {
            fs::write(&script_path, format!("{}\n", case.script)).expect("script file");
            cmd.arg(&script_path);
        }
        Mode::Stdin => {}
    }
    let stdin = if mode == Mode::Stdin {
        Stdio::piped()
    } else {
        Stdio::null()
    };
    cmd.current_dir(dir.path())
        .env_clear()
        .env(
            "PATH",
            env::var_os("PATH").unwrap_or_else(|| "/usr/bin:/bin".into()),
        )
        .env("HOME", dir.path())
        .env("PWD", dir.path())
        .env("LC_ALL", "C")
        .env("TERM", "dumb")
        .env("SH", shell.join(" "))
        .stdin(stdin)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .process_group(0);
    let mut child = match cmd.spawn() {
        Ok(child) => child,
        Err(e) => {
            return Output {
                stdout: String::new(),
                stderr: format!("spawn failed: {e}"),
                status: None,
                timed_out: false,
            };
        }
    };
    let pid = child.id();
    if let Some(mut input) = child.stdin.take() {
        // The shell may exit before it reads it all (exit, a syntax error).
        let script = format!("{}\n", case.script);
        thread::spawn(move || {
            use std::io::Write;
            let _ = input.write_all(script.as_bytes());
        });
    }
    let out_rx = read_all(child.stdout.take().expect("stdout"));
    let err_rx = read_all(child.stderr.take().expect("stderr"));
    let deadline = Instant::now() + TIMEOUT;
    let mut timed_out = false;
    let status = loop {
        match child.try_wait() {
            Ok(Some(status)) => {
                break status.code().or_else(|| {
                    use std::os::unix::process::ExitStatusExt;
                    status.signal().map(|s| 128 + s)
                });
            }
            Ok(None) if Instant::now() < deadline => thread::sleep(Duration::from_millis(5)),
            _ => {
                timed_out = true;
                kill_group(pid);
                let _ = child.wait();
                break None;
            }
        }
    };
    // Background processes can keep the output open after the shell exits.
    let left = deadline.saturating_duration_since(Instant::now()) + Duration::from_millis(100);
    let stdout = out_rx.recv_timeout(left).unwrap_or_else(|_| {
        timed_out = true;
        kill_group(pid);
        out_rx.recv().unwrap_or_default()
    });
    let stderr = err_rx
        .recv_timeout(Duration::from_secs(1))
        .unwrap_or_default();
    let mut stderr = String::from_utf8_lossy(&stderr).into_owned();
    if mode == Mode::File {
        stderr = stderr.replace(&*script_path.to_string_lossy(), "sh");
    }
    Output {
        stdout: String::from_utf8_lossy(&stdout).into_owned(),
        stderr,
        status,
        timed_out,
    }
}

/// The first line of stderr with the shell's path (or name) written as sh: messages start
/// with it (`/path/to/shell: line 1: ...`).
fn first_stderr_line(stderr: &str, shell: &str) -> String {
    let line = stderr.lines().next().unwrap_or_default();
    let name = Path::new(shell)
        .file_name()
        .map(|n| n.to_string_lossy().into_owned())
        .unwrap_or_default();
    for prefix in [shell, name.as_str()] {
        if let Some(rest) = line.strip_prefix(prefix)
            && rest.starts_with(':')
        {
            return format!("sh{rest}");
        }
    }
    line.to_string()
}

/// Why a case failed, or None if it passed.  ours: the shell is slosh or shell (whose
/// messages our-stderr gives).
fn check(case: &Case, out: &Output, shell: &str, ours: bool) -> Option<String> {
    let mut why = Vec::new();
    if out.timed_out {
        why.push(format!("timed out after {}s", TIMEOUT.as_secs()));
    }
    if out.stdout != case.stdout {
        why.push(format!(
            "stdout differs\n  expected: {:?}\n  actual:   {:?}",
            case.stdout, out.stdout
        ));
    }
    let status_ok = match (case.status, out.status) {
        (Some(want), Some(got)) => want == got,
        (None, Some(got)) => got != 0,
        (_, None) => false,
    };
    if !status_ok {
        why.push(format!(
            "status: expected {}, actual {}",
            case.status.map_or("nonzero".to_string(), |s| s.to_string()),
            out.status.map_or("none".to_string(), |s| s.to_string())
        ));
    }
    match case.stderr {
        Some(StderrCheck::Empty) if !out.stderr.is_empty() => why.push("stderr not empty".into()),
        Some(StderrCheck::NonEmpty) if out.stderr.is_empty() => why.push("stderr empty".into()),
        _ => {}
    }
    if let Some(want) = case.our_stderr.as_ref().filter(|_| ours) {
        let got = first_stderr_line(&out.stderr, shell);
        if &got != want {
            why.push(format!(
                "stderr's first line differs\n  expected: {want:?}\n  actual:   {got:?}"
            ));
        }
    }
    if why.is_empty() {
        None
    } else {
        if !out.stderr.is_empty() {
            why.push(format!("stderr: {:?}", out.stderr));
        }
        Some(why.join("\n"))
    }
}

fn case_files() -> Vec<PathBuf> {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join("sh-spec");
    let mut files: Vec<PathBuf> = fs::read_dir(&dir)
        .unwrap_or_else(|e| panic!("{}: {e}", dir.display()))
        .filter_map(|e| e.ok().map(|e| e.path()))
        .filter(|p| p.extension().is_some_and(|e| e == "test"))
        .collect();
    files.sort();
    files
}

fn short_name(path: &Path) -> String {
    path.file_stem()
        .unwrap_or_default()
        .to_string_lossy()
        .into_owned()
}

/// Edit the case files: add `## slosh-fails: TODO` to new failures (after the script), and
/// remove the slosh-fails line of cases that pass.
fn update_files(new_fails: &[Case], passing: &[Case]) {
    let mut edits: BTreeMap<PathBuf, (Vec<usize>, Vec<usize>)> = BTreeMap::new();
    for case in new_fails {
        let text = fs::read_to_string(&case.file).expect("read case file");
        // After the last non-blank script line (or the #### line if there is no script).
        let mut after = case.line;
        for (n, line) in text.lines().enumerate().skip(case.line + 1) {
            if line.starts_with("##") {
                break;
            }
            if !line.trim().is_empty() {
                after = n;
            }
        }
        edits.entry(case.file.clone()).or_default().0.push(after);
    }
    for case in passing {
        if let Some(line) = case.slosh_fails_line {
            edits.entry(case.file.clone()).or_default().1.push(line);
        }
    }
    for (path, (add_after, remove)) in edits {
        let text = fs::read_to_string(&path).expect("read case file");
        let mut out = String::new();
        for (n, line) in text.lines().enumerate() {
            if !remove.contains(&n) {
                out.push_str(line);
                out.push('\n');
            }
            if add_after.contains(&n) {
                out.push_str("## slosh-fails: TODO\n");
            }
        }
        fs::write(&path, out).expect("write case file");
    }
}

fn main() {
    let filters: Vec<String> = env::args()
        .skip(1)
        .filter(|a| !a.starts_with('-'))
        .collect();
    let reference = env::var("SH_SPEC_SHELL")
        .ok()
        .filter(|s| !s.trim().is_empty());
    let shell: Vec<String> = match &reference {
        Some(s) => s.split_whitespace().map(String::from).collect(),
        None => vec![env!("CARGO_BIN_EXE_slosh").to_string()],
    };
    let shell_name = Path::new(&shell[0])
        .file_name()
        .map(|n| n.to_string_lossy().into_owned())
        .unwrap_or_default();
    let is_slosh = reference.is_none();
    let ours = is_slosh || shell_name == "shell";
    let mode = match env::var("SH_SPEC_MODE") {
        Ok(name) if !name.is_empty() => Mode::from(&name).unwrap_or_else(|| {
            eprintln!("SH_SPEC_MODE is c, file or stdin, not {name}");
            std::process::exit(2);
        }),
        _ => Mode::C,
    };
    let update = is_slosh && env::var_os("SH_SPEC_UPDATE").is_some();

    let mut cases = Vec::new();
    for path in case_files() {
        let file = match parse_file(&path) {
            Ok(file) => file,
            Err(e) => {
                eprintln!("{e}");
                std::process::exit(2);
            }
        };
        if (file.slosh_only && !is_slosh) || file.skip_mode.iter().any(|m| m == mode.name()) {
            continue;
        }
        for case in file.cases {
            let full = format!("{}/{}", short_name(&file.path), case.name);
            if !filters.is_empty() && !filters.iter().any(|f| full.contains(f.as_str())) {
                continue;
            }
            let skip = |name: &String| {
                *name == shell_name || *name == format!("{shell_name}:{}", mode.name())
            };
            if case.skip.iter().any(skip) || case.skip_mode.iter().any(|m| m == mode.name()) {
                continue;
            }
            if case.requires.iter().any(|tool| !have_tool(tool)) {
                continue;
            }
            if case
                .requires_standard
                .iter()
                .any(|tool| !have_standard_tool(tool))
            {
                continue;
            }
            cases.push(case);
        }
    }

    let total = cases.len();
    let queue = Arc::new(Mutex::new(cases.into_iter().enumerate()));
    let results = Arc::new(Mutex::new(Vec::new()));
    let workers = thread::available_parallelism()
        .map_or(4, |n| n.get())
        .min(8);
    thread::scope(|s| {
        for _ in 0..workers {
            let queue = queue.clone();
            let results = results.clone();
            let shell = &shell;
            s.spawn(move || {
                loop {
                    let next = queue.lock().unwrap().next();
                    let Some((n, case)) = next else { break };
                    let out = run_case(shell, &case, mode);
                    let failure = check(&case, &out, &shell[0], ours);
                    results.lock().unwrap().push((n, case, failure));
                }
            });
        }
    });
    let mut results = Arc::try_unwrap(results).unwrap().into_inner().unwrap();
    results.sort_by_key(|(n, _, _)| *n);

    let mut passed = 0;
    let mut known = 0;
    let mut failures = Vec::new();
    let mut new_fails = Vec::new();
    let mut now_passing = Vec::new();
    for (_, case, failure) in &results {
        let expect_fail = is_slosh && case.slosh_fails.is_some();
        let place = format!(
            "{}:{} {}",
            case.file
                .strip_prefix(env!("CARGO_MANIFEST_DIR"))
                .unwrap_or(&case.file)
                .display(),
            case.line + 1,
            case.name
        );
        match (failure, expect_fail) {
            (None, false) => passed += 1,
            (Some(_), true) => known += 1,
            (Some(why), false) => {
                failures.push(format!(
                    "FAIL {place}\n{}\n  script: {:?}",
                    why, case.script
                ));
                new_fails.push(case.clone());
            }
            (None, true) => {
                failures.push(format!(
                    "PASS (marked slosh-fails: {}) {place}\n  remove the slosh-fails line",
                    case.slosh_fails.as_deref().unwrap_or("")
                ));
                now_passing.push(case.clone());
            }
        }
    }
    for f in &failures {
        println!("{f}\n");
    }
    println!(
        "sh-spec ({}, {}): {total} cases, {passed} passed, {known} known failures, {} unexpected",
        shell.join(" "),
        mode.name(),
        failures.len()
    );
    if update && !failures.is_empty() {
        update_files(&new_fails, &now_passing);
        println!("updated the case files (SH_SPEC_UPDATE)");
    } else if !failures.is_empty() {
        std::process::exit(1);
    }
}
