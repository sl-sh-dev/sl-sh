use crate::options::Opt;
use std::env;
use std::ffi::OsString;

/// How the shell was started (its command line).
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Config {
    /// The command text given with -c.
    pub command: Option<String>,
    /// The script file to run (the first operand, without -c or -s), as text (for `$0` and
    /// messages).
    pub script: Option<String>,
    /// The script operand as given, to open (its name need not be UTF-8).
    pub script_path: Option<std::path::PathBuf>,
    /// The operands after the command text or script.
    pub args: Vec<String>,
    /// A login shell: -l, --login, or a program name starting with '-' (as login and sshd start
    /// a shell).
    pub login: bool,
    /// -i: interactive, read the startup file even with -c.
    pub interactive: bool,
    /// -s: read commands from stdin (the operands are arguments).
    pub stdin: bool,
    /// --posix or --lisp: what a script, -c's text or stdin is (see script_mode).  Without
    /// it, -c and stdin decide for each command (shell or Lisp) and a script is Lisp unless
    /// its `#!` line or extension says POSIX.
    pub mode: Option<ScriptMode>,
    /// Shell options to turn on or off, in order (`-e`, `+x`, `-o pipefail`), as `set` would.
    pub options: Vec<(Opt, bool)>,
    /// `-o` (false: as set -o) or `+o` (true: as set +o) without a name: list the options.
    pub list_options: Option<bool>,
    /// Started as `sh` (the program name, also `-sh` for a login shell): POSIX first (see
    /// posix_first).
    pub named_sh: bool,
    /// slosh's own REPL: interactive whenever stdin is a terminal (see interactive_on_tty).
    pub repl_on_stdin: bool,
}

impl Config {
    /// Will the shell be interactive on a terminal: no -c text or script, stdin is a terminal,
    /// and so is stderr unless -i says interactive anyway (POSIX, bash; dash looks at stdin
    /// only, and so does slosh's own REPL, repl_on_stdin)?
    pub fn interactive_on_tty(&self) -> bool {
        use crate::platform::{Platform, STDERR_FILENO, STDIN_FILENO, Sys};
        self.command.is_none()
            && self.script.is_none()
            && Sys::is_tty(STDIN_FILENO)
            && (self.interactive || self.repl_on_stdin || Sys::is_tty(STDERR_FILENO))
    }

    /// POSIX-first mode: slosh started as `sh`, or with --posix and no script.  No init.slosh:
    /// a login shell reads /etc/profile and ~/.profile, an interactive one $ENV; the prompt is
    /// $PS1 and every line is a shell command (`(` is a subshell); -c and stdin are POSIX.  A
    /// script is POSIX unless its `#!` line or `.slosh` name says Lisp.
    pub fn posix_first(&self) -> bool {
        (self.named_sh && self.mode != Some(ScriptMode::Lisp))
            || (self.mode == Some(ScriptMode::Posix) && self.script.is_none())
    }
}

/// What a script is written in.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ScriptMode {
    /// POSIX shell commands, run as sh runs a script.
    Posix,
    /// slosh Lisp.
    Lisp,
}

/// Shells whose scripts run as POSIX scripts when a `#!` line names them.
const POSIX_SHELLS: &[&str] = &["sh", "bash", "dash", "ksh", "mksh", "ash", "yash", "posh"];

/// What a script file is: the --posix or --lisp flag if given; else what its `#!` line names
/// (a POSIX shell, directly or through env, is POSIX; slosh is Lisp unless the line gives
/// slosh --posix); else POSIX for a `.sh` file; else Lisp.  Started as sh (named_sh), the
/// last rule is the other way: Lisp for a `.slosh` file, else POSIX.
pub fn script_mode(
    path: &str,
    first_line: &str,
    flag: Option<ScriptMode>,
    named_sh: bool,
) -> ScriptMode {
    if let Some(mode) = flag {
        return mode;
    }
    if let Some(mode) = first_line.strip_prefix("#!").and_then(shebang_mode) {
        return mode;
    }
    if named_sh {
        if path.ends_with(".slosh") {
            ScriptMode::Lisp
        } else {
            ScriptMode::Posix
        }
    } else if path.ends_with(".sh") {
        ScriptMode::Posix
    } else {
        ScriptMode::Lisp
    }
}

/// The mode a `#!` line (after the `#!`) asks for, if it names a POSIX shell or slosh.
fn shebang_mode(line: &str) -> Option<ScriptMode> {
    let base = |word: &str| word.rsplit('/').next().unwrap_or(word).to_string();
    let mut words = line.split_whitespace();
    let mut program = base(words.next()?);
    if program == "env" {
        // env [-S] [-i] [NAME=value...] program [args]
        program = base(words.find(|word| !word.starts_with('-') && !word.contains('='))?);
    }
    if POSIX_SHELLS.contains(&program.as_str()) {
        return Some(ScriptMode::Posix);
    }
    if program == "slosh" {
        let posix = words.any(|word| word == "--posix");
        return Some(if posix {
            ScriptMode::Posix
        } else {
            ScriptMode::Lisp
        });
    }
    None
}

pub(crate) const VERSION_STRING: &str = env!("VERSION_STRING");

/// slosh's --help.
pub const SLOSH_HELP: &str = r#"slosh - Simple Lisp Shell

USAGE:
    slosh [-ils] [-abCefhmnpuvx] [-o option] [--posix|--lisp] [-c command [name [arg...]]]
          [script [arg...]]

OPTIONS:
    -c command     Run command (shell commands or Lisp) instead of entering the REPL.
                   The arguments after it are $0, $1 ... (as in sh).
    --posix        The script, command or stdin is POSIX shell commands (no Lisp).
                   Without a script, POSIX first (as when slosh is started as sh): no
                   init.slosh, a login shell reads /etc/profile and ~/.profile, an
                   interactive one $ENV, the prompt is $PS1 and every line is shell.
    --lisp         The script, command or stdin is Lisp.
    -i             Interactive (on a terminal or not): read the startup file
                   (init.slosh, or $ENV POSIX first) even with -c.
    -l, --login    Login shell (POSIX first, it reads /etc/profile and ~/.profile).
    -s             Read commands from stdin.
    -abCefhmnpuvx  Shell options, as set takes them (-e: exit when a command fails, -x:
    -o option      show commands as they run, -o pipefail ...); +e, +o option turn one off.
                   -o or +o alone lists them.  Started setuid or setgid, the shell takes
                   the real user and group ids, unless -p, and reads no startup files.
    --version      Print the version, platform and revision then exit.
    --help         Print help (this) and exit.

Options can be combined (-lc, -ilc) and may follow -c (-c -l command), as in sh.
Without -c, -s or a script, slosh starts the REPL on a terminal, or runs stdin.
A script is Lisp unless --posix is given, its #! line names a POSIX shell (sh, bash,
dash, ksh ...) or slosh --posix, or its name ends in .sh (started as sh: POSIX unless
its #! line names slosh or its name ends in .slosh)."#;

/// The `shell` binary's --help (sh with no Lisp).
pub const SHELL_HELP: &str = r#"shell - a POSIX shell (slosh's, with no Lisp)

USAGE:
    shell [-ils] [-abCefhmnpuvx] [-o option] [-c command [name [arg...]]] [script [arg...]]

OPTIONS:
    -c command     Run command.  The arguments after it are $0, $1 ... (as in sh).
    -i             Interactive (on a terminal or not): read the file $ENV names even with
                   -c, write $PS1 and $PS2 without a terminal.
    -l, --login    Login shell: read /etc/profile and ~/.profile first.
    -s             Read commands from stdin.
    -abCefhmnpuvx  Shell options, as set takes them (-e: exit when a command fails, -x:
    -o option      show commands as they run, -o pipefail ...); +e, +o option turn one off.
                   -o or +o alone lists them.  Started setuid or setgid, the shell takes
                   the real user and group ids, unless -p, and reads no startup files.
    --posix        Accepted (this shell is always POSIX).
    --version      Print the version, platform and revision then exit.
    --help         Print help (this) and exit.

Options can be combined (-lc, -ilc) and may follow -c (-c -l command), as in sh.
Without -c, -s or a script, it reads commands from stdin (with line editing, history
and job control on a terminal)."#;

/// Why the command line didn't give a config to run.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum ConfigExit {
    /// Help or the version was printed: exit 0.
    Done,
    /// A usage error (the message): exit 2.
    Usage(String),
}

/// Read the shell's command line, as sh does.  Prints help (help, for --help), the version, or a
/// usage error (and exits 2 for an error).  Returns None if the shell should exit with status 0.
pub fn get_config(help: &str) -> Option<Config> {
    crate::set_program(if help == SHELL_HELP { "shell" } else { "slosh" });
    match parse_args(env::args_os().collect(), help) {
        Ok(config) => Some(config),
        Err(ConfigExit::Done) => None,
        Err(ConfigExit::Usage(msg)) => {
            errln!("{}: {msg}", crate::shell_name());
            let arg0 = crate::shell_arg0();
            let name = std::path::Path::new(&arg0)
                .file_name()
                .map_or(crate::shell_name().into(), |name| name.to_string_lossy());
            errln!(
                "Usage: {name} [-ils] [-abCefhmnpuvx] [-o option] [-c command [arg...]] [script [arg...]]"
            );
            std::process::exit(2);
        }
    }
}

/// Parse a command line (args\[0\] is the program name).  Help (help) and the version are
/// printed here.
pub(crate) fn parse_args(args: Vec<OsString>, help: &str) -> Result<Config, ConfigExit> {
    let mut args = args.into_iter();
    let arg0 = args
        .next()
        .map(|arg0| arg0.to_string_lossy().into_owned())
        .unwrap_or_default();
    let name = arg0.rsplit('/').next().unwrap_or_default();
    let mut config = Config {
        login: arg0.starts_with('-'),
        named_sh: name.trim_start_matches('-') == "sh",
        ..Config::default()
    };
    let mut command_flag = false;
    let mut operands = Vec::new();
    let utf8 = |arg: OsString| {
        arg.into_string()
            .map_err(|arg| ConfigExit::Usage(format!("{}: not UTF-8", arg.to_string_lossy())))
    };
    // An operand that isn't UTF-8 (a Latin-1 file name from find or xargs) still runs, with
    // U+FFFD for its bad bytes (the shell's values are strings); an option must be UTF-8.
    let lossy = |arg: OsString| arg.to_string_lossy().into_owned();
    while let Some(arg) = args.next() {
        let raw = arg.clone();
        let arg = match arg.as_encoded_bytes().first() {
            Some(b'-' | b'+') => utf8(arg)?,
            _ => lossy(arg),
        };
        match arg.as_str() {
            "--" => break,
            "-" => break,
            "--login" => config.login = true,
            "--posix" => config.mode = Some(ScriptMode::Posix),
            "--lisp" => config.mode = Some(ScriptMode::Lisp),
            "--version" => {
                // slosh's name for slosh (the crates share the version and the build).
                match VERSION_STRING.strip_prefix("shell ") {
                    Some(rest) if help == SLOSH_HELP => outln!("slosh {rest}"),
                    _ => outln!("{VERSION_STRING}"),
                }
                return Err(ConfigExit::Done);
            }
            "--help" => {
                outln!("{help}");
                return Err(ConfigExit::Done);
            }
            _ if arg.starts_with("--") => {
                return Err(ConfigExit::Usage(format!("{arg}: invalid option")));
            }
            // Options: slosh's own (-c, -i, -l, -s) and the shell options set takes (-e, +e,
            // -o name, combined: -ec, -eo pipefail).  As in bash and dash, +c and +s are -c and
            // -s, +i and +l turn those off.
            _ if arg.len() > 1 && (arg.starts_with('-') || arg.starts_with('+')) => {
                let on = arg.starts_with('-');
                let sign = if on { '-' } else { '+' };
                for ch in arg[1..].chars() {
                    match ch {
                        'c' => command_flag = true,
                        'i' => config.interactive = on,
                        'l' => config.login = on,
                        's' => config.stdin = true,
                        'o' => {
                            // -o alone (the last argument) lists the options.
                            let Some(name) = args.next().map(utf8).transpose()? else {
                                config.list_options = Some(!on);
                                continue;
                            };
                            let opt = Opt::from_name(&name).ok_or_else(|| {
                                ConfigExit::Usage(format!("{name}: invalid option name"))
                            })?;
                            config.options.push((opt, on));
                        }
                        _ => match Opt::from_letter(ch) {
                            Some(opt) => config.options.push((opt, on)),
                            None => {
                                return Err(ConfigExit::Usage(format!(
                                    "{sign}{ch}: invalid option"
                                )));
                            }
                        },
                    }
                }
            }
            _ => {
                operands.push(raw);
                break;
            }
        }
    }
    operands.extend(args);
    let mut operands = operands.into_iter();
    if command_flag {
        config.command = Some(
            operands
                .next()
                .map(lossy)
                .ok_or_else(|| ConfigExit::Usage("-c: option requires an argument".into()))?,
        );
    } else if !config.stdin
        && let Some(script) = operands.next()
    {
        config.script = Some(lossy(script.clone()));
        config.script_path = Some(find_script(script));
    }
    config.args = operands.map(lossy).collect();
    Ok(config)
}

/// Where a script operand is: as given, or, for a name without a '/' that isn't in the current
/// directory, the first readable file of that name in PATH (as bash; dash doesn't look).
fn find_script(script: OsString) -> std::path::PathBuf {
    use std::os::unix::ffi::OsStrExt;
    let path = std::path::PathBuf::from(script);
    if path.as_os_str().as_bytes().contains(&b'/') || path.exists() {
        return path;
    }
    env::var_os("PATH")
        .iter()
        .flat_map(env::split_paths)
        .filter(|dir| !dir.as_os_str().is_empty())
        .map(|dir| dir.join(&path))
        .find(|candidate| candidate.is_file() && std::fs::File::open(candidate).is_ok())
        .unwrap_or(path)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(args: &[&str]) -> Result<Config, ConfigExit> {
        parse_args(args.iter().map(OsString::from).collect(), SLOSH_HELP)
    }

    fn command(args: &[&str]) -> (Option<String>, Vec<String>, bool, bool) {
        let config = parse(args).unwrap();
        (
            config.command,
            config.args,
            config.login,
            config.interactive,
        )
    }

    #[test]
    fn options() {
        let c = |s: &str| Some(s.to_string());
        assert_eq!(
            command(&["slosh", "-c", "ls"]),
            (c("ls"), vec![], false, false)
        );
        // Options after -c, combined options, and login from argv[0] (as sshd starts a shell).
        assert_eq!(
            command(&["slosh", "-c", "-l", "ls"]),
            (c("ls"), vec![], true, false)
        );
        assert_eq!(
            command(&["slosh", "-lc", "ls"]),
            (c("ls"), vec![], true, false)
        );
        assert_eq!(
            command(&["slosh", "-ilc", "ls"]),
            (c("ls"), vec![], true, true)
        );
        assert_eq!(
            command(&["slosh", "-i", "-l", "-c", "ls"]),
            (c("ls"), vec![], true, true)
        );
        assert_eq!(
            command(&["-slosh", "-c", "ls"]),
            (c("ls"), vec![], true, false)
        );
        assert_eq!(
            command(&["slosh", "--login", "-c", "ls"]),
            (c("ls"), vec![], true, false)
        );
        // Operands after the command text, even ones that look like options.
        assert_eq!(
            command(&["slosh", "-c", "ls", "name", "-l"]),
            (
                c("ls"),
                vec!["name".to_string(), "-l".to_string()],
                false,
                false
            )
        );
        assert_eq!(command(&["slosh", "-c", "--", "-x"]).0, c("-x"));
    }

    #[test]
    fn scripts_and_stdin() {
        let config = parse(&["slosh", "script.slosh", "a", "-c"]).unwrap();
        assert_eq!(config.script.as_deref(), Some("script.slosh"));
        assert_eq!(config.args, ["a", "-c"]);
        let config = parse(&["slosh", "-s", "a", "b"]).unwrap();
        assert!(config.stdin && config.script.is_none());
        assert_eq!(config.args, ["a", "b"]);
        assert_eq!(parse(&["slosh"]).unwrap(), Config::default());
        assert_eq!(parse(&["slosh", "-"]).unwrap(), Config::default());
    }

    #[test]
    fn shell_options() {
        let config = parse(&["slosh", "-eu", "+x", "-o", "pipefail", "-c", "ls"]).unwrap();
        assert_eq!(
            config.options,
            [
                (Opt::Errexit, true),
                (Opt::Nounset, true),
                (Opt::Xtrace, false),
                (Opt::Pipefail, true)
            ]
        );
        assert_eq!(config.command.as_deref(), Some("ls"));
        let config = parse(&["slosh", "-ec", "ls", "name"]).unwrap();
        assert_eq!(config.options, [(Opt::Errexit, true)]);
        assert_eq!(config.args, ["name"]);
        // -v and -h are set's -v and -h; --version and --help print.
        assert_eq!(parse(&["slosh", "--version"]), Err(ConfigExit::Done));
        assert_eq!(parse(&["slosh", "-xv", "s"]).unwrap().options.len(), 2);
        let config = parse(&["slosh", "-x", "-v", "--", "s"]).unwrap();
        assert_eq!(config.options, [(Opt::Xtrace, true), (Opt::Verbose, true)]);
        assert_eq!(config.script.as_deref(), Some("s"));
        assert_eq!(
            parse(&["slosh", "-v", "-", "s"]).unwrap().script.as_deref(),
            Some("s")
        );
        assert_eq!(
            parse(&["slosh", "-h"]).unwrap().options,
            [(Opt::Hashall, true)]
        );
        assert_eq!(parse(&["slosh", "-o"]).unwrap().list_options, Some(false));
        assert_eq!(parse(&["slosh", "+o"]).unwrap().list_options, Some(true));
        assert!(parse(&["slosh", "-o", "nosuch"]).is_err());
        // +c is -c (bash, dash); +i turns -i off.
        assert_eq!(
            parse(&["slosh", "+c", "ls"]).unwrap().command.as_deref(),
            Some("ls")
        );
        let config = parse(&["slosh", "-i", "+i", "+m", "-c", "ls"]).unwrap();
        assert!(!config.interactive);
        assert_eq!(config.options, [(Opt::Monitor, false)]);
        assert!(parse(&["slosh", "-q"]).is_err());
    }

    #[test]
    fn posix_first() {
        assert!(parse(&["sh"]).unwrap().posix_first());
        assert!(parse(&["/bin/sh", "-c", "ls"]).unwrap().posix_first());
        let login = parse(&["-sh"]).unwrap();
        assert!(login.posix_first() && login.login);
        assert!(parse(&["slosh", "--posix"]).unwrap().posix_first());
        assert!(
            parse(&["slosh", "--posix", "-c", "ls"])
                .unwrap()
                .posix_first()
        );
        assert!(!parse(&["slosh", "--posix", "s"]).unwrap().posix_first());
        assert!(!parse(&["slosh", "-c", "ls"]).unwrap().posix_first());
        assert!(!parse(&["-slosh"]).unwrap().posix_first());
        assert!(!parse(&["shell"]).unwrap().posix_first());
        assert!(
            !parse(&["sh", "--lisp", "-c", "(prn 1)"])
                .unwrap()
                .posix_first()
        );
        let sh = |path, line| script_mode(path, line, None, true);
        assert_eq!(sh("s", ""), ScriptMode::Posix);
        assert_eq!(sh("s.slosh", ""), ScriptMode::Lisp);
        assert_eq!(sh("s", "#!/usr/bin/env slosh"), ScriptMode::Lisp);
        assert_eq!(sh("s.slosh", "#!/bin/sh"), ScriptMode::Posix);
    }

    #[test]
    fn modes() {
        assert_eq!(
            parse(&["slosh", "--posix", "x"]).unwrap().mode,
            Some(ScriptMode::Posix)
        );
        assert_eq!(
            parse(&["slosh", "--lisp", "-c", "x"]).unwrap().mode,
            Some(ScriptMode::Lisp)
        );
        let posix = Some(ScriptMode::Posix);
        let mode = |path, line| script_mode(path, line, None, false);
        assert_eq!(mode("s", "#!/bin/sh"), ScriptMode::Posix);
        assert_eq!(mode("s", "#! /bin/bash -e"), ScriptMode::Posix);
        assert_eq!(mode("s", "#!/usr/bin/env bash"), ScriptMode::Posix);
        assert_eq!(mode("s", "#!/usr/bin/env -S dash -e"), ScriptMode::Posix);
        assert_eq!(mode("s", "#!/usr/bin/env A=1 ksh"), ScriptMode::Posix);
        assert_eq!(mode("s", "#!/usr/local/bin/slosh"), ScriptMode::Lisp);
        assert_eq!(mode("s.sh", "#!/usr/local/bin/slosh"), ScriptMode::Lisp);
        assert_eq!(
            mode("s", "#!/usr/bin/env -S slosh --posix"),
            ScriptMode::Posix
        );
        assert_eq!(mode("s.sh", ""), ScriptMode::Posix);
        assert_eq!(mode("s.sh", "#!/usr/bin/python3"), ScriptMode::Posix);
        assert_eq!(mode("s", "echo hi"), ScriptMode::Lisp);
        assert_eq!(mode("s.slosh", "(prn 1)"), ScriptMode::Lisp);
        assert_eq!(mode("s", "#!/usr/bin/zsh"), ScriptMode::Lisp);
        assert_eq!(script_mode("s.slosh", "", posix, false), ScriptMode::Posix);
        assert_eq!(
            script_mode("s.sh", "#!/bin/sh", Some(ScriptMode::Lisp), true),
            ScriptMode::Lisp
        );
    }

    #[test]
    fn errors() {
        assert!(matches!(parse(&["slosh", "-c"]), Err(ConfigExit::Usage(_))));
        assert!(matches!(parse(&["slosh", "-y"]), Err(ConfigExit::Usage(_))));
        assert!(matches!(
            parse(&["slosh", "--nope"]),
            Err(ConfigExit::Usage(_))
        ));
    }
}
