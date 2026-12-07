use std::env;
use std::ffi::OsString;

/// How the shell was started (its command line).
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Config {
    /// The command text given with -c.
    pub command: Option<String>,
    /// The script file to run (the first operand, without -c or -s).
    pub script: Option<String>,
    /// The operands after the command text or script.
    pub args: Vec<String>,
    /// A login shell: -l, --login, or a program name starting with '-' (as login and sshd start
    /// a shell).
    pub login: bool,
    /// -i: interactive, read the startup file even with -c.
    pub interactive: bool,
    /// -s: read commands from stdin (the operands are arguments).
    pub stdin: bool,
}

pub const VERSION_STRING: &str = env!("VERSION_STRING");

const HELP: &str = r#"slosh - Simple Lisp Shell

USAGE:
    slosh [-ils] [-c command [arg...]] [script [arg...]]

OPTIONS:
    -c command     Run command (shell commands or Lisp) instead of entering the REPL.
    -i             Interactive: read the startup file (init.slosh) even with -c.
    -l, --login    Login shell (slosh has no separate login startup file).
    -s             Read commands from stdin.
    -v, --version  Print the version, platform and revision then exit.
    -h, --help     Print help (this) and exit.

Options can be combined (-lc, -ilc) and may follow -c (-c -l command), as in sh.
Without -c, -s or a script, slosh starts the REPL on a terminal, or runs stdin."#;

/// Why the command line didn't give a config to run.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ConfigExit {
    /// Help or the version was printed: exit 0.
    Done,
    /// A usage error (the message): exit 2.
    Usage(String),
}

/// Read the shell's command line, as sh does.  Prints help, the version, or a usage error (and
/// exits 2 for an error).  Returns None if the shell should exit with status 0.
pub fn get_config() -> Option<Config> {
    match parse_args(env::args_os().collect()) {
        Ok(config) => Some(config),
        Err(ConfigExit::Done) => None,
        Err(ConfigExit::Usage(msg)) => {
            eprintln!("{}: {msg}", crate::shell_name());
            eprintln!("Usage: slosh [-ils] [-c command [arg...]] [script [arg...]]");
            std::process::exit(2);
        }
    }
}

/// Parse a command line (args\[0\] is the program name).  Help and the version are printed here.
pub fn parse_args(args: Vec<OsString>) -> Result<Config, ConfigExit> {
    let mut args = args.into_iter();
    let mut config = Config {
        login: args
            .next()
            .is_some_and(|arg0| arg0.to_string_lossy().starts_with('-')),
        ..Config::default()
    };
    let mut command_flag = false;
    let mut operands = Vec::new();
    for arg in args.by_ref() {
        let arg = arg
            .into_string()
            .map_err(|arg| ConfigExit::Usage(format!("{}: not UTF-8", arg.to_string_lossy())))?;
        match arg.as_str() {
            "--" => break,
            "-" => break,
            "--login" => config.login = true,
            "-v" | "--version" => {
                println!("{VERSION_STRING}");
                return Err(ConfigExit::Done);
            }
            "-h" | "--help" => {
                println!("{HELP}");
                return Err(ConfigExit::Done);
            }
            _ if arg.starts_with("--") => {
                return Err(ConfigExit::Usage(format!("{arg}: invalid option")));
            }
            _ if arg.starts_with('-') => {
                for ch in arg[1..].chars() {
                    match ch {
                        'c' => command_flag = true,
                        'i' => config.interactive = true,
                        'l' => config.login = true,
                        's' => config.stdin = true,
                        _ => return Err(ConfigExit::Usage(format!("-{ch}: invalid option"))),
                    }
                }
            }
            _ => {
                operands.push(arg);
                break;
            }
        }
    }
    for arg in args {
        let arg = arg
            .into_string()
            .map_err(|arg| ConfigExit::Usage(format!("{}: not UTF-8", arg.to_string_lossy())))?;
        operands.push(arg);
    }
    let mut operands = operands.into_iter();
    if command_flag {
        config.command = Some(
            operands
                .next()
                .ok_or_else(|| ConfigExit::Usage("-c: option requires an argument".into()))?,
        );
    } else if !config.stdin {
        config.script = operands.next();
    }
    config.args = operands.collect();
    Ok(config)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(args: &[&str]) -> Result<Config, ConfigExit> {
        parse_args(args.iter().map(OsString::from).collect())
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
    fn errors() {
        assert!(matches!(parse(&["slosh", "-c"]), Err(ConfigExit::Usage(_))));
        assert!(matches!(parse(&["slosh", "-x"]), Err(ConfigExit::Usage(_))));
        assert!(matches!(
            parse(&["slosh", "--nope"]),
            Err(ConfigExit::Usage(_))
        ));
    }
}
