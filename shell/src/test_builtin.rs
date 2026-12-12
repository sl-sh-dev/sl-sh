//! `test` and `[` as a built-in: POSIX test (with its rules for one to four arguments), plus
//! bash's extras (`==`, `<`, `>`, `-nt`, `-ot`, `-ef`, `-v`, `-a`/`-o` with `(` `)` for longer
//! expressions).

use nix::libc;
use std::ffi::{CString, OsStr, OsString};
use std::fs::{self, Metadata};
use std::os::unix::ffi::OsStrExt;
use std::os::unix::fs::{FileTypeExt, MetadataExt};

use crate::options::{Opt, Options};

/// Run test (name "test") or `[` (name "[", whose last argument must be `]`): status 0 if the
/// expression is true, 1 if false, 2 (after an error message) if it is malformed.
/// options: the shell's, for `-o name`.
pub(crate) fn test(name: &str, args: &[OsString], options: Options) -> i32 {
    let mut args: Vec<&OsStr> = args.iter().map(OsString::as_os_str).collect();
    if name == "[" {
        if args.last().map(|arg| arg.as_bytes()) != Some(b"]") {
            errln!("{}: [: missing `]'", crate::msg_prefix());
            return 2;
        }
        args.pop();
    }
    match eval(&args, options) {
        Ok(true) => 0,
        Ok(false) => 1,
        Err(err) => {
            errln!("{}: {name}: {err}", crate::msg_prefix());
            2
        }
    }
}

type Result<T> = std::result::Result<T, String>;

fn is(arg: &OsStr, text: &str) -> bool {
    arg.as_bytes() == text.as_bytes()
}

const UNARY: &[&str] = &[
    "-a", "-b", "-c", "-d", "-e", "-f", "-g", "-G", "-h", "-k", "-L", "-n", "-N", "-O", "-p", "-r",
    "-s", "-S", "-t", "-u", "-v", "-w", "-x", "-z",
];

const BINARY: &[&str] = &[
    "=", "==", "!=", "<", ">", "-eq", "-ne", "-lt", "-le", "-gt", "-ge", "-nt", "-ot", "-ef",
];

fn unary_op(arg: &OsStr) -> bool {
    UNARY.iter().any(|op| is(arg, op))
}

fn binary_op(arg: &OsStr) -> bool {
    BINARY.iter().any(|op| is(arg, op))
}

/// POSIX's rules by argument count, then (five or more) the general grammar.
fn eval(args: &[&OsStr], options: Options) -> Result<bool> {
    match args {
        [] => Ok(false),
        [arg] => Ok(!arg.is_empty()),
        [bang, arg] if is(bang, "!") => Ok(arg.is_empty()),
        [op, arg] if unary_op(op) => unary(op, arg),
        // bash: is the option (set -o's name) on?  False for one there isn't (L20).
        [op, name] if is(op, "-o") => {
            Ok(Opt::from_name(&name.to_string_lossy()).is_some_and(|opt| options.get(opt)))
        }
        [op, _] => Err(format!("{}: unary operator expected", op.to_string_lossy())),
        [a, op, b] if binary_op(op) => binary(a, op, b),
        [a, op, b] if is(op, "-a") => Ok(!a.is_empty() && !b.is_empty()),
        [a, op, b] if is(op, "-o") => Ok(!a.is_empty() || !b.is_empty()),
        // Three and four arguments: a leading ! negates the rest (POSIX); five or more go to
        // the parser, where ! binds only to the next term.
        [bang, a, b] if is(bang, "!") => eval(&[a, b], options).map(|value| !value),
        [open, arg, close] if is(open, "(") && is(close, ")") => Ok(!arg.is_empty()),
        [_, op, _] => Err(format!(
            "{}: binary operator expected",
            op.to_string_lossy()
        )),
        [bang, a, b, c] if is(bang, "!") => eval(&[a, b, c], options).map(|value| !value),
        [open, a, b, close] if is(open, "(") && is(close, ")") => eval(&[a, b], options),
        _ => {
            let mut parser = Parser { args, pos: 0 };
            let value = parser.or()?;
            if parser.pos < args.len() {
                return Err("too many arguments".into());
            }
            Ok(value)
        }
    }
}

/// expr: or; or: and (-o and)*; and: not (-a not)*; not: ! not | primary;
/// primary: ( expr ) | a binop b | unop a | a.
struct Parser<'a> {
    args: &'a [&'a OsStr],
    pos: usize,
}

impl Parser<'_> {
    fn peek_is(&self, text: &str) -> bool {
        self.args.get(self.pos).is_some_and(|arg| is(arg, text))
    }

    fn or(&mut self) -> Result<bool> {
        let mut value = self.and()?;
        while self.peek_is("-o") {
            self.pos += 1;
            let right = self.and()?;
            value = value || right;
        }
        Ok(value)
    }

    fn and(&mut self) -> Result<bool> {
        let mut value = self.not()?;
        while self.peek_is("-a") {
            self.pos += 1;
            let right = self.not()?;
            value = value && right;
        }
        Ok(value)
    }

    fn not(&mut self) -> Result<bool> {
        // Counted, not recursed into: there can be any number of them.
        let mut negate = false;
        loop {
            // `! = x` compares the string "!".
            let binary_next = self.args.get(self.pos + 1).is_some_and(|op| binary_op(op))
                && self.pos + 2 < self.args.len();
            if !self.peek_is("!") || binary_next {
                break;
            }
            self.pos += 1;
            negate = !negate;
        }
        self.primary().map(|value| value != negate)
    }

    fn primary(&mut self) -> Result<bool> {
        let args = self.args;
        let Some(arg) = args.get(self.pos) else {
            return Err("argument expected".into());
        };
        if self.pos + 2 < args.len() && binary_op(args[self.pos + 1]) {
            self.pos += 3;
            return binary(arg, args[self.pos - 2], args[self.pos - 1]);
        }
        if is(arg, "(") {
            if crate::stack::low() {
                return Err(crate::stack::TOO_DEEP.into());
            }
            self.pos += 1;
            let value = self.or()?;
            if !self.peek_is(")") {
                return Err("`)' expected".into());
            }
            self.pos += 1;
            return Ok(value);
        }
        if unary_op(arg) && self.pos + 1 < args.len() {
            self.pos += 2;
            return unary(arg, args[self.pos - 1]);
        }
        self.pos += 1;
        Ok(!arg.is_empty())
    }
}

// The mode bits are u16 on macOS, u32 elsewhere.
#[allow(clippy::unnecessary_cast)]
fn unary(op: &OsStr, arg: &OsStr) -> Result<bool> {
    let meta = || fs::metadata(arg).ok();
    let mode = |mask: u32| meta().is_some_and(|meta| meta.mode() & mask != 0);
    let file_type = |test: fn(&Metadata) -> bool| meta().is_some_and(|meta| test(&meta));
    Ok(match op.as_bytes() {
        b"-n" => !arg.is_empty(),
        b"-z" => arg.is_empty(),
        b"-a" | b"-e" => meta().is_some(),
        b"-f" => file_type(|meta| meta.is_file()),
        b"-d" => file_type(|meta| meta.is_dir()),
        b"-b" => file_type(|meta| meta.file_type().is_block_device()),
        b"-c" => file_type(|meta| meta.file_type().is_char_device()),
        b"-p" => file_type(|meta| meta.file_type().is_fifo()),
        b"-S" => file_type(|meta| meta.file_type().is_socket()),
        b"-h" | b"-L" => fs::symlink_metadata(arg).is_ok_and(|meta| meta.is_symlink()),
        b"-s" => meta().is_some_and(|meta| meta.len() > 0),
        b"-u" => mode(libc::S_ISUID as u32),
        b"-g" => mode(libc::S_ISGID as u32),
        b"-k" => mode(libc::S_ISVTX as u32),
        b"-r" => access(arg, libc::R_OK),
        b"-w" => access(arg, libc::W_OK),
        b"-x" => access(arg, libc::X_OK),
        // SAFETY: geteuid and getegid take nothing, can't fail and change no memory.
        b"-O" => meta().is_some_and(|meta| meta.uid() == unsafe { libc::geteuid() }),
        b"-G" => meta().is_some_and(|meta| meta.gid() == unsafe { libc::getegid() }),
        b"-N" => meta().is_some_and(|meta| modified(&meta) > (meta.atime(), meta.atime_nsec())),
        b"-t" => {
            let fd = integer(arg)?;
            // SAFETY: isatty only takes an integer fd and changes no memory; a bad fd just gives 0.
            i32::try_from(fd).is_ok_and(|fd| unsafe { libc::isatty(fd) } == 1)
        }
        b"-v" => crate::vars::is_set(arg),
        _ => unreachable!("not a unary operator"),
    })
}

fn binary(a: &OsStr, op: &OsStr, b: &OsStr) -> Result<bool> {
    let numbers = || Ok::<_, String>((integer(a)?, integer(b)?));
    let times = |path| fs::metadata(path).ok().map(|meta| modified(&meta));
    Ok(match op.as_bytes() {
        b"=" | b"==" => a == b,
        b"!=" => a != b,
        b"<" => a.as_bytes() < b.as_bytes(),
        b">" => a.as_bytes() > b.as_bytes(),
        b"-eq" => numbers().map(|(a, b)| a == b)?,
        b"-ne" => numbers().map(|(a, b)| a != b)?,
        b"-lt" => numbers().map(|(a, b)| a < b)?,
        b"-le" => numbers().map(|(a, b)| a <= b)?,
        b"-gt" => numbers().map(|(a, b)| a > b)?,
        b"-ge" => numbers().map(|(a, b)| a >= b)?,
        // As bash: a file is newer than one that doesn't exist.
        b"-nt" => match (times(a), times(b)) {
            (Some(a), Some(b)) => a > b,
            (a, b) => a.is_some() && b.is_none(),
        },
        b"-ot" => match (times(a), times(b)) {
            (Some(a), Some(b)) => a < b,
            (a, b) => a.is_none() && b.is_some(),
        },
        b"-ef" => match (fs::metadata(a), fs::metadata(b)) {
            (Ok(a), Ok(b)) => a.dev() == b.dev() && a.ino() == b.ino(),
            _ => false,
        },
        _ => unreachable!("not a binary operator"),
    })
}

fn modified(meta: &Metadata) -> (i64, i64) {
    (meta.mtime(), meta.mtime_nsec())
}

/// An integer operand: optional blanks and sign around decimal digits.
fn integer(arg: &OsStr) -> Result<i64> {
    let text = arg.to_string_lossy();
    let trimmed = text.trim_matches([' ', '\t', '\n']);
    let digits = trimmed.strip_prefix(['+', '-']).unwrap_or(trimmed);
    if !digits.is_empty()
        && digits.bytes().all(|byte| byte.is_ascii_digit())
        && let Ok(n) = trimmed.strip_prefix('+').unwrap_or(trimmed).parse::<i64>()
    {
        return Ok(n);
    }
    Err(format!("{text}: integer expected"))
}

/// Can this process (its effective ids) read, write or run path?
fn access(path: &OsStr, mode: libc::c_int) -> bool {
    let Ok(path) = CString::new(path.as_bytes()) else {
        return false;
    };
    // SAFETY: path is a NUL-terminated CString, alive across the call; faccessat only reads
    // it.
    unsafe { libc::faccessat(libc::AT_FDCWD, path.as_ptr(), mode, libc::AT_EACCESS) == 0 }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn run(args: &[&str]) -> i32 {
        let args: Vec<OsString> = args.iter().map(OsString::from).collect();
        test("test", &args, Options::default())
    }

    #[test]
    fn by_count() {
        assert_eq!(run(&[]), 1);
        assert_eq!(run(&["x"]), 0);
        assert_eq!(run(&[""]), 1);
        assert_eq!(run(&["-n"]), 0);
        assert_eq!(run(&["!", ""]), 0);
        assert_eq!(run(&["-z", ""]), 0);
        assert_eq!(run(&["-q", "x"]), 2);
        assert_eq!(run(&["a", "=", "a"]), 0);
        assert_eq!(run(&["!", "=", "!"]), 0);
        assert_eq!(run(&["(", "x", ")"]), 0);
        assert_eq!(run(&["!", "-z", "x"]), 0);
        assert_eq!(run(&["a", "-a", ""]), 1);
        assert_eq!(run(&["a", "-o", ""]), 0);
        assert_eq!(run(&["a", "b", "c"]), 2);
        assert_eq!(run(&["!", "a", "=", "b"]), 0);
        assert_eq!(run(&["(", "-n", "x", ")"]), 0);
    }

    #[test]
    fn general() {
        assert_eq!(run(&["a", "=", "a", "-a", "b", "=", "b"]), 0);
        assert_eq!(run(&["a", "=", "b", "-o", "b", "=", "b"]), 0);
        assert_eq!(run(&["a", "=", "b", "-o", "b", "=", "c"]), 1);
        // -a binds tighter than -o.
        assert_eq!(run(&["x", "-o", "x", "-a", ""]), 0);
        assert_eq!(run(&["(", "x", "-o", "x", ")", "-a", ""]), 1);
        assert_eq!(run(&["!", "(", "a", "=", "b", ")", "-a", "x"]), 0);
        assert_eq!(run(&["a", "b", "c", "d", "e"]), 2);
        assert_eq!(run(&["(", "a", "=", "a", "-a", "b"]), 2);
        // ! binds to the next term only.
        assert_eq!(run(&["!", "-f", "/", "-o", "-d", "/"]), 0);
        assert_eq!(run(&["!", "-e", "/no/such", "-a", "-e", "/no/such2"]), 1);
        assert_eq!(run(&["!", "(", "x", ")", "-o", "x"]), 0);
    }

    #[test]
    fn numbers_and_strings() {
        assert_eq!(run(&["10", "-gt", "9"]), 0);
        assert_eq!(run(&[" -3 ", "-lt", "+2"]), 0);
        assert_eq!(run(&["1", "-eq", "x"]), 2);
        assert_eq!(run(&["", "-eq", "0"]), 2);
        assert_eq!(run(&["abc", "<", "abd"]), 0);
        assert_eq!(run(&["b", ">", "a"]), 0);
        assert_eq!(run(&["a", "==", "a"]), 0);
        assert_eq!(run(&["a", "!=", "a"]), 1);
    }

    #[test]
    fn files() {
        assert_eq!(run(&["-d", "/"]), 0);
        assert_eq!(run(&["-f", "/"]), 1);
        assert_eq!(run(&["-e", "/no/such/file"]), 1);
        assert_eq!(run(&["-x", "/bin/sh"]), 0);
        assert_eq!(run(&["/", "-ef", "/"]), 0);
        assert_eq!(run(&["/", "-nt", "/no/such/file"]), 0);
    }

    #[test]
    fn brackets() {
        let args = |list: &[&str]| list.iter().map(OsString::from).collect::<Vec<_>>();
        assert_eq!(
            test("[", &args(&["a", "=", "a", "]"]), Options::default()),
            0
        );
        assert_eq!(test("[", &args(&["a", "=", "a"]), Options::default()), 2);
        assert_eq!(test("[", &args(&["]"]), Options::default()), 1);
    }
}
