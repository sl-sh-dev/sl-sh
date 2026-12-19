//! The built-ins that set variables: export, readonly, unset, local, read and getopts, and
//! the helpers that set, save and restore a variable.

use super::{builtin_error, is_var_name, note_error, sh_quote, split_assignment};
use crate::jobs::{Jobs, SavedVar};
use nix::libc;
use std::ffi::{OsStr, OsString};
use std::io;
use std::os::unix::ffi::{OsStrExt, OsStringExt};

/// Print the exported variables so sh can read them back: export NAME='value'.
fn print_exports() {
    for (name, var) in crate::vars::sorted(|var| var.exported) {
        let Some(name) = name.to_str().filter(|name| is_var_name(name)) else {
            continue;
        };
        match var.value {
            Some(value) => outln!("export {name}={}", sh_quote(&value.to_string_lossy())),
            // Exported with no value yet.
            None => outln!("export {name}"),
        }
    }
}

/// export [-p] [NAME[=value]...], as in sh.
///
/// NAME=value sets and exports NAME.  NAME alone exports an existing shell variable.  With no
/// names (or -p) print the exported variables.
pub(super) fn export(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut status = 0;
    let mut names = 0;
    let mut options = true;
    for arg in args {
        if options && arg == "--" {
            options = false;
            continue;
        }
        if options && arg.as_bytes().starts_with(b"-") {
            if arg != "-p" {
                builtin_error(
                    "export",
                    format!("{}: invalid option", arg.to_string_lossy()),
                );
                errln!("export: usage: export [-p] [name[=value] ...]");
                return 2;
            }
            continue;
        }
        options = false;
        names += 1;
        let (name, value) = match split_assignment(&arg) {
            Some((name, value)) => (name, Some(value.to_os_string())),
            None => (arg.as_os_str(), None),
        };
        if !name.to_str().is_some_and(is_var_name) {
            builtin_error(
                "export",
                format!("`{}': not a valid identifier", arg.to_string_lossy()),
            );
            status = 1;
            continue;
        }
        if value.is_some() && !writable(name) {
            status = 1;
            continue;
        }
        match value {
            Some(value) => {
                if set_var_exported(jobs, name.to_os_string(), value, true) != 0 {
                    status = 1;
                }
            }
            // (Not set: exported when it is.)
            None => crate::vars::export(name),
        }
    }
    if names == 0 {
        print_exports();
    }
    status
}

/// unset [-v|-f] NAME..., as in sh: -v variables, -f functions.
pub(super) fn unset(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut status = 0;
    // None: neither -v nor -f (a variable, else a function, as bash).
    let mut functions = None;
    let mut options_done = false;
    for arg in args {
        if !options_done {
            match arg.to_str() {
                Some("-v") => {
                    functions = Some(false);
                    continue;
                }
                Some("-f") => {
                    functions = Some(true);
                    continue;
                }
                Some("--") => {
                    options_done = true;
                    continue;
                }
                Some(opt) if opt.starts_with('-') => {
                    builtin_error("unset", format!("{opt}: invalid option"));
                    errln!("unset: usage: unset [-f] [-v] [name ...]");
                    return 2;
                }
                _ => options_done = true,
            }
        }
        let name = arg.to_string_lossy();
        let is_name = is_var_name(&name);
        if functions == Some(true) {
            jobs.remove_function(&name);
        } else if !is_name && functions.is_none() && jobs.function(&name).is_some() {
            // bash: a function named like git-clean.
            jobs.remove_function(&name);
        } else if !is_name {
            builtin_error(
                "unset",
                format!("`{}': not a valid identifier", arg.to_string_lossy()),
            );
            status = 1;
        } else if crate::vars::is_readonly(&arg) {
            builtin_error(
                "unset",
                format!("{}: cannot unset: readonly variable", arg.to_string_lossy()),
            );
            status = 1;
        } else {
            // As bash: with no variable of that name (not even an unset local), a function goes.
            let declared = crate::vars::var(&arg).is_some() || jobs.is_local(&arg);
            let _ = crate::vars::unset(&arg);
            var_changed(jobs, &arg);
            if functions.is_none() && !declared {
                jobs.remove_function(&name);
            }
        }
    }
    status
}

/// False (after saying so) if the variable is readonly.
pub(crate) fn writable(name: &OsStr) -> bool {
    if crate::vars::is_readonly(name) {
        note_error();
        errln!(
            "{}: {}: readonly variable",
            crate::msg_prefix(),
            name.to_string_lossy()
        );
        return false;
    }
    true
}

/// readonly [-p] [name[=value]...]: make variables readonly (setting them first with a value).
/// With no names (or -p), print them so they read back.
pub(super) fn readonly(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut args = args.as_slice();
    let mut print = args.is_empty();
    while let Some(opt) = args.first().map(|arg| arg.to_string_lossy()) {
        match &*opt {
            "-p" => print = true,
            "--" => {
                args = &args[1..];
                break;
            }
            _ if opt.starts_with('-') && opt.len() > 1 => {
                builtin_error("readonly", format!("{opt}: invalid option"));
                errln!("readonly: usage: readonly [-p] [name[=value] ...]");
                return 2;
            }
            _ => break,
        }
        args = &args[1..];
    }
    if print && args.is_empty() {
        for (name, var) in crate::vars::sorted(|var| var.readonly) {
            match var.value {
                Some(value) => outln!(
                    "readonly {}={}",
                    name.to_string_lossy(),
                    sh_quote(&value.to_string_lossy())
                ),
                None => outln!("readonly {}", name.to_string_lossy()),
            }
        }
        return 0;
    }
    let mut status = 0;
    for arg in args {
        let (name, value) = match split_assignment(arg) {
            Some((name, value)) => (name, Some(value.to_os_string())),
            None => (arg.as_os_str(), None),
        };
        if !name.to_str().is_some_and(is_var_name) {
            builtin_error(
                "readonly",
                format!("`{}': not a valid identifier", arg.to_string_lossy()),
            );
            status = 1;
            continue;
        }
        if let Some(value) = value
            && set_var(jobs, name.to_os_string(), value) != 0
        {
            status = 1;
            continue;
        }
        crate::vars::set_readonly(name);
    }
    status
}

/// read [-r] [-p prompt] [-d delim] [-u fd] [name...]: read a line (to delim, newline without
/// -d) from fd (stdin without -u) and split it on $IFS into the names (REPLY, unsplit, if
/// none), as sh: the last name gets the rest of the line.  Without -r a backslash quotes the
/// next char and a backslash-newline joins lines.  Status 1 at end of input (the names are
/// still set from what was read), 130 if Ctrl-C interrupted it.
pub(super) fn read(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut raw = false;
    let mut prompt = None;
    let mut delim = b'\n';
    let mut fd = 0;
    let mut args = args
        .iter()
        .map(|arg| arg.to_string_lossy().into_owned())
        .peekable();
    while let Some(opt) = args
        .peek()
        .filter(|arg| arg.starts_with('-') && arg.len() > 1)
    {
        let opt = opt.clone();
        args.next();
        if opt == "--" {
            break;
        }
        let mut chars = opt.chars().skip(1);
        while let Some(ch) = chars.next() {
            match ch {
                'r' => raw = true,
                'p' | 'd' | 'u' => {
                    // The value is the rest of this argument or the next one.
                    let rest: String = chars.by_ref().collect();
                    let Some(value) = (if rest.is_empty() {
                        args.next()
                    } else {
                        Some(rest)
                    }) else {
                        builtin_error("read", format!("-{ch}: option requires an argument"));
                        return 2;
                    };
                    match ch {
                        'p' => prompt = Some(value),
                        'd' => delim = value.bytes().next().unwrap_or(0),
                        _ => match value.parse::<i32>() {
                            Ok(n) if n >= 0 => fd = n,
                            _ => {
                                builtin_error("read", format!("{value}: invalid file descriptor"));
                                return 1;
                            }
                        },
                    }
                }
                _ => {
                    builtin_error("read", format!("-{ch}: invalid option"));
                    errln!("read: usage: read [-r] [-d delim] [-p prompt] [-u fd] [name ...]");
                    return 2;
                }
            }
        }
    }
    let names: Vec<String> = args.collect();
    if let Some(bad) = names.iter().find(|name| !is_var_name(name)) {
        builtin_error("read", format!("`{bad}': not a valid identifier"));
        return 1;
    }
    // SAFETY: isatty only takes an integer fd and changes no memory; a bad fd just gives 0.
    if let Some(prompt) = prompt
        && unsafe { libc::isatty(fd) } == 1
    {
        use std::io::Write as _;
        let _ = write!(std::io::stderr(), "{prompt}");
    }
    // The line, each byte with whether a backslash quoted it.
    let mut line: Vec<(u8, bool)> = Vec::new();
    let mut status = 0;
    let mut escaped = false;
    // A signal that can end read (SIGINT, a trap) wakes it while it waits for input (see
    // wait_for): checked first, it could come before read blocks.  A file never blocks.
    let regular = is_regular_file(fd);
    let wakeable =
        crate::signals::read_wakeable() && !regular && crate::signals::wake_fd().is_some();
    // From a regular file, a block at a time, and the file put back after the line (as
    // bash); anything else a byte at a time, so nothing after the line is read.
    let mut input = ReadInput::new(fd, regular);
    if wakeable && crate::signals::test_clear_sigint() {
        // From before read (as in wait): the shell stops what it runs after it.
        crate::signals::note_interrupt();
    }
    loop {
        if wakeable {
            if crate::signals::test_clear_sigint() {
                crate::signals::note_interrupt();
                return 128 + libc::SIGINT;
            }
            if let Some(sig) = crate::signals::pending_trap_but(libc::SIGCHLD) {
                return 128 + sig;
            }
            if crate::signals::wait_for(Some(fd)) == crate::signals::Ready::Signal {
                continue;
            }
        }
        let byte = match input.next() {
            Ok(Some(byte)) => byte,
            Ok(None) => {
                status = 1;
                break;
            }
            Err(err) if err.kind() == io::ErrorKind::Interrupted => {
                if crate::signals::test_clear_sigint() {
                    crate::signals::note_interrupt();
                    return 128 + libc::SIGINT;
                }
                // A trapped signal ends read, and its trap runs (after read); not SIGCHLD (a
                // background job ending), as bash.
                if let Some(sig) = crate::signals::pending_trap_but(libc::SIGCHLD) {
                    return 128 + sig;
                }
                continue;
            }
            Err(err) => {
                builtin_error("read", format!("read error: {fd}: {err}"));
                return 1;
            }
        };
        if byte == 0 && delim != 0 {
            continue;
        }
        if escaped {
            escaped = false;
            // A backslash-newline goes; so does an escaped NUL (read -d ''), as every NUL in
            // the input does (L20).
            if byte != b'\n' && byte != 0 {
                line.push((byte, true));
            }
            continue;
        }
        if byte == delim {
            break;
        }
        if byte == b'\\' && !raw {
            escaped = true;
            continue;
        }
        line.push((byte, false));
    }
    drop(input);
    let ifs = crate::vars::get(OsStr::new("IFS"))
        .map_or_else(|| b" \t\n".to_vec(), |ifs| ifs.as_bytes().to_vec());
    let values = if names.is_empty() {
        vec![line.iter().map(|(byte, _)| *byte).collect()]
    } else {
        split_read(&line, &ifs, names.len())
    };
    let names = if names.is_empty() {
        vec!["REPLY".to_string()]
    } else {
        names
    };
    for (name, value) in names.into_iter().zip(values) {
        if set_var(jobs, name.into(), OsString::from_vec(value)) != 0 {
            status = 1;
        }
    }
    status
}

/// Where read's bytes come from: fd, a block at a time if it is a regular file (see read).
struct ReadInput {
    fd: i32,
    /// The block read and how far into it read is (empty: a byte at a time).
    block: Vec<u8>,
    at: usize,
    len: usize,
}

impl ReadInput {
    /// The size of a block: as bash's.
    const BLOCK: usize = 4096;

    fn new(fd: i32, regular: bool) -> Self {
        let size = if regular { Self::BLOCK } else { 1 };
        Self {
            fd,
            block: vec![0; size],
            at: 0,
            len: 0,
        }
    }

    /// The next byte, or None at the end of the file.
    fn next(&mut self) -> io::Result<Option<u8>> {
        if self.at == self.len {
            // SAFETY: block is valid to write for its whole length, which is what is asked.
            let n =
                unsafe { libc::read(self.fd, self.block.as_mut_ptr().cast(), self.block.len()) };
            if n < 0 {
                return Err(io::Error::last_os_error());
            }
            (self.at, self.len) = (0, n as usize);
            if n == 0 {
                return Ok(None);
            }
        }
        self.at += 1;
        Ok(Some(self.block[self.at - 1]))
    }

    /// Put the file back to just after the last byte taken (a regular file's block was read
    /// past it).
    fn put_back(&mut self) {
        let unread = self.len - self.at;
        if unread > 0 {
            // SAFETY: lseek only takes integers.  (A regular file can always seek.)
            unsafe { libc::lseek(self.fd, -(unread as libc::off_t), libc::SEEK_CUR) };
            self.len = self.at;
        }
    }
}

impl Drop for ReadInput {
    /// (Also when read ends early: a signal, an error.)
    fn drop(&mut self) {
        self.put_back();
    }
}

/// The length of the UTF-8 character at the start of bytes (not empty): 1 for a byte that
/// doesn't start a whole one.
fn char_len(bytes: &[u8]) -> usize {
    let width = match bytes[0] {
        0xC2..=0xDF => 2,
        0xE0..=0xEF => 3,
        0xF0..=0xF4 => 4,
        _ => 1,
    };
    if width > 1 && bytes.len() >= width && std::str::from_utf8(&bytes[..width]).is_ok() {
        width
    } else {
        1
    }
}

/// bytes as its characters (see char_len).
fn chars_of(bytes: &[u8]) -> Vec<&[u8]> {
    let mut chars = Vec::new();
    let mut rest = bytes;
    while !rest.is_empty() {
        let (ch, more) = rest.split_at(char_len(rest));
        chars.push(ch);
        rest = more;
    }
    chars
}

/// Split read's line into count fields on ifs (POSIX 2.6.5, with read's rule for the last
/// field, as bash: the rest of the line; if that is one field and its delimiter, the field,
/// else the rest less trailing IFS white space, escaped or not).  Split by characters, so a
/// multi-byte IFS character is one (L16), as in expansion.
fn split_read(line: &[(u8, bool)], ifs: &[u8], count: usize) -> Vec<Vec<u8>> {
    let bytes: Vec<u8> = line.iter().map(|(byte, _)| *byte).collect();
    let ifs = chars_of(ifs);
    // Each character, with whether it was escaped (its first byte was).
    let mut chars: Vec<(&[u8], bool)> = Vec::with_capacity(bytes.len());
    let mut at = 0;
    for ch in chars_of(&bytes) {
        chars.push((ch, line[at].1));
        at += ch.len();
    }
    let line = chars;
    let white = |&(ch, quoted): &(&[u8], bool)| {
        !quoted && matches!(ch, b" " | b"\t" | b"\n") && ifs.contains(&ch)
    };
    let delim = |&(ch, quoted): &(&[u8], bool)| !quoted && ifs.contains(&ch);
    let bytes = |part: &[(&[u8], bool)]| part.iter().flat_map(|(ch, _)| *ch).copied().collect();
    let skip_white = |mut at: usize| {
        while line.get(at).is_some_and(white) {
            at += 1;
        }
        at
    };
    let mut fields = Vec::new();
    let mut at = skip_white(0);
    for _ in 1..count {
        let start = at;
        while line.get(at).is_some_and(|c| !delim(c)) {
            at += 1;
        }
        fields.push(bytes(&line[start..at]));
        // The delimiter: white space, at most one other IFS char, white space.
        at = skip_white(at);
        if line.get(at).is_some_and(|c| delim(c) && !white(c)) {
            at = skip_white(at + 1);
        }
    }
    let mut rest = &line[at.min(line.len())..];
    let end = rest.iter().position(delim).unwrap_or(rest.len());
    let mut after = end;
    while rest.get(after).is_some_and(white) {
        after += 1;
    }
    if rest.get(after).is_some_and(|c| delim(c) && !white(c)) {
        after += 1;
        while rest.get(after).is_some_and(white) {
            after += 1;
        }
    }
    if after == rest.len() {
        rest = &rest[..end];
    } else {
        // (`a b \ ` is `b`, as bash: the trailing blanks go even if escaped; L20.)
        while rest.last().is_some_and(|&(ch, _)| white(&(ch, false))) {
            rest = &rest[..rest.len() - 1];
        }
    }
    fields.push(bytes(rest));
    fields
}

/// getopts optstring name [args]: the next option in args (the positional parameters without
/// them), as sh: name is set to it (`?` for a bad one), OPTARG to its argument, OPTIND to the
/// next argument's index.  Status 1 at the end of the options.  An optstring starting with `:`
/// reports errors in name and OPTARG instead of on stderr.
pub(super) fn getopts(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    // Set when a variable can't be set (readonly): status 2, as bash and dash.
    let failed = std::cell::Cell::new(false);
    let status = getopts_inner(args, jobs, &failed);
    if failed.get() { 2 } else { status }
}

fn getopts_inner(args: Vec<OsString>, jobs: &mut Jobs, failed: &std::cell::Cell<bool>) -> i32 {
    let args: Vec<String> = args
        .iter()
        .map(|arg| arg.to_string_lossy().into_owned())
        .collect();
    let [optstring, name, rest @ ..] = args.as_slice() else {
        builtin_error("getopts", "usage: getopts optstring name [arg ...]");
        return 2;
    };
    if !is_var_name(name) {
        builtin_error("getopts", format!("`{name}': not a valid identifier"));
        return 1;
    }
    // The word at OPTIND (and the one after it, for an option's value), not a copy of them
    // all for each call.
    let word_at = |jobs: &Jobs, at: usize| -> Option<String> {
        if rest.is_empty() {
            jobs.positional().get(at).cloned()
        } else {
            rest.get(at).cloned()
        }
    };
    let optind = crate::vars::get(OsStr::new("OPTIND"))
        .and_then(|value| value.to_string_lossy().trim().parse::<usize>().ok())
        .filter(|n| *n >= 1)
        .unwrap_or(1);
    let (last_optind, mut char_at) = jobs.getopts_place();
    if optind != last_optind {
        char_at = 0;
    }
    let silent = optstring.starts_with(':');
    let mut optind = optind;
    let set = |jobs: &mut Jobs, var: &str, value: &str| {
        if set_var(jobs, var.into(), value.into()) != 0 {
            failed.set(true);
        }
    };
    let unset = |jobs: &mut Jobs, var: &str| {
        // A readonly OPTARG stays (bash says so, and getopts still succeeds).
        if writable(OsStr::new(var)) {
            let _ = crate::vars::unset(OsStr::new(var));
            var_changed(jobs, OsStr::new(var));
        }
    };
    let finish = |jobs: &mut Jobs, optind: usize, char_at: usize| {
        // OPTIND first: setting it starts getopts over (see var_changed).
        set(jobs, "OPTIND", &optind.to_string());
        jobs.set_getopts_place((optind, char_at));
    };
    let word: Vec<char> = word_at(jobs, optind - 1)
        .map(|word| word.chars().collect())
        .unwrap_or_default();
    // The words changed under us (`set --` in the middle of -ab) and the place is past the end
    // of this one: it is read from its start, as bash (L20).
    if char_at >= word.len() {
        char_at = 0;
    }
    if char_at == 0 {
        if word.len() < 2 || word[0] != '-' {
            set(jobs, name, "?");
            finish(jobs, optind, 0);
            return 1;
        }
        if word == ['-', '-'] {
            set(jobs, name, "?");
            finish(jobs, optind + 1, 0);
            return 1;
        }
        char_at = 1;
    }
    let opt = word[char_at];
    char_at += 1;
    if char_at >= word.len() {
        optind += 1;
        char_at = 0;
    }
    // (A byte offset: the optstring can have multi-byte chars.)
    let spec = optstring
        .char_indices()
        .find(|(_, ch)| *ch == opt && *ch != ':')
        .map(|(at, _)| at);
    let Some(spec) = spec else {
        if silent {
            set(jobs, "OPTARG", &opt.to_string());
        } else {
            errln!("{}: illegal option -- {opt}", jobs.arg0());
            unset(jobs, "OPTARG");
        }
        set(jobs, name, "?");
        finish(jobs, optind, char_at);
        return 0;
    };
    if optstring[spec..].chars().nth(1) == Some(':') {
        let value = if char_at > 0 {
            // The rest of this argument (-ofile).
            let value: String = word[char_at..].iter().collect();
            optind += 1;
            char_at = 0;
            Some(value)
        } else if let Some(value) = word_at(jobs, optind - 1) {
            optind += 1;
            Some(value.clone())
        } else {
            None
        };
        match value {
            Some(value) => set(jobs, "OPTARG", &value),
            None if silent => {
                set(jobs, "OPTARG", &opt.to_string());
                set(jobs, name, ":");
                finish(jobs, optind, char_at);
                return 0;
            }
            None => {
                errln!("{}: option requires an argument -- {opt}", jobs.arg0());
                unset(jobs, "OPTARG");
                set(jobs, name, "?");
                finish(jobs, optind, char_at);
                return 0;
            }
        }
    } else {
        unset(jobs, "OPTARG");
    }
    set(jobs, name, &opt.to_string());
    finish(jobs, optind, char_at);
    0
}

/// A variable as it is now, to restore later (see restore_var).
pub(crate) fn save_var(jobs: &Jobs, name: &str) -> SavedVar {
    SavedVar {
        name: name.into(),
        var: crate::vars::var(OsStr::new(name)),
        getopts: (name == "OPTIND").then(|| jobs.getopts_place()),
    }
}

/// After `x=1 local x=2`: the local stays as `local` left it (exported, as in bash), but it was
/// made while the assignment's x was there, so what the function's return puts back is the
/// variable from before that.
pub(crate) fn keep_new_local(jobs: &mut Jobs, before: SavedVar) {
    jobs.replace_local_saved(before);
}

/// Set a variable and export it (an assignment before a function call, so the commands the
/// function runs see it, as in sh).
pub(crate) fn set_exported(jobs: &mut Jobs, key: OsString, val: OsString) -> i32 {
    set_var_exported(jobs, key, val, true)
}

/// A variable was set or unset: forget what depended on its old value.
fn var_changed(jobs: &mut Jobs, name: &OsStr) {
    // (A change to PATH empties hash itself: see Jobs::hashed.)
    if name == "OPTIND" {
        // getopts starts over (at the start of an argument).
        jobs.set_getopts_place((0, 0));
    }
}

/// Put a variable back as save_var found it.
pub(crate) fn restore_var(jobs: &mut Jobs, saved: SavedVar) {
    crate::vars::put(&saved.name, saved.var);
    if let Some(place) = saved.getopts {
        jobs.set_getopts_place(place);
    }
}

/// local name[=value]...: make variables local to the function running (bash's and dash's
/// `local`): their old values come back when it returns.  Without a value the variable is
/// unset in the function, as in bash.  `local -` does that for the options (`set -e`...).
pub(super) fn local(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    if jobs.function_depth() == 0 {
        builtin_error("local", "can only be used in a function");
        return 1;
    }
    let mut status = 0;
    // (No options, but `--` may end them, as in bash.)
    let skip = usize::from(args.first().is_some_and(|arg| arg == "--"));
    for arg in args.into_iter().skip(skip) {
        let arg = arg.to_string_lossy();
        if arg == "-" {
            jobs.save_local_options();
            continue;
        }
        let (name, value) = match arg.split_once('=') {
            Some((name, value)) => (name, Some(value)),
            None => (&*arg, None),
        };
        if !is_var_name(name) {
            builtin_error("local", format!("`{arg}': not a valid identifier"));
            status = 1;
            continue;
        }
        if crate::vars::is_readonly(OsStr::new(name)) {
            builtin_error("local", format!("{name}: readonly variable"));
            status = 1;
            continue;
        }
        let saved = save_var(jobs, name);
        jobs.save_local(saved);
        match value {
            Some(value) => {
                set_var(jobs, name.into(), value.into());
            }
            None => {
                // An exported variable stays exported: unset now, exported when set.
                let exported = crate::vars::is_exported(OsStr::new(name));
                let var = crate::vars::Var {
                    exported,
                    ..Default::default()
                };
                crate::vars::put(OsStr::new(name), Some(var));
                var_changed(jobs, OsStr::new(name));
            }
        }
    }
    status
}

/// Set a shell variable (NAME=value).  If NAME is already exported, the exported value changes.
pub(crate) fn set_var(jobs: &mut Jobs, key: OsString, val: OsString) -> i32 {
    let export = jobs.option(crate::options::Opt::Allexport);
    set_var_exported(jobs, key, val, export)
}

/// Set a variable (and export it if export), or say why it can't be and return 1.
fn set_var_exported(jobs: &mut Jobs, key: OsString, val: OsString, export: bool) -> i32 {
    if let Err(err) = crate::vars::set(&key, val, export) {
        note_error();
        errln!("{}: {}: {err}", crate::msg_prefix(), key.to_string_lossy());
        return 1;
    }
    var_changed(jobs, &key);
    0
}

/// Is fd open on a regular file (whose reads never block)?
fn is_regular_file(fd: i32) -> bool {
    // SAFETY: stat is plain C data, so all-zero bytes are a valid value; fstat only writes
    // into it, and a bad fd just fails.
    let mut stat = unsafe { std::mem::zeroed::<libc::stat>() };
    let ok = unsafe { libc::fstat(fd, &mut stat) } == 0;
    ok && stat.st_mode & libc::S_IFMT == libc::S_IFREG
}
