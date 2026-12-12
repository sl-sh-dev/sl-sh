//! The shell's file descriptors: redirections (done, saved and put back), the pipes it makes and
//! here-documents.
//!
//! - **Owned fds.**  An fd the shell opens is an `OwnedFd` until it is put on its number, so it
//!   is closed on every path, error or not.
//! - **Saved fds.**  A redirection on a command that runs in the shell (a built-in, a function,
//!   `{ ...; }`, a loop) saves the fds it changes in a `Saved` frame and puts them back when the
//!   frame ends.  The frames are on one stack in the shell (not in locals of the code that runs
//!   the command), so `exit` can put every fd back before the EXIT trap runs (as sh does: the
//!   trap writes where the shell's own output goes, not into `{ exit; } >file`).  The copies
//!   are kept at fd 10 or above (0 to 9 are the script's), close-on-exec; with a lower fd limit
//!   they go lower, and are moved out of the way when a redirection wants their number.
//! - **Pipes and fds for children are above 2.**  With 0, 1 or 2 closed in the shell (`exec
//!   <&-`), a new pipe or file would get that number and keep close-on-exec, and the program
//!   would find it closed.  Pipes are moved above 2, and put on a child's 0 or 1 with
//!   put_on (which clears close-on-exec when the number is already right).

use super::ast::{RedirOp, Redirect};
use super::expand::{expand_target, expand_text};
use crate::error::{Doing, ShellError};
use crate::jobs::Jobs;
use crate::platform::{Platform, Sys};
use nix::libc;
use std::cell::RefCell;
use std::ffi::OsString;
use std::fs::File;
use std::io::{self, Write};
use std::os::fd::{AsRawFd, FromRawFd, IntoRawFd, OwnedFd, RawFd};

/// Copies of saved fds go here or above (0 to 9 are the script's, as in sh).
const SAVE_FLOOR: RawFd = 10;

/// An fd a redirection changed, and how to put it back.
struct SavedFd {
    fd: RawFd,
    /// A copy of what fd was (None: it was closed), and whether it was close-on-exec.
    copy: Option<(OwnedFd, bool)>,
}

thread_local! {
    /// The saved fds of every Saved frame, oldest first.
    static SAVED: RefCell<Vec<SavedFd>> = const { RefCell::new(Vec::new()) };
}

/// The fds changed by one command's redirections, put back when it is dropped (or restore is
/// called).  Frames end in the reverse order they start (they live on the Rust stack).
#[must_use]
pub(crate) struct Saved {
    /// Where this frame's entries start in SAVED.
    mark: usize,
}

impl Saved {
    /// Start a frame: the redirections done with it until it ends are undone then.
    pub(crate) fn new() -> Self {
        Self {
            mark: SAVED.with(|saved| saved.borrow().len()),
        }
    }

    /// Put the fds back now.
    pub(crate) fn restore(self) {
        drop(self);
    }

    /// Remember fd before a redirection changes it, unless this frame did already.
    fn save(&self, fd: RawFd) -> Result<(), ShellError> {
        let saved_here = SAVED.with(|saved| saved.borrow()[self.mark..].iter().any(|s| s.fd == fd));
        if saved_here {
            return Ok(());
        }
        if fd == 1 {
            let _ = io::stdout().flush();
        }
        let copy = match copy_high(fd) {
            Ok(copy) => {
                // Safety: F_GETFD on an open fd.
                let flags = unsafe { libc::fcntl(fd, libc::F_GETFD) };
                Some((copy, flags >= 0 && flags & libc::FD_CLOEXEC != 0))
            }
            // A closed fd is put back by closing it.
            Err(err) if err.raw_os_error() == Some(libc::EBADF) => None,
            // Out of fds: the original would be lost, so the redirection fails.
            Err(err) => return Err(ShellError::about(fd, &err)),
        };
        SAVED.with(|saved| saved.borrow_mut().push(SavedFd { fd, copy }));
        Ok(())
    }
}

impl Drop for Saved {
    fn drop(&mut self) {
        let entries = SAVED.with(|saved| {
            let mut saved = saved.borrow_mut();
            let mark = self.mark.min(saved.len());
            saved.split_off(mark)
        });
        put_back(entries);
    }
}

/// Put back every fd saved by every frame (`exit`: before the EXIT trap runs).
pub(crate) fn restore_all() {
    let entries = SAVED.with(|saved| std::mem::take(&mut *saved.borrow_mut()));
    put_back(entries);
}

/// In a forked child: the frames are the parent's (its fds were changed for the child on
/// purpose), so they are dropped without putting anything back.  The copies are close-on-exec
/// and the child closes those (see Platform::fork_child).
pub(crate) fn forget_saved() {
    SAVED.with(|saved| {
        // Leaked, not closed: the child closes its close-on-exec fds itself, and closing them
        // here would close any fd the child has already put on those numbers.
        for entry in std::mem::take(&mut *saved.borrow_mut()) {
            if let Some((copy, _)) = entry.copy {
                let _ = copy.into_raw_fd();
            }
        }
    });
}

fn put_back(entries: Vec<SavedFd>) {
    if entries.is_empty() {
        return;
    }
    let _ = io::stdout().flush();
    for SavedFd { fd, copy } in entries.into_iter().rev() {
        // Safety: dup2, fcntl and close on fds this module owns or the redirection made.
        unsafe {
            match copy {
                Some((copy, cloexec)) => {
                    libc::dup2(copy.as_raw_fd(), fd);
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

/// A close-on-exec copy of fd, at SAVE_FLOOR or above if the fd limit allows, else as low as
/// it can be above 2.
fn copy_high(fd: RawFd) -> io::Result<OwnedFd> {
    // Safety: fcntl on any fd number (an error if it isn't open).
    let copy = unsafe { libc::fcntl(fd, libc::F_DUPFD_CLOEXEC, SAVE_FLOOR) };
    let copy = if copy < 0
        && matches!(
            io::Error::last_os_error().raw_os_error(),
            Some(libc::EINVAL | libc::EMFILE)
        ) {
        // Safety: as above.
        unsafe { libc::fcntl(fd, libc::F_DUPFD_CLOEXEC, 3) }
    } else {
        copy
    };
    if copy < 0 {
        return Err(io::Error::last_os_error());
    }
    // Safety: copy is a new fd, owned by nothing else.
    Ok(unsafe { OwnedFd::from_raw_fd(copy) })
}

/// About to change fd: if a saved copy is on that number (the fd limit put it low), move the
/// copy elsewhere first.
fn make_room(fd: RawFd) -> Result<(), ShellError> {
    SAVED.with(|saved| {
        let mut saved = saved.borrow_mut();
        let Some((copy, _)) = saved
            .iter_mut()
            .filter_map(|entry| entry.copy.as_mut())
            .find(|(copy, _)| copy.as_raw_fd() == fd)
        else {
            return Ok(());
        };
        // The old copy is closed when replaced; the redirection then takes its number.
        *copy = copy_high(copy.as_raw_fd()).map_err(|err| ShellError::about(fd, &err))?;
        Ok(())
    })
}

/// Get ready to change fd: move a saved copy off it, and save it in saved (if given).
fn prepare(fd: RawFd, saved: Option<&Saved>) -> Result<(), ShellError> {
    make_room(fd)?;
    match saved {
        Some(saved) => saved.save(fd),
        None => Ok(()),
    }
}

/// Put an owned fd on the number target (it must not be close-on-exec there: a program run
/// later needs it).  The fd is closed unless it already had that number.
pub(crate) fn put_on(fd: OwnedFd, target: RawFd) -> io::Result<()> {
    put_raw_on(fd.into_raw_fd(), target, true)
}

/// put_on for an fd given by number; it is closed afterwards if close.
pub(crate) fn put_raw_on(fd: RawFd, target: RawFd, close: bool) -> io::Result<()> {
    // Safety: fcntl, dup2 and close on fds the caller gives (and owns, if close).
    unsafe {
        if fd == target {
            // Opened onto a free number: only close-on-exec has to go.
            if libc::fcntl(fd, libc::F_SETFD, 0) < 0 {
                return Err(io::Error::last_os_error());
            }
            return Ok(());
        }
        let result = libc::dup2(fd, target);
        let err = io::Error::last_os_error();
        if close {
            libc::close(fd);
        }
        if result < 0 {
            return Err(err);
        }
    }
    Ok(())
}

/// Move fd above 2 (see the module's notes), keeping close-on-exec.
fn above_stdio(fd: OwnedFd) -> io::Result<OwnedFd> {
    if fd.as_raw_fd() > 2 {
        return Ok(fd);
    }
    // Safety: fcntl on an open fd; the new fd is owned by nothing else.
    let moved = unsafe { libc::fcntl(fd.as_raw_fd(), libc::F_DUPFD_CLOEXEC, 3) };
    if moved < 0 {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: moved is a new fd (F_DUPFD_CLOEXEC succeeded), owned by nothing else.
    Ok(unsafe { OwnedFd::from_raw_fd(moved) })
}

/// A pipe (read end, write end), close-on-exec and above 2.
pub(crate) fn pipe() -> io::Result<(OwnedFd, OwnedFd)> {
    let (read, write) = Sys::anon_pipe()?;
    // Safety: anon_pipe's fds are new and owned by nothing else.
    let (read, write) = unsafe {
        (
            OwnedFd::from_raw_fd(read.into()),
            OwnedFd::from_raw_fd(write.into()),
        )
    };
    Ok((above_stdio(read)?, above_stdio(write)?))
}

/// In a child: read from /dev/null (a background command without job control).
pub(crate) fn stdin_from_null() {
    if let Ok(null) = File::open("/dev/null") {
        let _ = put_on(null.into(), 0);
    }
}

/// Open path for `>` with set -C (noclobber): a new file, or one that isn't a regular file
/// (/dev/null, a FIFO), but not a regular file that exists.
fn open_new(path: &OsString) -> Result<OwnedFd, ShellError> {
    let failed = |err: io::Error| ShellError::about(path.to_string_lossy(), &err);
    let exists = || format!("{}: cannot overwrite existing file", path.to_string_lossy()).into();
    match open_path(path, libc::O_WRONLY | libc::O_CREAT | libc::O_EXCL) {
        Ok(fd) => Ok(fd),
        Err(err) if err.kind() == io::ErrorKind::AlreadyExists => {
            // Opened without O_CREAT, so it can't make a regular file now; one there already
            // is checked on the fd opened (not by name, which could change in between).  A
            // symlink to nothing exists too (as bash says).
            let fd = open_path(path, libc::O_WRONLY).map_err(|err| {
                if err.kind() == io::ErrorKind::NotFound {
                    exists()
                } else {
                    failed(err)
                }
            })?;
            // SAFETY: stat is plain C data (all zeros is valid), and fstat writes only it.
            let mut stat = unsafe { std::mem::zeroed::<libc::stat>() };
            if unsafe { libc::fstat(fd.as_raw_fd(), &mut stat) } < 0 {
                return Err(failed(io::Error::last_os_error()));
            }
            if stat.st_mode & libc::S_IFMT == libc::S_IFREG {
                return Err(exists());
            }
            Ok(fd)
        }
        Err(err) => Err(failed(err)),
    }
}

/// Open path for a redirection (close-on-exec until it is put on its fd; a new file gets mode
/// 0666 less the umask).  An open that waits (a FIFO with no other end) is given up when a
/// Ctrl-C or a trapped signal comes: "Interrupted system call", as in dash.  (File::open would
/// go on waiting: it opens again after EINTR.)
fn open_path(path: &OsString, flags: libc::c_int) -> io::Result<OwnedFd> {
    use std::os::fd::FromRawFd;
    use std::os::unix::ffi::OsStrExt;
    let path = std::ffi::CString::new(path.as_bytes())
        .map_err(|_| io::Error::from_raw_os_error(libc::ENOENT))?;
    loop {
        // SAFETY: path is a NUL-terminated string alive across the call; open only reads it.
        let fd = unsafe { libc::open(path.as_ptr(), flags | libc::O_CLOEXEC, 0o666) };
        if fd >= 0 {
            // SAFETY: open just returned fd, which nothing else owns.
            return Ok(unsafe { OwnedFd::from_raw_fd(fd) });
        }
        let err = io::Error::last_os_error();
        let interrupted = err.kind() == io::ErrorKind::Interrupted;
        if !interrupted
            || crate::signals::sigint_pending()
            || crate::signals::pending_trap().is_some()
        {
            return Err(err);
        }
    }
}

/// Do the redirections in order.  If saved is given, the fds they change are saved in it
/// first (put back when it ends); without it the changes stay (`exec`, a child).
pub(crate) fn apply_redirects(
    redirects: &[Redirect],
    jobs: &mut Jobs,
    saved: Option<&Saved>,
) -> Result<(), ShellError> {
    apply_redirects_with(redirects, None, jobs, saved)
}

/// The targets of redirections (the file or fd; None for a here-document), expanded.  For a
/// program, this is done before the shell forks, so an expansion error in one ends a script
/// (POSIX 2.8.1) as it does for the command's other words.
pub(crate) fn expand_redirect_targets(
    redirects: &[Redirect],
    jobs: &mut Jobs,
) -> Result<Vec<Option<OsString>>, ShellError> {
    redirects
        .iter()
        .map(|redirect| match redirect.op {
            RedirOp::HereString | RedirOp::HereDoc | RedirOp::HereDocTabs => Ok(None),
            _ => expand_target(&redirect.target, jobs).map(Some),
        })
        .collect()
}

/// The fd number a `>&word` or `<&word` names: Some(Ok(n)) for digits, Some(Err) for digits
/// too large for an fd, None for anything else (a file for `>&file`, as bash).
fn fd_number(word: &str) -> Option<Result<RawFd, ShellError>> {
    if word.is_empty() || !word.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    Some(
        word.parse::<RawFd>()
            .map_err(|_| format!("{word}: Bad file descriptor").into()),
    )
}

/// Is fd one of the shell's own (a copy saved by a redirection, a pipe it waits on), not one a
/// script opened?  Those are close-on-exec at SAVE_FLOOR or above; `<&10` doesn't reach them,
/// as if fd 10 were closed (as in bash).  (An fd a script opens is never close-on-exec.)
fn shells_own(fd: RawFd) -> bool {
    // SAFETY: F_GETFD only asks for the fd's flags.
    fd >= SAVE_FLOOR && unsafe { libc::fcntl(fd, libc::F_GETFD) } & libc::FD_CLOEXEC != 0
}

/// apply_redirects, with the targets already expanded if targets is given (see
/// expand_redirect_targets).
pub(crate) fn apply_redirects_with(
    redirects: &[Redirect],
    targets: Option<&[Option<OsString>]>,
    jobs: &mut Jobs,
    saved: Option<&Saved>,
) -> Result<(), ShellError> {
    // dup2 failed: the error is about source, unless that is open (target is out of range).
    let failed = |source: RawFd, target: RawFd, err: &io::Error| {
        // Safety: F_GETFD only asks whether source is open.
        let open = unsafe { libc::fcntl(source, libc::F_GETFD) } >= 0;
        ShellError::about(if open { target } else { source }, err)
    };
    // (fd was just opened: if it can't be put on target, target is the trouble.)
    let put = |fd: OwnedFd, target: RawFd, saved: Option<&Saved>| {
        prepare(target, saved)?;
        put_on(fd, target).map_err(|err| ShellError::about(target, &err))
    };
    let copy = |source: RawFd, target: RawFd, saved: Option<&Saved>| {
        prepare(target, saved)?;
        if source == target {
            return Ok(());
        }
        // Safety: dup2 onto a number this redirection changes (saved above).
        if unsafe { libc::dup2(source, target) } < 0 {
            let err = io::Error::last_os_error();
            return Err(failed(source, target, &err));
        }
        Ok(())
    };
    for (i, redirect) in redirects.iter().enumerate() {
        let expand_target =
            |jobs: &mut Jobs| match targets.and_then(|targets| targets.get(i).cloned().flatten()) {
                Some(target) => Ok(target),
                None => expand_target(&redirect.target, jobs),
            };
        let fd = redirect.fd.unwrap_or(redirect.op.default_fd());
        // Save fd before opening anything: if it is free, the file opened could get its number.
        prepare(fd, saved)?;
        let open = |path: &OsString, flags: libc::c_int| {
            open_path(path, flags).map_err(|err| ShellError::about(path.to_string_lossy(), &err))
        };
        const WRITE: libc::c_int = libc::O_WRONLY | libc::O_CREAT | libc::O_TRUNC;
        let noclobber = jobs.option(crate::options::Opt::Noclobber);
        let source = match redirect.op {
            RedirOp::In => open(&expand_target(jobs)?, libc::O_RDONLY)?,
            RedirOp::Out | RedirOp::OutErr if noclobber => open_new(&expand_target(jobs)?)?,
            RedirOp::Out | RedirOp::Clobber | RedirOp::OutErr => {
                open(&expand_target(jobs)?, WRITE)?
            }
            RedirOp::Append | RedirOp::AppendOutErr => {
                let path = expand_target(jobs)?;
                open(&path, libc::O_WRONLY | libc::O_CREAT | libc::O_APPEND)?
            }
            RedirOp::InOut => open(&expand_target(jobs)?, libc::O_RDWR | libc::O_CREAT)?,
            RedirOp::DupIn | RedirOp::DupOut => {
                let target = expand_target(jobs)?.to_string_lossy().into_owned();
                if target == "-" {
                    // Safety: closing a number this redirection changes (saved above).
                    unsafe { libc::close(fd) };
                    continue;
                }
                let (number, close) = match target.strip_suffix('-') {
                    Some(number) => (number, true),
                    None => (target.as_str(), false),
                };
                match fd_number(number) {
                    Some(source) => {
                        let source = source?;
                        if shells_own(source) {
                            let err = io::Error::from_raw_os_error(libc::EBADF);
                            return Err(ShellError::about(source, &err));
                        }
                        // n>&m- closes m: put it back afterwards too.
                        if close && source != fd {
                            prepare(source, saved)?;
                        }
                        copy(source, fd, saved)?;
                        if close && source != fd {
                            // Safety: m was saved above.
                            unsafe { libc::close(source) };
                        }
                        continue;
                    }
                    // >&file (without an fd) is &>file, as in bash.
                    None if redirect.op == RedirOp::DupOut && redirect.fd.is_none() => {
                        let target = OsString::from(target);
                        let file = if noclobber {
                            open_new(&target)?
                        } else {
                            open(&target, WRITE)?
                        };
                        put(file, 1, saved)?;
                        copy(1, 2, saved)?;
                        continue;
                    }
                    None => return Err(format!("{target}: ambiguous redirect").into()),
                }
            }
            RedirOp::HereString | RedirOp::HereDoc | RedirOp::HereDocTabs => {
                let mut body = expand_text(&redirect.target, jobs)?;
                if redirect.op == RedirOp::HereString {
                    body.push('\n');
                }
                here_doc(&body)?
            }
        };
        put(source, fd, saved)?;
        if matches!(redirect.op, RedirOp::OutErr | RedirOp::AppendOutErr) {
            copy(fd, 2, saved)?;
        }
    }
    Ok(())
}

/// Bodies up to this size go through a pipe; writing a larger one could block.
const PIPE_BODY: usize = 4096;

/// An fd to read a here-document from: a pipe holding it, or for a larger body an unlinked
/// temporary file that only this user can read, opened read-only.
fn here_doc(body: &str) -> Result<OwnedFd, ShellError> {
    const DOING: &str = "here-document";
    if body.len() <= PIPE_BODY {
        let (read, write) = pipe().doing(DOING)?;
        File::from(write).write_all(body.as_bytes()).doing(DOING)?;
        return Ok(read);
    }
    let (read, mut write) = temp_file().doing(DOING)?;
    write.write_all(body.as_bytes()).doing(DOING)?;
    Ok(read)
}

/// A new unlinked temporary file, mode 0600 with a random name (mkstemp): (read-only fd,
/// writer).  Tried in $TMPDIR (if it is an absolute path), then /tmp and /var/tmp.
fn temp_file() -> io::Result<(OwnedFd, File)> {
    let mut dirs: Vec<OsString> = Vec::new();
    if let Some(dir) = crate::vars::get(std::ffi::OsStr::new("TMPDIR"))
        .filter(|dir| dir.as_encoded_bytes().first() == Some(&b'/'))
    {
        dirs.push(dir);
    }
    dirs.extend(["/tmp".into(), "/var/tmp".into()]);
    let mut last_err = io::Error::from(io::ErrorKind::NotFound);
    for dir in dirs {
        let mut template = dir.into_encoded_bytes();
        if template.last() != Some(&b'/') {
            template.push(b'/');
        }
        template.extend_from_slice(b"sh-here-XXXXXX\0");
        // Safety: template is a writable NUL-terminated buffer ending in XXXXXX.
        let fd = unsafe { libc::mkstemp(template.as_mut_ptr().cast()) };
        if fd < 0 {
            last_err = io::Error::last_os_error();
            continue;
        }
        // Safety: mkstemp's fd is new and owned by nothing else.
        let write = unsafe { File::from_raw_fd(fd) };
        let path = std::ffi::CStr::from_bytes_with_nul(&template)
            .map_err(|_| io::Error::from(io::ErrorKind::InvalidInput))?;
        // Safety: open and unlink on the NUL-terminated path mkstemp made.
        let read = unsafe { libc::open(path.as_ptr(), libc::O_RDONLY | libc::O_CLOEXEC) };
        let open_err = io::Error::last_os_error();
        unsafe { libc::unlink(path.as_ptr()) };
        if read < 0 {
            last_err = open_err;
            continue;
        }
        // mkstemp's fd may not be close-on-exec: the writer is dropped before any exec, but
        // set it anyway so a child can never inherit it.
        // SAFETY: fcntl only takes integers; write still owns the fd, open across the call.
        unsafe { libc::fcntl(write.as_raw_fd(), libc::F_SETFD, libc::FD_CLOEXEC) };
        // Safety: read is a new fd, owned by nothing else.
        let read = above_stdio(unsafe { OwnedFd::from_raw_fd(read) })?;
        return Ok((read, write));
    }
    Err(last_err)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::os::unix::fs::{MetadataExt, PermissionsExt};

    /// The inode of what fd refers to.
    fn inode(fd: RawFd) -> u64 {
        // Safety: a borrowed fd only for the fstat.
        let file = std::mem::ManuallyDrop::new(unsafe { File::from_raw_fd(fd) });
        file.metadata().unwrap().ino()
    }

    #[test]
    fn fd_numbers() {
        assert!(matches!(fd_number("2"), Some(Ok(2))));
        assert!(matches!(fd_number("012"), Some(Ok(12))));
        let too_big = fd_number("99999999999999999999");
        assert!(too_big.is_some_and(|err| {
            err.is_err_and(|err| err.to_string() == "99999999999999999999: Bad file descriptor")
        }));
        for word in ["+1", "-1", "", "1x"] {
            assert!(fd_number(word).is_none(), "{word}");
        }
    }

    #[test]
    fn a_frame_puts_fds_back() {
        // Two pipes; the test changes the number of the first pipe's write end.
        let (_r1, w1) = pipe().unwrap();
        let (_r2, w2) = pipe().unwrap();
        let fd = w1.as_raw_fd();
        let before = inode(fd);
        {
            let saved = Saved::new();
            prepare(fd, Some(&saved)).unwrap();
            // Saving twice in one frame keeps the first copy.
            prepare(fd, Some(&saved)).unwrap();
            put_raw_on(w2.as_raw_fd(), fd, false).unwrap();
            assert_eq!(inode(fd), inode(w2.as_raw_fd()));
        }
        assert_eq!(inode(fd), before);
        // Still close-on-exec, as it was.
        // SAFETY: fcntl F_GETFD only takes integers and changes no memory.
        let flags = unsafe { libc::fcntl(fd, libc::F_GETFD) };
        assert_ne!(flags & libc::FD_CLOEXEC, 0);
        SAVED.with(|saved| assert!(saved.borrow().is_empty()));
    }

    #[test]
    fn restore_all_ends_every_frame() {
        let (_r1, w1) = pipe().unwrap();
        let (_r2, w2) = pipe().unwrap();
        let fd = w1.as_raw_fd();
        let before = inode(fd);
        let outer = Saved::new();
        prepare(fd, Some(&outer)).unwrap();
        put_raw_on(w2.as_raw_fd(), fd, false).unwrap();
        let inner = Saved::new();
        prepare(fd, Some(&inner)).unwrap();
        restore_all();
        assert_eq!(inode(fd), before);
        // The frames end later without doing anything more.
        drop(inner);
        drop(outer);
        assert_eq!(inode(fd), before);
    }

    #[test]
    fn a_copy_moves_out_of_a_redirections_way() {
        let (_r1, w1) = pipe().unwrap();
        let fd = w1.as_raw_fd();
        let before = inode(fd);
        let saved = Saved::new();
        prepare(fd, Some(&saved)).unwrap();
        let copy = SAVED.with(|s| {
            s.borrow()
                .last()
                .unwrap()
                .copy
                .as_ref()
                .unwrap()
                .0
                .as_raw_fd()
        });
        // A redirection to the copy's number moves the copy, which still holds the original.
        make_room(copy).unwrap();
        let moved = SAVED.with(|s| {
            s.borrow()
                .last()
                .unwrap()
                .copy
                .as_ref()
                .unwrap()
                .0
                .as_raw_fd()
        });
        assert_ne!(moved, copy);
        assert_eq!(inode(moved), before);
        drop(saved);
        assert_eq!(inode(fd), before);
    }

    #[test]
    fn pipes_are_above_stdio_and_close_on_exec() {
        let (read, write) = pipe().unwrap();
        for fd in [read.as_raw_fd(), write.as_raw_fd()] {
            assert!(fd > 2);
            // SAFETY: fcntl F_GETFD only takes integers and changes no memory.
            assert_ne!(
                unsafe { libc::fcntl(fd, libc::F_GETFD) } & libc::FD_CLOEXEC,
                0
            );
        }
    }

    #[test]
    fn a_large_here_document_is_private_and_read_only() {
        let body = "x".repeat(PIPE_BODY * 2);
        let fd = here_doc(&body).unwrap();
        let mut file = File::from(fd);
        let meta = file.metadata().unwrap();
        assert!(meta.is_file());
        assert_eq!(meta.permissions().mode() & 0o777, 0o600);
        assert_eq!(meta.nlink(), 0);
        assert!(file.write_all(b"y").is_err());
        let mut text = String::new();
        io::Read::read_to_string(&mut file, &mut text).unwrap();
        assert_eq!(text, body);
    }
}
