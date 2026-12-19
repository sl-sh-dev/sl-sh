//! Where a shell reads its commands from: stdin read as sh reads it, and a script file.

use crate::platform::{FromFileDesc, Platform, Sys};
use std::fs::File;
use std::io::{self, Read, Seek, SeekFrom};
use std::mem::ManuallyDrop;

/// What a script is read from (see crate::posix::exec::run_input).  Text read but not run yet
/// is put back around each command for input a command may read too (stdin: see StdinInput).
pub trait ScriptInput: Read {
    /// A command is about to run and the last unread bytes read aren't run yet: put the input
    /// back before them, so that a command reading it gets them.
    fn sync(&mut self, _unread: usize) {}

    /// The command ran: true if the input is still where sync left it, and so the bytes it
    /// put back are skipped again and used as read; false if a command read or moved it (or
    /// replaced it, `exec <file`): the caller drops them and reads on from where it is now.
    fn resume(&mut self) -> bool {
        true
    }
}

impl ScriptInput for File {}

impl ScriptInput for &[u8] {}

/// Standard input as a script, read the way sh reads it so that a command in the script that
/// reads stdin gets the rest of the script (`echo 'read x; echo $x' ; echo hi) | sh` prints
/// hi).  A pipe can't be moved back, so it is read one byte at a time, up to a newline.  A
/// file is read in blocks, and moved back before a command runs to just after the command
/// (sync), as bash does; if the command left it there, the blocks are used as read (resume).
/// With prompts (`sh -i < file`) each read gives one line, so each line has its prompt.
pub struct StdinInput {
    /// ManuallyDrop: stdin stays open when this goes away.
    file: ManuallyDrop<File>,
    seekable: bool,
    by_line: bool,
    /// What fd 0 is (device and inode): `exec <file` changes it.
    id: Option<(u64, u64)>,
    /// Where sync left the file, and how many bytes it put back.
    synced: Option<(u64, u64)>,
}

impl StdinInput {
    /// Standard input; by_line: give one line a read (for prompts).
    pub fn new(by_line: bool) -> Self {
        use std::os::fd::FromRawFd;
        // Safety: fd 0 is stdin; it is never closed through this File (ManuallyDrop).
        let file = ManuallyDrop::new(unsafe { File::from_raw_fd(0) });
        let mut input = Self {
            file,
            seekable: false,
            by_line,
            id: None,
            synced: None,
        };
        input.look();
        input
    }

    /// Note what fd 0 is now, and whether it can be moved back.
    fn look(&mut self) {
        use std::os::unix::fs::MetadataExt;
        self.id = self
            .file
            .metadata()
            .ok()
            .map(|meta| (meta.dev(), meta.ino()));
        self.seekable = self.file.stream_position().is_ok();
    }
}

/// The most a read of a file takes when it gives one line: more would be read again for
/// every line (a long command would be quadratic).
const LINE_BLOCK: usize = 4096;

/// Did reading a script fail because its input was closed (`exec <&-` in a script read from
/// stdin)?  That is its end, as bash.
pub fn input_closed(err: &io::Error) -> bool {
    err.raw_os_error() == Some(nix::libc::EBADF)
}

impl Read for StdinInput {
    fn read(&mut self, out: &mut [u8]) -> io::Result<usize> {
        if out.is_empty() {
            return Ok(0);
        }
        if !self.seekable {
            // A byte at a time, up to a newline.
            let mut n = 0;
            while n < out.len() {
                match self.file.read(&mut out[n..=n]) {
                    Ok(0) => break,
                    Ok(_) => {
                        n += 1;
                        if out[n - 1] == b'\n' {
                            break;
                        }
                    }
                    Err(err) if err.kind() == io::ErrorKind::Interrupted && n > 0 => break,
                    Err(err) => return Err(err),
                }
            }
            return Ok(n);
        }
        if !self.by_line {
            return self.file.read(out);
        }
        let len = out.len().min(LINE_BLOCK);
        let n = self.file.read(&mut out[..len])?;
        if let Some(end) = out[..n].iter().position(|&b| b == b'\n') {
            let extra = n - (end + 1);
            if extra > 0 {
                self.file.seek(SeekFrom::Current(-(extra as i64)))?;
            }
            return Ok(end + 1);
        }
        Ok(n)
    }
}

impl ScriptInput for StdinInput {
    fn sync(&mut self, unread: usize) {
        self.synced = None;
        if !self.seekable || unread == 0 {
            return;
        }
        if let Ok(at) = self.file.seek(SeekFrom::Current(-(unread as i64))) {
            self.synced = Some((at, unread as u64));
        }
    }

    fn resume(&mut self) -> bool {
        use std::os::unix::fs::MetadataExt;
        let id = self
            .file
            .metadata()
            .ok()
            .map(|meta| (meta.dev(), meta.ino()));
        if id != self.id {
            // Another stdin (exec <file): read it from where it is.
            self.look();
            self.synced = None;
            return false;
        }
        let Some((at, unread)) = self.synced.take() else {
            return true;
        };
        self.file.stream_position().ok() == Some(at)
            && self.file.seek(SeekFrom::Current(unread as i64)).is_ok()
    }
}

/// Is file a program rather than a script, as bash decides: an ELF header, or a NUL before
/// the end of the first line (the second after a `#!` line) in its first 80 bytes.
pub fn is_binary(file: &File) -> bool {
    use std::os::unix::fs::FileExt;
    let mut sample = [0u8; 80];
    // (Read at 0: the file's position is left alone.)
    let Ok(n) = file.read_at(&mut sample, 0) else {
        return false;
    };
    let sample = &sample[..n];
    if sample.starts_with(b"\x7fELF") {
        return true;
    }
    let mut lines = if sample.starts_with(b"#!") { 2 } else { 1 };
    for &byte in sample {
        match byte {
            b'\n' => {
                lines -= 1;
                if lines == 0 {
                    return false;
                }
            }
            0 => return true,
            _ => {}
        }
    }
    false
}

/// Open a script to run, as sh does: at fd 10 or above (close-on-exec), so the script's own
/// redirections of fds 3-9 (`exec 3>file`) don't meet it.  If it can't be opened, says why and
/// gives the status to exit with: 127 if it doesn't exist, else 126 (a directory too).
pub fn open_script(path: &std::path::Path) -> Result<File, i32> {
    let file = File::open(path).and_then(|file| {
        // A directory opens, but can't be read.
        if file.metadata()?.is_dir() {
            Err(io::Error::new(
                io::ErrorKind::IsADirectory,
                "Is a directory",
            ))
        } else {
            Ok(file)
        }
    });
    let file = match file {
        Ok(file) => file,
        Err(err) => {
            errln!(
                "{}: {}: {}",
                crate::shell_name(),
                path.display(),
                crate::error_reason(&err)
            );
            return Err(if err.kind() == io::ErrorKind::NotFound {
                127
            } else {
                126
            });
        }
    };
    if is_binary(&file) {
        errln!(
            "{}: {}: cannot execute binary file",
            crate::shell_name(),
            path.display()
        );
        return Err(126);
    }
    let fd = file.into();
    let fd = match Sys::dup_fd_high(fd) {
        Ok(high) => {
            let _ = Sys::close_fd(fd);
            high
        }
        Err(_) => fd,
    };
    // Safety: fd is an open file this function owns.
    Ok(unsafe { File::from_file_desc(fd) })
}
