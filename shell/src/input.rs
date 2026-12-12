//! Where a shell reads its commands from: stdin read as sh reads it, and a script file.

use crate::platform::{FromFileDesc, Platform, Sys};
use std::fs::File;
use std::io::{self, Read, Seek, SeekFrom};
use std::mem::ManuallyDrop;

/// Standard input as a script, read the way sh reads it so that a command in the script that
/// reads stdin gets the rest of the script (`echo 'read x; echo $x' ; echo hi) | sh` prints
/// hi): each read returns at most one line.  A file is read in blocks and the file offset is
/// moved back to the end of the line; a pipe can't be moved back, so it is read one byte at a
/// time.
pub struct StdinInput {
    /// ManuallyDrop: stdin stays open when this goes away.
    file: ManuallyDrop<File>,
    seekable: bool,
}

impl StdinInput {
    pub fn new() -> Self {
        use std::os::fd::FromRawFd;
        // Safety: fd 0 is stdin; it is never closed through this File (ManuallyDrop).
        let mut file = ManuallyDrop::new(unsafe { File::from_raw_fd(0) });
        let seekable = file.stream_position().is_ok();
        Self { file, seekable }
    }
}

impl Default for StdinInput {
    fn default() -> Self {
        Self::new()
    }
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
        let n = self.file.read(out)?;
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
