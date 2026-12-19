//! The `echo` and `printf` built-ins, as dash has them (POSIX printf; XSI echo).

use std::ffi::{CString, OsString};
use std::os::unix::ffi::OsStrExt;

use nix::libc;

/// echo [-n] [arg ...], as dash: the arguments separated by spaces, then a newline (not with
/// -n, which is the only option).  Backslash escapes are always done: \a \b \c (no more
/// output) \f \n \r \t \v \\ and \0nnn (octal).
pub(crate) fn echo(args: &[OsString]) -> i32 {
    let (newline, args) = match args.first() {
        Some(first) if first == "-n" => (false, &args[1..]),
        _ => (true, args),
    };
    let mut out = Vec::new();
    let mut stopped = false;
    for (i, arg) in args.iter().enumerate() {
        if i > 0 {
            out.push(b' ');
        }
        if escapes(arg.as_bytes(), true, &mut out) {
            stopped = true;
            break;
        }
    }
    if newline && !stopped {
        out.push(b'\n');
    }
    write_out(&out)
}

/// Write bytes to standard output (see write_stdout): 1 if that fails (run_builtin says why).
fn write_out(bytes: &[u8]) -> i32 {
    crate::write_stdout(bytes);
    if crate::write_failed() { 1 } else { 0 }
}

/// Do the backslash escapes of text (echo's, or printf's %b with zero_octal; else a printf
/// format's), adding the result to out.  An octal number is \ and one to three digits; with
/// zero_octal also \0 and up to three more (as dash).  Returns true at \c (echo, %b): nothing
/// more is to be written.
fn escapes(text: &[u8], zero_octal: bool, out: &mut Vec<u8>) -> bool {
    let mut i = 0;
    while i < text.len() {
        let byte = text[i];
        i += 1;
        if byte != b'\\' || i == text.len() {
            out.push(byte);
            continue;
        }
        let esc = text[i];
        i += 1;
        let simple = match esc {
            b'a' => Some(7),
            b'b' => Some(8),
            b'f' => Some(12),
            b'n' => Some(b'\n'),
            b'r' => Some(b'\r'),
            b't' => Some(b'\t'),
            b'v' => Some(11),
            b'\\' => Some(b'\\'),
            _ => None,
        };
        if let Some(simple) = simple {
            out.push(simple);
            continue;
        }
        match esc {
            b'c' if zero_octal => return true,
            b'0'..=b'7' => {
                let mut value = u32::from(esc - b'0');
                let max = if zero_octal && esc == b'0' { 3 } else { 2 };
                for _ in 0..max {
                    match text.get(i) {
                        Some(&digit @ b'0'..=b'7') => {
                            value = value * 8 + u32::from(digit - b'0');
                            i += 1;
                        }
                        _ => break,
                    }
                }
                out.push(value as u8);
            }
            _ => {
                out.push(b'\\');
                out.push(esc);
            }
        }
    }
    false
}

/// printf format [argument ...], as POSIX says: the format is used again while arguments are
/// left.  Conversions: %d %i %o %u %x %X %f %F %e %E %g %G %a %A %c %s %b %%, with flags
/// (`-+ #0`), a width and a precision (either can be `*`).  A missing argument is an empty
/// string or 0; a number argument may be 'c (the char's code).  Status 1 if an argument wasn't
/// a whole number (it is used as far as it goes).
pub(crate) fn printf(args: &[OsString]) -> i32 {
    let args = match args.first() {
        Some(first) if first == "--" => &args[1..],
        // No options (dash): a format starting with - needs a -- before it.
        Some(first) if first.len() > 1 && first.as_bytes()[0] == b'-' => {
            let option = String::from_utf8_lossy(&first.as_bytes()[..2]).into_owned();
            crate::builtins::builtin_error("printf", format!("{option}: invalid option"));
            return 2;
        }
        _ => args,
    };
    let Some(format) = args.first() else {
        crate::builtins::builtin_error("printf", "usage: printf format [arguments]");
        return 2;
    };
    let format = format.as_bytes();
    let mut operands = Operands {
        args: &args[1..],
        next: 0,
        status: 0,
    };
    let mut out = Vec::new();
    loop {
        let start = operands.next;
        match format_once(format, &mut operands, &mut out) {
            Ok(true) => break,
            Ok(false) => {}
            Err(err) => {
                let _ = write_out(&out);
                crate::builtins::builtin_error("printf", err);
                return 2;
            }
        }
        // Again while arguments are left, if this pass used some.
        if operands.next >= operands.args.len() || operands.next == start {
            break;
        }
    }
    let status = write_out(&out);
    if status != 0 { status } else { operands.status }
}

/// The arguments of printf, taken one at a time.
struct Operands<'a> {
    args: &'a [OsString],
    next: usize,
    status: i32,
}

impl Operands<'_> {
    fn text(&mut self) -> &[u8] {
        let arg = self
            .args
            .get(self.next)
            .map_or(&b""[..], |arg| arg.as_bytes());
        self.next += 1;
        arg
    }

    /// A number argument: an integer (decimal, 0x hex, 0 octal, with a sign), or 'c for c's
    /// code; for an unsigned conversion (%u %o %x), as strtoumax gives it (-1 is the largest),
    /// as an i64's bits.  An argument that isn't all a number is an error (status 1) but what
    /// it starts with is used; one out of range is the nearest value, also an error.
    fn integer(&mut self, unsigned: bool) -> i64 {
        let raw = self.text();
        if let Some(code) = quoted_char(raw) {
            return code;
        }
        let text = String::from_utf8_lossy(raw).into_owned();
        if text.is_empty() {
            return 0;
        }
        let trimmed = text.trim_start();
        let (negative, digits) = match trimmed.as_bytes().first() {
            Some(b'-') => (true, &trimmed[1..]),
            Some(b'+') => (false, &trimmed[1..]),
            _ => (false, trimmed),
        };
        let (radix, digits) = if let Some(hex) = digits
            .strip_prefix("0x")
            .or_else(|| digits.strip_prefix("0X"))
        {
            (16, hex)
        } else if digits.len() > 1 && digits.starts_with('0') {
            (8, &digits[1..])
        } else {
            (10, digits)
        };
        let end = digits
            .find(|ch: char| !ch.is_digit(radix))
            .unwrap_or(digits.len());
        // The magnitude, or None if it is too big for any 64-bit value.
        let magnitude = if end == 0 {
            Some(0)
        } else {
            u64::from_str_radix(&digits[..end], radix).ok()
        };
        if end == 0 || end < digits.len() {
            let what = if end == 0 && !digits.is_empty() || trimmed.is_empty() {
                "invalid number"
            } else {
                "not completely converted"
            };
            crate::builtins::builtin_error("printf", format!("{text}: {what}"));
            self.status = 1;
        }
        let value = match (magnitude, unsigned, negative) {
            (Some(n), true, false) => Some(n as i64),
            (Some(n), true, true) => Some(n.wrapping_neg() as i64),
            (Some(n), false, false) => i64::try_from(n).ok(),
            (Some(n), false, true) => 0i64.checked_sub_unsigned(n),
            (None, ..) => None,
        };
        value.unwrap_or_else(|| {
            crate::builtins::builtin_error("printf", format!("{text}: Result too large"));
            self.status = 1;
            match (unsigned, negative) {
                (true, _) => -1,
                (false, false) => i64::MAX,
                (false, true) => i64::MIN,
            }
        })
    }

    /// A floating point argument (or 'c).
    fn float(&mut self) -> f64 {
        let raw = self.text();
        if let Some(code) = quoted_char(raw) {
            return code as f64;
        }
        let text = String::from_utf8_lossy(raw).into_owned();
        if text.is_empty() {
            return 0.0;
        }
        let c_text = CString::new(text.clone()).unwrap_or_default();
        let mut end: *mut libc::c_char = std::ptr::null_mut();
        nix::errno::Errno::clear();
        // Safety: c_text is a valid C string; end points into it.
        let value = unsafe { libc::strtod(c_text.as_ptr(), &mut end) };
        if nix::errno::Errno::last() == nix::errno::Errno::ERANGE {
            crate::builtins::builtin_error("printf", format!("{text}: Result too large"));
            self.status = 1;
        }
        let used = end as usize - c_text.as_ptr() as usize;
        if used < text.len() {
            let what = if used == 0 {
                "invalid number"
            } else {
                "not completely converted"
            };
            crate::builtins::builtin_error("printf", format!("{text}: {what}"));
            self.status = 1;
        }
        value
    }
}

/// A number argument written 'c (or "c): the code of its first byte, as dash.
fn quoted_char(arg: &[u8]) -> Option<i64> {
    match arg {
        [b'\'' | b'"', rest @ ..] => Some(rest.first().map_or(0, |&b| i64::from(b))),
        _ => None,
    }
}

/// Use the format once, adding to out.  Returns true if output is to stop (%b's \c).
fn format_once(format: &[u8], operands: &mut Operands, out: &mut Vec<u8>) -> Result<bool, String> {
    let mut i = 0;
    while i < format.len() {
        let byte = format[i];
        if byte == b'\\' {
            // One escape, as in escapes() (a format's octal is \nnn).
            let mut end = i + 2;
            if format.get(i + 1).is_some_and(|b| (b'0'..=b'7').contains(b)) {
                while end < format.len() && end < i + 4 && (b'0'..=b'7').contains(&format[end]) {
                    end += 1;
                }
            }
            let end = end.min(format.len());
            escapes(&format[i..end], false, out);
            i = end;
            continue;
        }
        if byte != b'%' {
            out.push(byte);
            i += 1;
            continue;
        }
        // %[flags][width][.precision]conversion
        let start = i;
        i += 1;
        if format.get(i) == Some(&b'%') {
            out.push(b'%');
            i += 1;
            continue;
        }
        let mut spec = String::from("%");
        while let Some(&flag @ (b'-' | b'+' | b' ' | b'#' | b'0')) = format.get(i) {
            spec.push(flag as char);
            i += 1;
        }
        // A width or precision: digits, or * for the next argument (an int: a value out of its
        // range is an error, as bash, and no width).
        let number = |i: &mut usize, operands: &mut Operands| -> Result<Option<i32>, String> {
            if format.get(*i) == Some(&b'*') {
                *i += 1;
                let value = operands.integer(false);
                return Ok(i32::try_from(value).ok().or_else(|| {
                    crate::builtins::builtin_error("printf", format!("{value}: Result too large"));
                    operands.status = 1;
                    None
                }));
            }
            let from = *i;
            while format.get(*i).is_some_and(u8::is_ascii_digit) {
                *i += 1;
            }
            if from == *i {
                return Ok(None);
            }
            let digits = String::from_utf8_lossy(&format[from..*i]).into_owned();
            digits
                .parse::<i32>()
                .map(Some)
                .map_err(|_| format!("{digits}: Result too large"))
        };
        // (The largest width and precision asked for: see MAX_FIELD.)
        let (mut widest, mut most_digits) = (0, 0);
        if let Some(width) = number(&mut i, operands)? {
            spec.push_str(&width.to_string());
            widest = width.unsigned_abs();
        }
        if format.get(i) == Some(&b'.') {
            i += 1;
            match number(&mut i, operands)? {
                // A negative precision is as if there were none.
                Some(precision) if precision < 0 => {}
                Some(precision) => {
                    spec.push_str(&format!(".{precision}"));
                    most_digits = precision.unsigned_abs();
                }
                None => spec.push('.'),
            }
        }
        // Length modifiers (as in C) mean nothing here.
        while matches!(format.get(i), Some(b'h' | b'l' | b'L' | b'j' | b'z' | b't')) {
            i += 1;
        }
        let Some(&conversion) = format.get(i) else {
            return Err(format!(
                "{}: invalid conversion specification",
                String::from_utf8_lossy(&format[start..])
            ));
        };
        // The directive, for an error: up to the conversion if it is a letter.
        let directive = String::from_utf8_lossy(
            &format[start..i + usize::from(conversion.is_ascii_alphanumeric())],
        )
        .into_owned();
        i += 1;
        // A field is made in memory: one too wide is an error, not gigabytes (or an abort when
        // they can't be had; I10).  A precision makes a number that long, but only cuts text.
        let numeric = !matches!(conversion, b'c' | b's' | b'b');
        let field = if numeric {
            widest.max(most_digits)
        } else {
            widest
        };
        if field > MAX_FIELD {
            return Err(format!(
                "{directive}: field too wide (more than {MAX_FIELD})"
            ));
        }
        match conversion {
            b'd' | b'i' => {
                let value = operands.integer(false);
                out.extend(c_format(&format!("{spec}lld"), Arg::Int(value))?);
            }
            b'o' | b'u' | b'x' | b'X' => {
                let value = operands.integer(true);
                let spec = format!("{spec}ll{}", conversion as char);
                out.extend(c_format(&spec, Arg::Int(value))?);
            }
            b'f' | b'F' | b'e' | b'E' | b'g' | b'G' | b'a' | b'A' => {
                let value = operands.float();
                let spec = format!("{spec}{}", conversion as char);
                out.extend(c_format(&spec, Arg::Float(value))?);
            }
            b'c' => {
                // An empty argument is a NUL byte (as C's %c of '\0').
                let first = vec![operands.text().first().copied().unwrap_or(0)];
                out.extend(pad(&spec, &first, true));
            }
            b's' => {
                let text = operands.text().to_vec();
                out.extend(pad(&spec, &text, true));
            }
            b'b' => {
                let text = operands.text().to_vec();
                let mut expanded = Vec::new();
                let stop = escapes(&text, true, &mut expanded);
                out.extend(pad(&spec, &expanded, false));
                if stop {
                    return Ok(true);
                }
            }
            _ => {
                return Err(format!("{directive}: invalid conversion specification"));
            }
        }
    }
    Ok(false)
}

enum Arg {
    Int(i64),
    Float(f64),
}

/// Does the C library's printf pad `%02s` with zeros (see pad)?  Asked once.
fn libc_pads_text_with_zeros() -> bool {
    static ZEROS: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ZEROS.get_or_init(|| {
        let mut buf = [0u8; 8];
        // Safety: buf has 8 bytes; the format has one %s, given a NUL-terminated string.
        let len = unsafe {
            libc::snprintf(
                buf.as_mut_ptr().cast(),
                buf.len(),
                c"%02s".as_ptr(),
                c"a".as_ptr(),
            )
        };
        len == 2 && buf[0] == b'0'
    })
}

/// The widest field (width, or a number's precision) printf makes: 64 MiB.
const MAX_FIELD: u32 = 1 << 26;

/// One number formatted by C's snprintf with spec (`%-08.3lld`), so every flag works as in C.
fn c_format(spec: &str, arg: Arg) -> Result<Vec<u8>, String> {
    let Ok(c_spec) = CString::new(spec) else {
        return Ok(Vec::new());
    };
    let spec = c_spec;
    let mut buf = vec![0u8; 512];
    loop {
        // Safety: buf has buf.len() bytes; spec has exactly one conversion, of arg's type.
        let len = unsafe {
            match arg {
                Arg::Int(value) => libc::snprintf(
                    buf.as_mut_ptr().cast(),
                    buf.len(),
                    spec.as_ptr(),
                    value as libc::c_longlong,
                ),
                Arg::Float(value) => libc::snprintf(
                    buf.as_mut_ptr().cast(),
                    buf.len(),
                    spec.as_ptr(),
                    value as libc::c_double,
                ),
            }
        };
        let Ok(len) = usize::try_from(len) else {
            let err = std::io::Error::last_os_error();
            return Err(format!(
                "{}: {}",
                spec.to_string_lossy(),
                crate::error_reason(&err)
            ));
        };
        if len < buf.len() {
            buf.truncate(len);
            return Ok(buf);
        }
        buf.resize(len + 1, 0);
    }
}

/// Text in a field as %s does it: cut to the precision, then padded to the width (on the left,
/// or on the right with the - flag).  Counted in bytes, as C does.  With zeros, the 0 flag pads
/// as the system's printf(3) does for %s (C leaves it undefined; L20): with zeros on macOS and
/// the BSDs, spaces with glibc, as bash and dash do there.
fn pad(spec: &str, text: &[u8], zeros: bool) -> Vec<u8> {
    let body = &spec[1..];
    let digits = body.trim_start_matches(['-', '+', ' ', '#', '0']);
    let flags = &body[..body.len() - digits.len()];
    let left = flags.contains('-');
    let (width, precision) = match digits.split_once('.') {
        Some((width, precision)) => (width, Some(precision)),
        None => (digits, None),
    };
    // A * width may be negative: that is the - flag.
    let width: i64 = width.parse().unwrap_or(0);
    let left = left || width < 0;
    let width = width.unsigned_abs() as usize;
    let text = match precision.map(|p| p.parse::<i64>().unwrap_or(0)) {
        Some(precision) if precision >= 0 => &text[..text.len().min(precision as usize)],
        _ => text,
    };
    let fill = width.saturating_sub(text.len());
    let mut field = Vec::with_capacity(text.len() + fill);
    if !left {
        let with = if zeros && flags.contains('0') && libc_pads_text_with_zeros() {
            b'0'
        } else {
            b' '
        };
        field.extend(std::iter::repeat_n(with, fill));
    }
    field.extend_from_slice(text);
    if left {
        field.extend(std::iter::repeat_n(b' ', fill));
    }
    field
}

#[cfg(test)]
mod tests {
    use super::*;

    fn run(format: &str, args: &[&str]) -> String {
        let args: Vec<&str> = std::iter::once(format)
            .chain(args.iter().copied())
            .collect();
        let args: Vec<OsString> = args.iter().map(OsString::from).collect();
        let format = args[0].as_bytes();
        let mut operands = Operands {
            args: &args[1..],
            next: 0,
            status: 0,
        };
        let mut out = Vec::new();
        loop {
            let start = operands.next;
            if format_once(format, &mut operands, &mut out).unwrap() {
                break;
            }
            if operands.next >= operands.args.len() || operands.next == start {
                break;
            }
        }
        String::from_utf8(out).unwrap()
    }

    #[test]
    fn formats() {
        assert_eq!(run("%s-%d\\n", &["a", "1", "b", "2"]), "a-1\nb-2\n");
        assert_eq!(
            run("[%5s][%-5s][%.2s]", &["ab", "cd", "efg"]),
            "[   ab][cd   ][ef]"
        );
        assert_eq!(
            run("%05d %x %o %X %u", &["42", "255", "8", "255", "7"]),
            "00042 ff 10 FF 7"
        );
        assert_eq!(
            run("%.2f %e %g", &["3.14159", "1000", "0.5"]),
            "3.14 1.000000e+03 0.5"
        );
        assert_eq!(run("%d %d", &["'A", "0x10"]), "65 16");
        assert_eq!(run("%*d|%-*d|", &["4", "7", "3", "8"]), "   7|8  |");
        assert_eq!(run("%b|", &["a\\tb\\0101"]), "a\tbA|");
        assert_eq!(run("%b%s", &["x\\cy", "z"]), "x");
        assert_eq!(run("\\101\\x%%", &[]), "A\\x%");
        assert_eq!(
            run("%b|%b|%b|%b", &["\\141", "\\0141", "\\558", "\\1419"]),
            "a|a|-8|a9"
        );
        assert_eq!(run("\\0141", &[]), "\u{c}1");
        assert_eq!(
            run("%u %d", &["18446744073709551615", "-5"]),
            "18446744073709551615 -5"
        );
        assert_eq!(run("%d", &["18446744073709551615"]), "9223372036854775807");
        assert_eq!(run("%u", &["-18446744073709551615"]), "1");
        assert_eq!(
            run("%d", &["-18446744073709551616"]),
            "-9223372036854775808"
        );
        assert_eq!(run("%s %s|", &["a"]), "a |");
        assert_eq!(run("%c%c", &["hello", ""]), "h\0");
        assert_eq!(run("%+d % d", &["5", "5"]), "+5  5");
    }

    #[test]
    fn echo_escapes() {
        let mut out = Vec::new();
        assert!(!escapes(b"a\\tb\\0101\\\\", true, &mut out));
        assert_eq!(out, b"a\tbA\\");
        let mut out = Vec::new();
        assert!(escapes(b"x\\cy", true, &mut out));
        assert_eq!(out, b"x");
    }
}
