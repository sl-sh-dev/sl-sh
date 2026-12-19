//! sh patterns (XCU 2.13): matching (for ${x#pattern} and case) and pathname expansion.
//!
//! A pattern is text where `*`, `?` and `[...]` are special and a backslash makes the next
//! character literal (the expander escapes quoted characters this way, see escape).

use std::ffi::{OsStr, OsString};
use std::path::Path;

/// Escape text so every character in it matches itself, in a bracket expression too (a quoted
/// `!`, `^` or `-` there is the character, not negation or a range: `[a"-"c]`).
#[cfg(test)]
pub(crate) fn escape(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    escape_into(&mut out, text);
    out
}

/// Escape text onto the end of out (see escape).
pub(crate) fn escape_into(out: &mut String, text: &str) {
    const SPECIAL: [char; 8] = ['*', '?', '[', ']', '\\', '!', '^', '-'];
    if !text.contains(SPECIAL) {
        out.push_str(text);
        return;
    }
    for ch in text.chars() {
        if SPECIAL.contains(&ch) {
            out.push('\\');
        }
        out.push(ch);
    }
}

/// True if pattern has an unescaped `*`, `?` or `[` (so it may match more than itself: a `[`
/// does only if a `]` closes it, see has_special).  Quick, for one piece of a word at a time.
pub(crate) fn may_be_special(pattern: &str) -> bool {
    let mut chars = pattern.chars();
    while let Some(ch) = chars.next() {
        match ch {
            '\\' => {
                chars.next();
            }
            '*' | '?' | '[' => return true,
            _ => {}
        }
    }
    false
}

/// True if pattern can match more than itself: it has an unescaped `*`, `?`, or a bracket
/// expression.  A `[` with no `]` to close it is just a character, so the command `[` (and
/// `echo a[`) is not a pattern and reads no directory.
pub(crate) fn has_special(pattern: &str) -> bool {
    let mut chars = pattern.char_indices();
    while let Some((i, ch)) = chars.next() {
        match ch {
            '\\' => {
                chars.next();
            }
            '*' | '?' => return true,
            '[' => {
                let rest: Vec<char> = pattern[i..].chars().collect();
                if bracket(&rest, 0, '\0').is_some() {
                    return true;
                }
            }
            _ => {}
        }
    }
    false
}

/// Remove the backslash escapes from a pattern with nothing special in it.
fn unescape(pattern: &str) -> String {
    let mut out = String::with_capacity(pattern.len());
    let mut chars = pattern.chars();
    while let Some(ch) = chars.next() {
        out.push(if ch == '\\' {
            chars.next().unwrap_or('\\')
        } else {
            ch
        });
    }
    out
}

/// Does text match pattern?  `*` matches any characters, including `/`.
pub(crate) fn matches(pattern: &str, text: &str) -> bool {
    if let Some(matched) = matches_simple(pattern, text) {
        return matched;
    }
    let pattern: Vec<char> = pattern.chars().collect();
    let text: Vec<char> = text.chars().collect();
    matches_chars(&pattern, &text)
}

/// matches for the patterns most `case` arms are, without collecting chars: a literal, `*`,
/// `X*`, `*X` or `*X*` with X literal.  None for any other.
fn matches_simple(pattern: &str, text: &str) -> Option<bool> {
    let literal = |part: &str| !part.contains(['*', '?', '[', '\\']);
    if literal(pattern) {
        return Some(pattern == text);
    }
    let (start, rest) = match pattern.strip_prefix('*') {
        Some(rest) => (true, rest),
        None => (false, pattern),
    };
    let (end, part) = match rest.strip_suffix('*') {
        Some(part) => (true, part),
        None => (false, rest),
    };
    if !literal(part) || !(start || end) {
        return None;
    }
    Some(match (start, end) {
        (true, true) => text.contains(part),
        (true, false) => text.ends_with(part),
        _ => text.starts_with(part),
    })
}

/// matches, on chars already collected (for matching one pattern many times).
pub(crate) fn matches_chars(pattern: &[char], text: &[char]) -> bool {
    let (mut p, mut t) = (0, 0);
    // Where to go back to after the last `*`: the pattern after it and the text it took.
    let mut star: Option<(usize, usize)> = None;
    while t < text.len() {
        let step = match pattern.get(p) {
            Some('*') => {
                star = Some((p + 1, t));
                p += 1;
                continue;
            }
            Some('?') => Some(p + 1),
            Some('[') => match bracket(pattern, p, text[t]) {
                Some((true, next)) => Some(next),
                Some((false, _)) => None,
                // No closing ], so the [ is just a character.
                None => (text[t] == '[').then_some(p + 1),
            },
            Some('\\') if p + 1 < pattern.len() => (pattern[p + 1] == text[t]).then_some(p + 2),
            Some(&ch) => (ch == text[t]).then_some(p + 1),
            None => None,
        };
        match (step, star) {
            (Some(next), _) => {
                p = next;
                t += 1;
            }
            (None, Some((after, taken))) => {
                // Let the * take one more character.
                p = after;
                t = taken + 1;
                star = Some((after, taken + 1));
            }
            (None, None) => return false,
        }
    }
    pattern[p..].iter().all(|&ch| ch == '*')
}

/// Match ch against the bracket expression starting at pattern\[start\] (`[`).  Returns
/// whether it matched and the index after the closing `]`, or None if there is no `]`.
fn bracket(pattern: &[char], start: usize, ch: char) -> Option<(bool, usize)> {
    let mut i = start + 1;
    let negate = matches!(pattern.get(i), Some('!' | '^'));
    if negate {
        i += 1;
    }
    let mut matched = false;
    let mut first = true;
    loop {
        let c = *pattern.get(i)?;
        if c == ']' && !first {
            return Some((matched != negate, i + 1));
        }
        first = false;
        if c == '['
            && pattern.get(i + 1) == Some(&':')
            && let Some(len) = pattern[i + 2..].windows(2).position(|w| w == [':', ']'])
        {
            let class: String = pattern[i + 2..i + 2 + len].iter().collect();
            matched |= match class.as_str() {
                "alpha" => ch.is_alphabetic(),
                "digit" => ch.is_ascii_digit(),
                "alnum" => ch.is_alphanumeric(),
                "upper" => ch.is_uppercase(),
                "lower" => ch.is_lowercase(),
                "space" => ch.is_whitespace(),
                "blank" => ch == ' ' || ch == '\t',
                "punct" => ch.is_ascii_punctuation(),
                "xdigit" => ch.is_ascii_hexdigit(),
                "cntrl" => ch.is_control(),
                "print" => !ch.is_control(),
                "graph" => !ch.is_control() && !ch.is_whitespace(),
                _ => false,
            };
            i += len + 4;
            continue;
        }
        let (low, next) = element(pattern, i);
        if pattern.get(next) == Some(&'-') && pattern.get(next + 1).is_some_and(|&c| c != ']') {
            let (high, after) = element(pattern, next + 1);
            matched |= low <= ch && ch <= high;
            i = after;
        } else {
            matched |= low == ch;
            i = next;
        }
    }
}

/// One char of a bracket expression at pattern\[i\]: a char, `\x`, or a collating symbol
/// `[.x.]` or equivalence class `[=x=]` of one char (in the C locale, each is just x).
/// Returns it and the index after it.
fn element(pattern: &[char], i: usize) -> (char, usize) {
    match pattern[i..] {
        ['[', open @ ('.' | '='), x, close, ']', ..] if close == open => (x, i + 5),
        ['\\', x, ..] => (x, i + 2),
        [c, ..] => (c, i + 1),
        [] => ('\0', i + 1),
    }
}

/// The paths matching a pattern, sorted (pathname expansion, 2.13.3).  Empty if nothing
/// matches.  A wildcard never matches `/`, or a `.` at the start of a name unless the pattern
/// part starts with `.` (and never `.` or `..`).  The path keeps the pattern's slashes (`*/`
/// gives `dir/`).  A name that isn't UTF-8 is matched with U+FFFD for its bad bytes, and comes
/// back as it is.
pub fn glob_paths(pattern: &str) -> Vec<OsString> {
    let parts: Vec<&str> = pattern.split('/').collect();
    let mut paths = vec![OsString::new()];
    // Text was added after the names read from a directory: the paths may not exist.
    let mut unchecked = true;
    for (i, part) in parts.iter().enumerate() {
        if i > 0 {
            paths.iter_mut().for_each(|path| path.push("/"));
        }
        if part.is_empty() {
            continue;
        }
        if !has_special(part) {
            let part = unescape(part);
            paths.iter_mut().for_each(|path| path.push(&part));
            unchecked = true;
            continue;
        }
        unchecked = false;
        let mut next = Vec::new();
        for path in &paths {
            let dir = if path.is_empty() {
                OsStr::new(".")
            } else {
                path.as_os_str()
            };
            let Ok(entries) = std::fs::read_dir(dir) else {
                continue;
            };
            let mut names: Vec<OsString> = entries
                .filter_map(|entry| Some(entry.ok()?.file_name()))
                .filter(|name| {
                    let name = name.to_string_lossy();
                    (!name.starts_with('.') || part.starts_with('.') || part.starts_with("\\."))
                        && matches(part, &name)
                })
                .collect();
            names.sort();
            next.extend(names.into_iter().map(|name| {
                let mut found = path.clone();
                found.push(name);
                found
            }));
        }
        paths = next;
        if paths.is_empty() {
            return Vec::new();
        }
    }
    // Literal parts after the last wildcard have to exist, and a trailing / needs a directory.
    // (Names read from a directory exist, even where it can't be searched to stat them.)
    let dir_only = pattern.ends_with('/');
    paths.retain(|path| {
        let path = Path::new(path);
        if dir_only {
            path.is_dir()
        } else {
            !unchecked || path.symlink_metadata().is_ok()
        }
    });
    paths.sort();
    paths
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn matching() {
        for (pattern, text) in [
            ("*", ""),
            ("*", "a/b"),
            ("a*b", "axxb"),
            ("a**", "aXXb"),
            ("a?c", "abc"),
            ("[abc]x", "bx"),
            ("[!a]x", "bx"),
            ("[^a]x", "bx"),
            ("[a-c]", "b"),
            ("[]x]", "]"),
            ("[[:alpha:]]1", "q1"),
            ("[[.a.]]", "a"),
            ("[[=a=]]", "a"),
            ("[[.0.]-[.2.]]", "1"),
            ("[x[.-.]]", "-"),
            ("a\\*", "a*"),
            ("a[", "a["),
            ("*.tar.gz", "x.tar.gz"),
        ] {
            assert!(matches(pattern, text), "{pattern} should match {text}");
        }
        for (pattern, text) in [
            ("a*b", "axxc"),
            ("[!a]x", "ax"),
            ("a\\*", "ab"),
            ("?", ""),
            ("[[:digit:]]", "a"),
        ] {
            assert!(!matches(pattern, text), "{pattern} should not match {text}");
        }
        assert_eq!(escape("a*[b]?\\"), "a\\*\\[b\\]\\?\\\\");
        assert!(matches(&escape("a*[b]"), "a*[b]"));
    }

    fn names(pattern: String) -> Vec<String> {
        glob_paths(&pattern)
            .iter()
            .map(|p| {
                Path::new(p)
                    .file_name()
                    .unwrap()
                    .to_string_lossy()
                    .to_string()
            })
            .collect()
    }

    #[test]
    fn paths() {
        let dir = std::env::temp_dir().join(format!("shell-glob-test-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join(".hidden"), "").unwrap();
        std::fs::write(dir.join("plain"), "").unwrap();
        let d = dir.to_string_lossy();
        assert_eq!(names(format!("{d}/*")), vec!["plain"]);
        assert_eq!(names(format!("{d}/.h*")), vec![".hidden"]);
        assert_eq!(names(format!("{d}/.*")), vec![".hidden"]);
        assert_eq!(names(format!("{d}/[.p]*")), vec!["plain"]);
        std::fs::create_dir_all(dir.join(".hd")).unwrap();
        std::fs::create_dir_all(dir.join("sub")).unwrap();
        std::fs::write(dir.join(".hd").join("x"), "").unwrap();
        std::fs::write(dir.join("sub").join("y"), "").unwrap();
        assert_eq!(names(format!("{d}/.*/*")), vec!["x"]);
        assert!(glob_paths(&format!("{d}/.*/plain")).is_empty());
        assert_eq!(names(format!("{d}/./*")), vec!["plain", "sub"]);
        assert_eq!(
            glob_paths(&format!("{d}/s*/")),
            [OsString::from(format!("{d}/sub/"))]
        );
        assert_eq!(
            glob_paths(&format!("{d}//s*")),
            [OsString::from(format!("{d}//sub"))]
        );
        assert_eq!(glob_paths("./Cargo.tom[l]"), ["./Cargo.toml"]);
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
