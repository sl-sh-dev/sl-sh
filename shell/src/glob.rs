use std::path::Path;

use std::ffi::OsString;

/// The paths matching a glob pattern (in the glob crate's syntax: escape a character with
/// glob::Pattern::escape), sorted.  Empty if nothing matches or the pattern is invalid.
pub fn glob_paths(pattern: &str) -> Vec<OsString> {
    // As in sh a wildcard never matches a '/'.  The leading '.' rule is checked by
    // leading_dot_ok, because glob's require_literal_leading_dot drops every name that starts
    // with '.', even for a pattern like `.h*`.
    let options = glob::MatchOptions {
        case_sensitive: true,
        require_literal_separator: true,
        require_literal_leading_dot: false,
    };
    let Ok(paths) = glob::glob_with(pattern, options) else {
        return Vec::new();
    };
    let pat = Path::new(pattern);
    paths
        .filter_map(Result::ok)
        .filter(|path| leading_dot_ok(pat, path))
        .map(|path| {
            // The glob crate drops a leading ./ (sh keeps it).
            if pattern.starts_with("./") {
                Path::new(".").join(path).into_os_string()
            } else {
                path.into_os_string()
            }
        })
        .collect()
}

/// sh's rule for names that start with '.': a wildcard does not match the leading '.', so only a
/// pattern that starts with '.' finds them (`*` skips dotfiles, `.*` finds them).  `.` and `..`
/// are never matched by a wildcard (as in bash 5.2), so `.*` does not include them.
fn leading_dot_ok(pat: &Path, found: &Path) -> bool {
    // The found path has the same parts as the pattern, except that the glob crate drops `.`
    // parts (`./b` comes back as `b`).  So leave out `.` parts of both, and if the found path
    // has fewer parts, a wildcard matched `.` (`.*/b` found `./b`), which sh never does.  Split
    // the text rather than use components(), which drops a trailing `.`.
    let pat = pat.to_string_lossy();
    let found = found.to_string_lossy();
    let parts = |path: &'_ str| {
        path.split('/')
            .filter(|part| !part.is_empty() && *part != ".")
            .map(str::to_string)
            .collect::<Vec<String>>()
    };
    let pat_parts = parts(&pat);
    let found_parts = parts(&found);
    if pat_parts.len() != found_parts.len() {
        return false;
    }
    pat_parts.into_iter().zip(found_parts).all(|(pat, name)| {
        if !pat.contains(['*', '?', '[']) {
            true
        } else if name == "." || name == ".." {
            false
        } else {
            !name.starts_with('.') || pat.starts_with('.')
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;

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
    fn leading_dot() {
        let dir = std::env::temp_dir().join(format!("shell-glob-test-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join(".hidden"), "").unwrap();
        std::fs::write(dir.join("plain"), "").unwrap();
        let d = dir.to_string_lossy();
        assert_eq!(names(format!("{d}/*")), vec!["plain"]);
        assert_eq!(names(format!("{d}/.h*")), vec![".hidden"]);
        assert_eq!(names(format!("{d}/.*")), vec![".hidden"]);
        assert_eq!(names(format!("{d}/[.p]*")), vec!["plain"]);
        // A wildcard directory part does not match `.` (the glob crate drops it from `./x`).
        std::fs::create_dir_all(dir.join(".hd")).unwrap();
        std::fs::create_dir_all(dir.join("sub")).unwrap();
        std::fs::write(dir.join(".hd").join("x"), "").unwrap();
        std::fs::write(dir.join("sub").join("y"), "").unwrap();
        assert_eq!(names(format!("{d}/.*/*")), vec!["x"]);
        assert!(glob_paths(&format!("{d}/.*/plain")).is_empty());
        assert_eq!(glob_paths("./Cargo.tom[l]"), ["./Cargo.toml"]);
        assert_eq!(names(format!("{d}/./*")), vec!["plain", "sub"]);
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
