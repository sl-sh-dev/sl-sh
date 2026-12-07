use std::path::{Path, PathBuf};

pub enum GlobOutput {
    Arg(PathBuf),
    Args(Vec<PathBuf>),
}

pub fn expand_glob(pat: impl Into<PathBuf>) -> GlobOutput {
    let pat: PathBuf = pat.into();
    let mut files = Vec::new();
    // As in sh a wildcard never matches a '/'.  The leading '.' rule is checked by
    // leading_dot_ok, because glob's require_literal_leading_dot drops every name that starts
    // with '.', even for a pattern like `.h*`.
    let options = glob::MatchOptions {
        case_sensitive: true,
        require_literal_separator: true,
        require_literal_leading_dot: false,
    };
    if let Ok(paths) = glob::glob_with(&pat.to_string_lossy(), options) {
        for p in paths {
            match p {
                Ok(p) => {
                    if leading_dot_ok(&pat, &p) {
                        files.push(p);
                    }
                }
                Err(err) => {
                    eprintln!("glob error while iterating {}, {}", pat.display(), err);
                }
            }
        }
        if files.is_empty() {
            // Got nothing so fall back on pattern.
            if pat.to_str().unwrap_or("").contains('\\') {
                GlobOutput::Arg(remove_escapes(pat.to_str().unwrap_or("")).into())
            } else {
                GlobOutput::Arg(pat)
            }
        } else if pat.starts_with("./") {
            GlobOutput::Args(
                files
                    .iter()
                    .cloned()
                    .map(|f| {
                        let mut nf = PathBuf::new();
                        nf.push("./");
                        nf.push(f);
                        nf
                    })
                    .collect(),
            )
        } else {
            GlobOutput::Args(files)
        }
    } else if pat.to_str().unwrap_or("").contains('\\') {
        GlobOutput::Arg(remove_escapes(pat.to_str().unwrap_or("")).into())
    } else {
        GlobOutput::Arg(pat)
    }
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

fn remove_escapes(pat: &str) -> String {
    let mut ret = String::new();
    let mut last_esc = false;
    for ch in pat.chars() {
        match ch {
            '\\' if last_esc => {
                ret.push('\\');
                last_esc = false;
            }
            '\\' => last_esc = true,
            '*' if last_esc => {
                ret.push('*');
                last_esc = false;
            }
            '?' if last_esc => {
                ret.push('?');
                last_esc = false;
            }
            '[' if last_esc => {
                ret.push('[');
                last_esc = false;
            }
            ']' if last_esc => {
                ret.push(']');
                last_esc = false;
            }
            _ => {
                if last_esc {
                    ret.push('\\');
                }
                ret.push(ch);
                last_esc = false;
            }
        }
    }
    ret
}

#[cfg(test)]
mod tests {
    use super::*;

    fn names(out: GlobOutput) -> Vec<String> {
        let paths = match out {
            GlobOutput::Arg(p) => vec![p],
            GlobOutput::Args(ps) => ps,
        };
        paths
            .iter()
            .map(|p| p.file_name().unwrap().to_string_lossy().to_string())
            .collect()
    }

    #[test]
    fn leading_dot() {
        let dir = std::env::temp_dir().join(format!("shell-glob-test-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join(".hidden"), "").unwrap();
        std::fs::write(dir.join("plain"), "").unwrap();
        let d = dir.to_string_lossy();
        assert_eq!(names(expand_glob(format!("{d}/*"))), vec!["plain"]);
        assert_eq!(names(expand_glob(format!("{d}/.h*"))), vec![".hidden"]);
        assert_eq!(names(expand_glob(format!("{d}/.*"))), vec![".hidden"]);
        assert_eq!(names(expand_glob(format!("{d}/[.p]*"))), vec!["plain"]);
        // A wildcard directory part does not match `.` (the glob crate drops it from `./x`).
        std::fs::create_dir_all(dir.join(".hd")).unwrap();
        std::fs::create_dir_all(dir.join("sub")).unwrap();
        std::fs::write(dir.join(".hd").join("x"), "").unwrap();
        std::fs::write(dir.join("sub").join("y"), "").unwrap();
        assert_eq!(names(expand_glob(format!("{d}/.*/*"))), vec!["x"]);
        assert_eq!(names(expand_glob(format!("{d}/.*/plain"))), vec!["plain"]);
        assert!(matches!(
            expand_glob(format!("{d}/.*/plain")),
            GlobOutput::Arg(_)
        ));
        assert_eq!(names(expand_glob(format!("{d}/./*"))), vec!["plain", "sub"]);
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
