//! The modes of the umask built-in: an octal number, or a symbolic mode as chmod takes
//! (POSIX umask and chmod), applied to the permissions the mask lets files have.

use std::io;

pub(crate) use nix::libc::mode_t;

/// The new mask for `umask text` when the mask is `current`: an octal number (up to 7777), or
/// a symbolic mode (`u=rwx,g+w,o-rwx`) applied to the permissions the mask allows, as chmod
/// applies one to a file's mode.
pub(crate) fn parse_umask(current: mode_t, text: &str) -> Result<mode_t, String> {
    if text.starts_with(|ch: char| ch.is_ascii_digit()) {
        return mode_t::from_str_radix(text, 8)
            .ok()
            .filter(|mask| *mask <= 0o7777)
            .ok_or_else(|| format!("{text}: octal number out of range"));
    }
    let invalid = |ch: Option<char>| match ch {
        Some(ch) => format!("`{ch}': invalid symbolic mode operator"),
        None => format!("{text}: invalid symbolic mode"),
    };
    let original = !current & 0o777;
    let mut perms = original;
    for clause in text.split(',') {
        let mut chars = clause.chars().peekable();
        // The who list: none is all.
        let mut who = 0;
        while let Some(class) = chars.peek().and_then(|ch| class_bits(*ch)) {
            who |= class;
            chars.next();
        }
        if who == 0 {
            who = 0o777;
        }
        // One or more actions: an op and its permissions (rwxX st) or a class to copy (ugo).
        let mut actions = 0;
        while let Some(op) = chars.next() {
            if !matches!(op, '+' | '-' | '=') {
                return Err(invalid(Some(op)));
            }
            actions += 1;
            let mut bits = 0;
            match chars.peek() {
                Some(&class @ ('u' | 'g' | 'o')) => {
                    chars.next();
                    let shift = match class {
                        'u' => 6,
                        'g' => 3,
                        _ => 0,
                    };
                    bits = ((perms >> shift) & 0o7) * 0o111;
                }
                _ => loop {
                    bits |= match chars.peek() {
                        Some('r') => 0o444,
                        Some('w') => 0o222,
                        Some('x') => 0o111,
                        // Search/execute if any class could already (no file is a directory
                        // here).
                        Some('X') if original & 0o111 != 0 => 0o111,
                        Some('X' | 's' | 't') => 0,
                        Some('+' | '-' | '=') | None => break,
                        Some(&ch) => return Err(invalid(Some(ch))),
                    };
                    chars.next();
                },
            }
            let bits = bits & who;
            match op {
                '+' => perms |= bits,
                '-' => perms &= !bits,
                _ => perms = (perms & !who) | bits,
            }
        }
        if actions == 0 {
            return Err(invalid(clause.chars().find(|ch| class_bits(*ch).is_none())));
        }
    }
    Ok(!perms & 0o777)
}

/// The permission bits of a class in a who list (u g o a).
fn class_bits(ch: char) -> Option<mode_t> {
    match ch {
        'u' => Some(0o700),
        'g' => Some(0o070),
        'o' => Some(0o007),
        'a' => Some(0o777),
        _ => None,
    }
}

/// The mask as `umask -S` writes it: the permissions it allows (`u=rwx,g=rx,o=rx`).
pub(crate) fn symbolic(mask: mode_t) -> String {
    let perms = !mask & 0o777;
    ["u", "g", "o"]
        .iter()
        .enumerate()
        .map(|(i, class)| {
            let bits = (perms >> (6 - 3 * i)) & 0o7;
            let mut text = format!("{class}=");
            for (bit, letter) in [(0o4, 'r'), (0o2, 'w'), (0o1, 'x')] {
                if bits & bit != 0 {
                    text.push(letter);
                }
            }
            text
        })
        .collect::<Vec<_>>()
        .join(",")
}

/// If mask_string is a mode string then merge it with umask and set the current umask.
/// If mask_string is an int then treat it as a umask and set the current umask (no merge)).
pub(crate) fn merge_and_set_umask(
    current_umask: mode_t,
    mask_string: &str,
) -> Result<mode_t, io::Error> {
    let mask = parse_umask(current_umask, mask_string).map_err(io::Error::other)?;
    set_umask(mask)?;
    Ok(mask)
}

/// Clears the current umask and returns the previous umask.
pub(crate) fn get_and_clear_umask() -> mode_t {
    // Safety: umask can't fail.
    unsafe { nix::libc::umask(0) }
}

/// Set current umask to umask.
pub(crate) fn set_umask(umask: mode_t) -> Result<(), io::Error> {
    // Safety: umask can't fail.
    unsafe { nix::libc::umask(umask) };
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn umask_modes() {
        // Checked against dash and bash, from a mask of 022.
        for (mode, mask) in [
            ("go+rx", 0o022),
            ("+w", 0o000),
            ("a-rw", 0o666),
            ("g-rw", 0o062),
            ("ug=rw", 0o112),
            ("a=r,ug=rw", 0o113),
            ("a=r,g+w", 0o313),
            ("a=r,a-r", 0o777),
            ("ugo+x", 0o022),
            ("+x", 0o022),
            ("a+rw", 0o000),
            ("a=r", 0o333),
            ("ug+rwx", 0o002),
            ("ug+", 0o022),
            ("o-rwx", 0o027),
            ("u-x,g=r,o+w", 0o130),
            ("a++r", 0o022),
            ("u+r-w", 0o222),
            ("g=u", 0o002),
            ("o=g", 0o022),
            ("a=u,o-w", 0o002),
            ("u=X", 0o622),
            ("a+X", 0o022),
            ("0777", 0o777),
            ("1777", 0o1777),
            ("07777", 0o7777),
            ("0", 0),
        ] {
            assert_eq!(parse_umask(0o022, mode), Ok(mask), "umask {mode}");
        }
        for bad in [
            "glo+rx", "go+nrx", "+n", "a+n", "ar", "+a+r", "+ar+", "8", "77777", "u=rw,", ",u+r",
            "",
        ] {
            assert!(parse_umask(0o022, bad).is_err(), "umask {bad}");
        }
    }

    #[test]
    fn umask_symbolic() {
        assert_eq!(symbolic(0o027), "u=rwx,g=rx,o=");
        assert_eq!(symbolic(0o000), "u=rwx,g=rwx,o=rwx");
        assert_eq!(symbolic(0o777), "u=,g=,o=");
        assert_eq!(symbolic(0o653), "u=x,g=w,o=r");
    }
}
