//! Shell variables: one store, with each variable's value (if set) and whether it is exported
//! or readonly.  Every read of a variable is a lookup here.
//!
//! - **The process environment is only read**, once, to fill the store (on first use).  The
//!   environment of a program the shell runs is built from the exported variables
//!   (environment), and passed to execve.  So nothing here changes the process environment
//!   (no `unsafe` set_var), and `std::env::var` doesn't see what the shell changes: code
//!   outside the shell reads and sets variables with get, get_exported, set_exported and
//!   unset_exported (slosh's `env`, `set-env` and `unset-env`).
//! - **The store is per thread** (like `$LINENO`), so the Lisp built-ins that have no shell
//!   state (`cd`, `expand_tilde`) can still read and set variables, and a forked subshell has
//!   a copy.
//! - **No NUL in a value or name** (sh can't pass one to a program): set refuses one.

use std::cell::RefCell;
use std::collections::HashMap;
use std::ffi::{CString, OsStr, OsString};
use std::os::unix::ffi::OsStrExt;
use std::path::PathBuf;
use std::rc::Rc;

/// One variable.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(crate) struct Var {
    /// None: declared (exported or readonly, or a `local` without a value) but not set.
    pub(crate) value: Option<OsString>,
    /// Exported: in the environment of the programs the shell runs (once it has a value).
    pub(crate) exported: bool,
    pub(crate) readonly: bool,
}

impl Var {
    /// Is this in the environment of the programs the shell runs?
    fn in_environment(&self) -> bool {
        self.exported && self.value.is_some()
    }
}

/// Why a variable couldn't be set.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SetError {
    Readonly,
    /// The value (or name) has a NUL byte.
    Nul,
}

impl std::fmt::Display for SetError {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            SetError::Readonly => write!(f, "readonly variable"),
            SetError::Nul => write!(f, "a value can not contain a NUL byte"),
        }
    }
}

#[derive(Default)]
struct Store {
    vars: HashMap<OsString, Var>,
    /// The environment for exec (see environment), until an exported variable changes.
    environment: Option<Rc<[CString]>>,
    /// How many times $PATH has changed (see path_changes).
    path_changes: u64,
}

impl Store {
    fn from_process() -> Self {
        let vars = std::env::vars_os()
            .map(|(name, value)| {
                let var = Var {
                    value: Some(value),
                    exported: true,
                    readonly: false,
                };
                (name, var)
            })
            .collect();
        Store {
            vars,
            environment: None,
            path_changes: 0,
        }
    }

    /// Replace (or with None remove) a variable, returning the old one.
    fn replace(&mut self, name: &OsStr, var: Option<Var>) -> Option<Var> {
        let new_in_environment = var.as_ref().is_some_and(Var::in_environment);
        let old = match var {
            Some(var) => self.vars.insert(name.to_os_string(), var),
            None => self.vars.remove(name),
        };
        if new_in_environment || old.as_ref().is_some_and(Var::in_environment) {
            self.environment = None;
        }
        if name == "PATH" {
            self.path_changes += 1;
        }
        old
    }
}

thread_local! {
    /// The variables, filled from the process environment on first use (see with).
    static STORE: RefCell<Option<Store>> = const { RefCell::new(None) };
}

/// Run f on the store (filled from the process environment the first time).
fn with<R>(f: impl FnOnce(&mut Store) -> R) -> R {
    STORE.with(|store| f(store.borrow_mut().get_or_insert_with(Store::from_process)))
}

/// How many times $PATH has been set, unset or put back: what hash found is forgotten when
/// this changes, whoever changed it (an assignment, `local`, slosh's set-env).
pub(crate) fn path_changes() -> u64 {
    with(|store| store.path_changes)
}

/// The value of a variable, if it is set.
pub fn get(name: &OsStr) -> Option<OsString> {
    with(|store| store.vars.get(name).and_then(|var| var.value.clone()))
}

/// The value of a variable if it is set and exported (an environment variable).
pub fn get_exported(name: &OsStr) -> Option<OsString> {
    with(|store| {
        store
            .vars
            .get(name)
            .filter(|var| var.exported)
            .and_then(|var| var.value.clone())
    })
}

/// Is the variable set?
pub(crate) fn is_set(name: &OsStr) -> bool {
    with(|store| store.vars.get(name).is_some_and(|var| var.value.is_some()))
}

/// Everything about a variable (None if the shell has never heard of it).
pub(crate) fn var(name: &OsStr) -> Option<Var> {
    with(|store| store.vars.get(name).cloned())
}

/// Make a variable exactly var (None: forget it), as it was saved (see var).
pub(crate) fn put(name: &OsStr, var: Option<Var>) {
    with(|store| store.replace(name, var));
}

/// Set a variable's value (export: export it too; an exported one stays exported).
pub(crate) fn set(name: &OsStr, value: OsString, export: bool) -> Result<(), SetError> {
    if value.as_bytes().contains(&0) || name.as_bytes().contains(&0) {
        return Err(SetError::Nul);
    }
    with(|store| {
        let old = store.vars.get(name);
        if old.is_some_and(|var| var.readonly) {
            return Err(SetError::Readonly);
        }
        let new = Var {
            value: Some(value),
            exported: export || old.is_some_and(|var| var.exported),
            readonly: false,
        };
        store.replace(name, Some(new));
        Ok(())
    })
}

/// Export a variable: now if it is set, else once it is.
pub(crate) fn export(name: &OsStr) {
    with(|store| {
        let mut new = store.vars.get(name).cloned().unwrap_or_default();
        if !new.exported {
            new.exported = true;
            store.replace(name, Some(new));
        }
    })
}

/// Unset a variable (and its export).  Err for a readonly one.
pub(crate) fn unset(name: &OsStr) -> Result<(), SetError> {
    with(|store| {
        if store.vars.get(name).is_some_and(|var| var.readonly) {
            return Err(SetError::Readonly);
        }
        store.replace(name, None);
        Ok(())
    })
}

/// Make a variable readonly.
pub(crate) fn set_readonly(name: &OsStr) {
    with(|store| {
        store.vars.entry(name.to_os_string()).or_default().readonly = true;
    })
}

/// Is the variable readonly?
pub(crate) fn is_readonly(name: &OsStr) -> bool {
    with(|store| store.vars.get(name).is_some_and(|var| var.readonly))
}

/// Is the variable exported (set or not)?
pub(crate) fn is_exported(name: &OsStr) -> bool {
    with(|store| store.vars.get(name).is_some_and(|var| var.exported))
}

/// The variables for which keep is true, sorted by name.
pub(crate) fn sorted(keep: impl Fn(&Var) -> bool) -> Vec<(OsString, Var)> {
    let mut list: Vec<(OsString, Var)> = with(|store| {
        store
            .vars
            .iter()
            .filter(|(_, var)| keep(var))
            .map(|(name, var)| (name.clone(), var.clone()))
            .collect()
    });
    list.sort_by(|a, b| a.0.cmp(&b.0));
    list
}

/// The names of the variables that are set (for completion), in no order.
pub fn set_names() -> Vec<OsString> {
    with(|store| {
        store
            .vars
            .iter()
            .filter(|(_, var)| var.value.is_some())
            .map(|(name, _)| name.clone())
            .collect()
    })
}

/// The environment of a program the shell runs: `NAME=value` for each exported variable that
/// is set, sorted by name.  Kept until an exported variable changes.
pub(crate) fn environment() -> Rc<[CString]> {
    with(|store| {
        if let Some(environment) = &store.environment {
            return environment.clone();
        }
        let mut entries: Vec<(&OsString, &OsString)> = store
            .vars
            .iter()
            .filter(|(_, var)| var.exported)
            .filter_map(|(name, var)| var.value.as_ref().map(|value| (name, value)))
            // A name the environment can't hold (empty, or with a `=`).
            .filter(|(name, _)| !name.is_empty() && !name.as_bytes().contains(&b'='))
            .collect();
        entries.sort();
        let environment: Rc<[CString]> = entries
            .into_iter()
            .filter_map(|(name, value)| {
                let mut entry = Vec::with_capacity(name.len() + value.len() + 1);
                entry.extend_from_slice(name.as_bytes());
                entry.push(b'=');
                entry.extend_from_slice(value.as_bytes());
                CString::new(entry).ok()
            })
            .collect();
        store.environment = Some(environment.clone());
        environment
    })
}

/// The directory for temporary files: `$TMPDIR` if it is an absolute path, else the system's.
pub fn temp_dir() -> PathBuf {
    get(OsStr::new("TMPDIR"))
        .filter(|dir| dir.as_bytes().first() == Some(&b'/'))
        .map(PathBuf::from)
        .unwrap_or_else(std::env::temp_dir)
}

/// Set and export a variable for code outside the shell (slosh's `set-env`, and what it sets
/// at startup: `$UID`, `$HOST`).  An error says why it couldn't be.
pub fn set_exported(name: &str, value: &str) -> Result<(), String> {
    if name.is_empty() || name.contains('=') {
        return Err(format!("{name}: not a valid environment variable name"));
    }
    set(OsStr::new(name), value.into(), true).map_err(|err| format!("{name}: {err}"))
}

/// Unset a variable for code outside the shell (slosh's `unset-env`).
pub fn unset_exported(name: &str) -> Result<(), String> {
    unset(OsStr::new(name)).map_err(|err| format!("{name}: cannot unset: {err}"))
}

#[cfg(test)]
mod tests {
    use super::*;

    // (Each test runs in its own thread, so with its own store.)

    fn os(text: &str) -> &OsStr {
        OsStr::new(text)
    }

    fn in_environment(name: &str) -> Option<String> {
        let prefix = format!("{name}=");
        environment().iter().find_map(|entry| {
            let entry = entry.to_str().unwrap();
            entry.strip_prefix(&prefix).map(str::to_string)
        })
    }

    #[test]
    fn starts_from_the_process_environment() {
        let (name, value) = std::env::vars_os().next().expect("an environment variable");
        assert_eq!(get(&name), Some(value));
        assert!(is_exported(&name));
    }

    #[test]
    fn set_export_and_unset() {
        let name = os("VARS_TEST");
        set(name, "1".into(), false).unwrap();
        assert_eq!(get(name), Some("1".into()));
        assert_eq!(get_exported(name), None);
        assert_eq!(in_environment("VARS_TEST"), None);
        export(name);
        assert_eq!(in_environment("VARS_TEST").as_deref(), Some("1"));
        // An exported variable stays exported when set again.
        set(name, "2".into(), false).unwrap();
        assert_eq!(in_environment("VARS_TEST").as_deref(), Some("2"));
        assert_eq!(get_exported(name), Some("2".into()));
        unset(name).unwrap();
        assert_eq!(get(name), None);
        assert_eq!(in_environment("VARS_TEST"), None);
        // Unset takes the export too.
        set(name, "3".into(), false).unwrap();
        assert_eq!(in_environment("VARS_TEST"), None);
        // The process environment is never changed.
        assert_eq!(std::env::var_os(name), None);
    }

    #[test]
    fn exported_before_it_is_set() {
        let name = os("VARS_TEST");
        export(name);
        assert!(is_exported(name));
        assert!(!is_set(name));
        assert_eq!(in_environment("VARS_TEST"), None);
        set(name, "x".into(), false).unwrap();
        assert_eq!(in_environment("VARS_TEST").as_deref(), Some("x"));
    }

    #[test]
    fn readonly_and_nul() {
        let name = os("VARS_TEST");
        set(name, "1".into(), false).unwrap();
        set_readonly(name);
        assert_eq!(set(name, "2".into(), false), Err(SetError::Readonly));
        assert_eq!(unset(name), Err(SetError::Readonly));
        assert_eq!(get(name), Some("1".into()));
        let other = os("VARS_TEST_NUL");
        assert_eq!(set(other, "a\0b".into(), true), Err(SetError::Nul));
        assert!(!is_set(other));
        assert!(set_exported("A=B", "x").is_err());
    }

    #[test]
    fn put_restores_exactly() {
        let name = os("VARS_TEST");
        set(name, "old".into(), true).unwrap();
        let saved = var(name);
        set(name, "new".into(), false).unwrap();
        put(name, saved);
        assert_eq!(in_environment("VARS_TEST").as_deref(), Some("old"));
        put(name, None);
        assert_eq!(in_environment("VARS_TEST"), None);
        assert_eq!(var(name), None);
    }

    #[test]
    fn listing_is_sorted() {
        set(os("VARS_TEST_B"), "b".into(), false).unwrap();
        set(os("VARS_TEST_A"), "a".into(), false).unwrap();
        let names: Vec<OsString> = sorted(|_| true)
            .into_iter()
            .map(|(name, _)| name)
            .filter(|name| name.as_bytes().starts_with(b"VARS_TEST_"))
            .collect();
        assert_eq!(
            names,
            vec![OsString::from("VARS_TEST_A"), "VARS_TEST_B".into()]
        );
        let environment = environment();
        assert!(environment.windows(2).all(|pair| pair[0] <= pair[1]));
    }
}
