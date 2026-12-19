//! The shell's options (`set -e`, `set -o pipefail`, ...): POSIX's, by letter and by `-o` name.

/// One option.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Opt {
    /// -a: every variable set is exported.
    Allexport,
    /// -b: report finished background jobs at once (accepted; jobs are reported at the prompt).
    Notify,
    /// -C: `>` does not overwrite an existing regular file (`>|` does).
    Noclobber,
    /// -e: exit when a command fails (POSIX 2.8.1's exceptions aside).
    Errexit,
    /// -f: no pathname expansion.
    Noglob,
    /// -h: remember where commands are (accepted, no effect).
    Hashall,
    /// -m: job control (on in an interactive shell; a script can turn it on if it has a
    /// terminal, see Jobs::set_option).
    Monitor,
    /// -n: read commands without running them (a non-interactive shell).
    Noexec,
    /// -p: privileged.  A shell started setuid or setgid sets its effective user and group ids
    /// to the real ones unless it has -p; `set +p` does that later (see startup::init).
    Privileged,
    /// -u: expanding an unset parameter is an error.
    Nounset,
    /// -v: write input to standard error as it is read.
    Verbose,
    /// -x: write each command to standard error (after $PS4) before it runs.
    Xtrace,
    /// -o ignoreeof: Ctrl-D at the prompt doesn't exit (see startup::ignore_eof).
    Ignoreeof,
    /// -o nolog (accepted, no effect).
    Nolog,
    /// -o pipefail: a pipeline's status is that of its last command that failed.
    Pipefail,
    /// -o vi: the line editor uses vi keys (slosh's default; turns -o emacs off).
    Vi,
    /// -o emacs: the line editor uses emacs keys (the shell binary's default; turns -o vi
    /// off).
    Emacs,
}

/// Each option, its letter (if it has one) and its -o name, in `set -o`'s order.
const OPTIONS: &[(Opt, Option<char>, &str)] = &[
    (Opt::Allexport, Some('a'), "allexport"),
    (Opt::Emacs, None, "emacs"),
    (Opt::Errexit, Some('e'), "errexit"),
    (Opt::Hashall, Some('h'), "hashall"),
    (Opt::Ignoreeof, None, "ignoreeof"),
    (Opt::Monitor, Some('m'), "monitor"),
    (Opt::Noclobber, Some('C'), "noclobber"),
    (Opt::Noexec, Some('n'), "noexec"),
    (Opt::Noglob, Some('f'), "noglob"),
    (Opt::Nolog, None, "nolog"),
    (Opt::Notify, Some('b'), "notify"),
    (Opt::Nounset, Some('u'), "nounset"),
    (Opt::Pipefail, None, "pipefail"),
    (Opt::Privileged, Some('p'), "privileged"),
    (Opt::Verbose, Some('v'), "verbose"),
    (Opt::Vi, None, "vi"),
    (Opt::Xtrace, Some('x'), "xtrace"),
];

impl Opt {
    /// The option for a letter (`set -e`).
    pub(crate) fn from_letter(letter: char) -> Option<Opt> {
        OPTIONS
            .iter()
            .find(|(_, l, _)| *l == Some(letter))
            .map(|(opt, _, _)| *opt)
    }

    /// The option for a -o name (`set -o errexit`).
    pub(crate) fn from_name(name: &str) -> Option<Opt> {
        OPTIONS
            .iter()
            .find(|(_, _, n)| *n == name)
            .map(|(opt, _, _)| *opt)
    }

    fn bit(self) -> u32 {
        1 << self as u32
    }
}

/// The options that are on.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct Options(u32);

impl Options {
    pub(crate) fn get(&self, opt: Opt) -> bool {
        self.0 & opt.bit() != 0
    }

    pub(crate) fn set(&mut self, opt: Opt, on: bool) {
        if on {
            self.0 |= opt.bit();
        } else {
            self.0 &= !opt.bit();
        }
    }

    /// The letters of the options that are on (for `$-`).
    pub(crate) fn letters(&self) -> String {
        OPTIONS
            .iter()
            .filter(|(opt, _, _)| self.get(*opt))
            .filter_map(|(_, letter, _)| *letter)
            .collect()
    }

    /// Every option, with its -o name and whether it is on (`set -o`).
    pub(crate) fn list(&self) -> impl Iterator<Item = (&'static str, bool)> + '_ {
        OPTIONS.iter().map(|(opt, _, name)| (*name, self.get(*opt)))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn options() {
        let mut options = Options::default();
        assert_eq!(options.letters(), "");
        options.set(Opt::from_letter('e').unwrap(), true);
        options.set(Opt::from_name("pipefail").unwrap(), true);
        options.set(Opt::Noclobber, true);
        assert_eq!(options.letters(), "eC");
        assert!(options.get(Opt::Pipefail));
        options.set(Opt::Errexit, false);
        assert!(!options.get(Opt::Errexit));
        assert_eq!(Opt::from_letter('z'), None);
        assert_eq!(Opt::from_name("nosuch"), None);
        assert_eq!(options.list().count(), OPTIONS.len());
    }
}
