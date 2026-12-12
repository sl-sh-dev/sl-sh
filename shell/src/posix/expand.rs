//! Word expansion (XCU 2.6): tilde, parameters, command substitution, field splitting,
//! pathname expansion and quote removal, in that order.

use super::ast::{Param, Word, WordPart};
use super::exec;
use crate::jobs::Jobs;
use std::collections::HashMap;
use std::ffi::OsString;

/// A failed expansion (`${x?}`, a bad substitution): the message to print.
pub(crate) type Error = crate::error::ShellError;

/// A field being built: its text, and the same text as a glob pattern (quoted characters
/// escaped).
#[derive(Default)]
struct Field {
    text: String,
    pattern: String,
    /// An unquoted *, ? or [ is in it.
    glob: bool,
}

/// Collects the fields of words as they are expanded.
struct Fields<'a> {
    jobs: &'a mut Jobs,
    mode: Mode,
    done: Vec<Field>,
    current: Option<Field>,
    /// The last part was a ~ whose directory ends with / ($HOME=/): a / right after it is
    /// dropped, so ~/x is /x, not //x (POSIX 2.6.1).
    tilde_slash: bool,
}

/// What the words are expanded for.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Mode {
    /// Command words: unquoted expansion results are split into fields and globbed.
    Fields,
    /// One string, nothing split or globbed (an assignment's value, a here-document).
    Text,
    /// A pattern (${x#pattern}): nothing is split, and unquoted expansion results are part of
    /// the pattern.
    Pattern,
    /// A redirection's target: as Pattern (an interactive shell globs it), and $@ is joined
    /// with the first IFS character, as $* (dash).
    Target,
}

impl<'a> Fields<'a> {
    fn new(jobs: &'a mut Jobs, mode: Mode) -> Self {
        Self {
            jobs,
            mode,
            done: Vec::new(),
            current: None,
            tilde_slash: false,
        }
    }

    /// End the current field, if there is one (between the parameters of $@).
    fn break_field(&mut self) {
        if let Some(field) = self.current.take() {
            self.done.push(field);
        }
    }

    fn current(&mut self) -> &mut Field {
        self.current.get_or_insert_with(Field::default)
    }

    fn end_field(&mut self) {
        let field = self.current.take().unwrap_or_default();
        self.done.push(field);
    }

    /// Text used as it is (quoted, or the result of tilde expansion).
    fn quoted(&mut self, text: &str) {
        let field = self.current();
        field.text.push_str(text);
        crate::glob::escape_into(&mut field.pattern, text);
    }

    /// Unquoted text from the command line: globbed but not split.
    fn unquoted(&mut self, text: &str) {
        if text.is_empty() {
            return;
        }
        let field = self.current();
        field.text.push_str(text);
        field.pattern.push_str(text);
        // A `[` here may be closed by a `]` from a later piece ([$x]): finish_globbing decides.
        field.glob |= crate::glob::may_be_special(text);
    }

    /// The result of an unquoted expansion: split on IFS (2.6.5), then globbed.
    fn expanded(&mut self, text: &str) {
        match self.mode {
            Mode::Fields => {}
            Mode::Text => return self.quoted(text),
            Mode::Pattern | Mode::Target => return self.unquoted(text),
        }
        let ifs = param_value(self.jobs, "IFS").unwrap_or_else(|| " \t\n".to_string());
        if ifs.is_empty() {
            return self.unquoted(text);
        }
        // Blank IFS characters only separate fields; others each end one (so a:b: is two).
        let mut blank_seen = false;
        let mut start = None;
        for (i, ch) in text.char_indices() {
            if !ifs.contains(ch) {
                if blank_seen {
                    self.end_field();
                    blank_seen = false;
                }
                start.get_or_insert(i);
                continue;
            }
            if let Some(s) = start.take() {
                self.unquoted(&text[s..i]);
            }
            if ch.is_whitespace() {
                blank_seen |= self.current.is_some();
            } else {
                self.end_field();
                blank_seen = false;
            }
        }
        if let Some(s) = start {
            self.unquoted(&text[s..]);
        }
        if blank_seen {
            self.end_field();
        }
    }

    fn parts(&mut self, parts: &[WordPart], quoted: bool) -> Result<(), Error> {
        for part in parts {
            self.part(part, quoted)?;
        }
        Ok(())
    }

    fn part(&mut self, part: &WordPart, quoted: bool) -> Result<(), Error> {
        if crate::stack::low() {
            // Stop everything, as for too deep recursion (a loop around would go on).
            self.jobs.set_jump(Some(crate::jobs::Jump::Abort));
            return Err(crate::stack::TOO_DEEP.into());
        }
        let tilde_slash = std::mem::take(&mut self.tilde_slash);
        match part {
            WordPart::Lit(text) if tilde_slash && text.starts_with('/') => {
                if quoted {
                    self.quoted(&text[1..]);
                } else {
                    self.unquoted(&text[1..]);
                }
            }
            WordPart::Lit(text) if quoted => self.quoted(text),
            WordPart::Lit(text) => self.unquoted(text),
            WordPart::Quoted(text) => self.quoted(text),
            WordPart::DQuoted(parts) => {
                // "" is an empty field, but "$@" with no parameters is no field at all.
                let only_at = |part: &WordPart| matches!(part, WordPart::Param(p) if p.name == "@" && p.op.is_none() && !p.length);
                if parts.is_empty() || !parts.iter().all(only_at) {
                    self.quoted("");
                }
                self.parts(parts, true)?;
            }
            WordPart::Tilde(user) => match tilde(user, self.jobs) {
                Some(home) => {
                    self.quoted(&home);
                    self.tilde_slash = home.ends_with('/');
                }
                None => self.quoted(&format!("~{user}")),
            },
            WordPart::Param(param) => self.param(param, quoted)?,
            WordPart::CmdSubst(program) => {
                let output = exec::capture(program, self.jobs);
                self.result(output.trim_end_matches('\n'), quoted);
            }
            WordPart::Arith(expr) => {
                let value = eval_arith(expr, self.jobs)?;
                self.result(&value.to_string(), quoted);
            }
            WordPart::BadSubst(text) => return Err(format!("{text}: bad substitution").into()),
        }
        Ok(())
    }

    /// The word of ${x-word} or ${x+word}: it is part of the expansion, so unquoted text in it
    /// is split too (${x:-a b} is two fields).
    fn op_word(&mut self, word: &Word, quoted: bool) -> Result<(), Error> {
        for part in &word.0 {
            match part {
                WordPart::Lit(text) if !quoted => {
                    let text = match text.strip_prefix('/') {
                        Some(rest) if std::mem::take(&mut self.tilde_slash) => rest,
                        _ => text,
                    };
                    self.tilde_slash = false;
                    self.expanded(text)
                }
                part => self.part(part, quoted)?,
            }
        }
        // Nor does one at the end of ${x-~} reach past the } (${u-~}/b is //b, as dash).
        self.tilde_slash = false;
        Ok(())
    }

    /// The result of an expansion.
    fn result(&mut self, text: &str, quoted: bool) {
        if quoted {
            self.quoted(text);
        } else {
            self.expanded(text);
        }
    }

    /// $@ or $* (name), each parameter a field or joined.
    fn all_args(&mut self, name: &str, quoted: bool) {
        // Taken out of the shell while they are used (args_as reads no parameter), not copied.
        let args = self.jobs.replace_positional(Vec::new());
        self.args_as(name, &args, quoted);
        self.jobs.replace_positional(args);
    }

    /// args (the positional parameters, or each changed by an operator: ${@#x}) as $name
    /// gives them (see all_args).
    fn args_as(&mut self, name: &str, args: &[String], quoted: bool) {
        if quoted && name == "*" || self.mode != Mode::Fields {
            // "$*" (and $@ where nothing is split): one string, joined with the first IFS
            // character ($@ with a space).
            let sep = match param_value(self.jobs, "IFS") {
                Some(ifs) if name == "*" || self.mode == Mode::Target => {
                    ifs.chars().take(1).collect()
                }
                _ => " ".to_string(),
            };
            self.result(&args.join(&sep), quoted);
        } else {
            // "$@", unquoted $@ and $*: each parameter is a field (then split if unquoted).
            for (i, arg) in args.iter().enumerate() {
                if i > 0 {
                    self.break_field();
                }
                self.result(arg, quoted);
            }
        }
    }

    fn param(&mut self, param: &Param, quoted: bool) -> Result<(), Error> {
        let name = param.name.as_str();
        let all_args = matches!(name, "@" | "*");
        if all_args && param.op.is_none() && !param.length {
            self.all_args(name, quoted);
            return Ok(());
        }
        let value = param_value(self.jobs, name);
        // set -u: an unset parameter is an error, unless an operator gives a value for it
        // (${x-word}, ${x+word}, ${x=word}, ${x?word}).  Never $@ or $* (${#@} is 0, as sh).
        if value.is_none()
            && !all_args
            && self.jobs.option(crate::options::Opt::Nounset)
            && param
                .op
                .as_ref()
                .is_none_or(|(op, _)| matches!(op.as_str(), "#" | "##" | "%" | "%%"))
        {
            // As bash: $1: unbound variable, x: unbound variable.
            let dollar = if crate::builtins::is_var_name(name) {
                ""
            } else {
                "$"
            };
            return Err(format!("{dollar}{name}: unbound variable").into());
        }
        if param.length {
            let len = if all_args {
                self.jobs.positional().len()
            } else {
                value.unwrap_or_default().chars().count()
            };
            self.result(&len.to_string(), quoted);
            return Ok(());
        }
        let Some((op, word)) = &param.op else {
            self.result(&value.unwrap_or_default(), quoted);
            return Ok(());
        };
        // With a colon, an empty value counts as unset.
        let set = match &value {
            Some(value) => !(op.starts_with(':') && value.is_empty()),
            None => false,
        };
        // ${*-word}, ${@:=word} ... with parameters: as $* or $@ ("${*-x}" joins with IFS).
        if all_args && set && matches!(op.trim_start_matches(':'), "-" | "=" | "?") {
            self.all_args(name, quoted);
            return Ok(());
        }
        match op.trim_start_matches(':') {
            "-" if !set => self.op_word(word, quoted)?,
            "+" if set => self.op_word(word, quoted)?,
            "+" => {}
            "=" if !set => {
                if !crate::builtins::is_var_name(name) {
                    return Err(format!("${name}: cannot assign in this way").into());
                }
                let value = expand_text(word, self.jobs)?;
                if crate::vars::is_readonly(name.as_ref()) {
                    return Err(format!("{name}: readonly variable").into());
                }
                crate::builtins::set_var(self.jobs, name.into(), value.clone().into());
                self.result(&value, quoted);
            }
            "?" if !set => {
                let message = expand_text(word, self.jobs)?;
                return Err(if message.is_empty() && op.starts_with(':') {
                    format!("{name}: parameter null or not set").into()
                } else if message.is_empty() {
                    format!("{name}: parameter not set").into()
                } else {
                    format!("{name}: {message}").into()
                });
            }
            // Of each parameter, as bash: "${@%/}" is each without a trailing /.
            "#" | "##" | "%" | "%%" if all_args => {
                let pattern = expand_pattern(word, self.jobs)?;
                let args: Vec<String> = (self.jobs.positional().iter())
                    .map(|arg| remove_affix(arg, &pattern, op))
                    .collect();
                self.args_as(name, &args, quoted);
            }
            "#" | "##" | "%" | "%%" => {
                let value = value.unwrap_or_default();
                let pattern = expand_pattern(word, self.jobs)?;
                self.result(&remove_affix(&value, &pattern, op), quoted);
            }
            _ => self.result(&value.unwrap_or_default(), quoted),
        }
        Ok(())
    }

    /// The fields, with pathname expansion done.
    /// The fields, globbed (pathname expansion) if glob is set (and not set -f).
    fn finish_globbing(mut self, glob: bool) -> Vec<OsString> {
        if let Some(field) = self.current.take() {
            self.done.push(field);
        }
        let mut words = Vec::new();
        let noglob = !glob || self.jobs.option(crate::options::Opt::Noglob);
        for field in self.done {
            let matches = if field.glob && !noglob && crate::glob::has_special(&field.pattern) {
                crate::glob::glob_paths(&field.pattern)
            } else {
                Vec::new()
            };
            if matches.is_empty() {
                words.push(field.text.into());
            } else {
                words.extend(matches);
            }
        }
        words
    }

    /// The text of the one field (no splitting or globbing).
    fn finish_text(mut self) -> (String, String) {
        let field = self.current.take().unwrap_or_default();
        (field.text, field.pattern)
    }
}

/// The value of a parameter, None if it is unset.
pub fn param_value(jobs: &Jobs, name: &str) -> Option<String> {
    let positional = jobs.positional();
    match name {
        "?" => Some(jobs.last_status().to_string()),
        "$" => Some(jobs.shell_pid().to_string()),
        "!" => jobs.last_background_pid().map(|pid| pid.to_string()),
        "#" => Some(positional.len().to_string()),
        // The options on, by letter (and i in an interactive shell, s reading commands from
        // stdin, as bash and dash).
        "-" => {
            let mut letters = jobs.options().letters();
            if jobs.interactive() {
                letters.push('i');
            }
            if jobs.reading_stdin() {
                letters.push('s');
            }
            Some(letters)
        }
        "0" => Some(jobs.arg0().to_string()),
        // Set if there are parameters (for ${@-word}); "$@" itself is expanded by Fields::param.
        "@" | "*" => (!positional.is_empty()).then(|| positional.join(" ")),
        // ${00} is $0, ${01} is $1.
        _ if name.bytes().all(|b| b.is_ascii_digit()) => match name.parse::<usize>() {
            Ok(0) => Some(jobs.arg0().to_string()),
            Ok(n) => positional.get(n - 1).cloned(),
            Err(_) => None,
        },
        // The line of the command running, unless set to something else.
        "LINENO" if !crate::vars::is_set(name.as_ref()) => Some(crate::lineno().to_string()),
        _ => crate::vars::get(name.as_ref()).map(|value| value.to_string_lossy().into_owned()),
    }
}

/// The home directory for ~ (the shell's $HOME, exported or not, else the user's) or ~user.
fn tilde(user: &str, jobs: &Jobs) -> Option<String> {
    use nix::unistd::{User, getuid};
    let user = if user.is_empty() {
        if let Some(home) = param_value(jobs, "HOME") {
            return Some(home);
        }
        User::from_uid(getuid())
    } else {
        User::from_name(user)
    };
    Some(user.ok()??.dir.to_string_lossy().into_owned())
}

/// Remove the shortest (# %) or longest (## %%) prefix (#) or suffix (%) matching pattern.
fn remove_affix(value: &str, pattern: &str, op: &str) -> String {
    if let Some(cut) = remove_affix_simple(value, pattern, op) {
        return cut.to_string();
    }
    // (The chars collected once: each cut is tried against the pattern.)
    let pattern: Vec<char> = pattern.chars().collect();
    let chars: Vec<char> = value.chars().collect();
    let matches = |text: &[char]| crate::glob::matches_chars(&pattern, text);
    // A literal char the match has to end with (for #) or start with (for %): a cut where the
    // text has another char there is no match, without trying it (`${x##*/}` on long text).
    let last_literal = match pattern.as_slice() {
        [.., before, last] if *before != '\\' && !matches!(last, '*' | '?' | ']' | '\\') => {
            Some(*last)
        }
        [last] if !matches!(last, '*' | '?' | ']' | '\\') => Some(*last),
        _ => None,
    };
    let first_literal = match pattern.as_slice() {
        ['\\', escaped, ..] => Some(*escaped),
        [first, ..] if !matches!(first, '*' | '?' | '[' | '\\') => Some(*first),
        _ => None,
    };
    // The cuts, as char indexes, in the order they are tried: from the start or the end.
    let n = chars.len();
    let longest = op.len() == 2;
    let from_end = op.starts_with('#') == longest;
    let cuts = (0..=n).map(|i| if from_end { n - i } else { i });
    // The byte offset of the char at index i, for the result.
    let byte = |i: usize| {
        value
            .char_indices()
            .nth(i)
            .map_or(value.len(), |(at, _)| at)
    };
    if op.starts_with('#') {
        cuts.filter(|&i| last_literal.is_none_or(|ch| i > 0 && chars[i - 1] == ch))
            .find(|&i| matches(&chars[..i]))
            .map_or(value, |i| &value[byte(i)..])
            .to_string()
    } else {
        cuts.filter(|&i| first_literal.is_none_or(|ch| chars.get(i) == Some(&ch)))
            .find(|&i| matches(&chars[i..]))
            .map_or(value, |i| &value[..byte(i)])
            .to_string()
    }
}

/// remove_affix for the patterns most scripts use, without matching: a literal (`${x%.gz}`),
/// or `*` then a literal for # and ## (`${f##*/}`), or a literal then `*` for % and %%
/// (`${f%.*}`).  None for any other pattern.
fn remove_affix_simple<'a>(value: &'a str, pattern: &str, op: &str) -> Option<&'a str> {
    let literal = |text: &str| !text.contains(['*', '?', '[', '\\']);
    let longest = op.len() == 2;
    if literal(pattern) {
        return Some(if op.starts_with('#') {
            value.strip_prefix(pattern).unwrap_or(value)
        } else {
            value.strip_suffix(pattern).unwrap_or(value)
        });
    }
    if op.starts_with('#') {
        let text = pattern
            .strip_prefix('*')
            .filter(|text| !text.is_empty() && literal(text))?;
        let at = if longest {
            value.rfind(text)
        } else {
            value.find(text)
        };
        Some(at.map_or(value, |at| &value[at + text.len()..]))
    } else {
        let text = pattern
            .strip_suffix('*')
            .filter(|text| !text.is_empty() && literal(text))?;
        let at = if longest {
            value.find(text)
        } else {
            value.rfind(text)
        };
        Some(at.map_or(value, |at| &value[..at]))
    }
}

/// An unquoted character of a word, or another part (brace expansion looks only at unquoted
/// text).
#[derive(Clone, Copy)]
enum Item<'a> {
    Char(char),
    Part(&'a WordPart),
}

/// A piece of a brace expansion's result: literal text, or one of the word's other parts.  The
/// parts are borrowed, not copied: one can hold a deeply nested `$(...)`, and copying it could
/// take more stack than is left.
#[derive(Clone)]
enum Piece<'a> {
    Lit(String),
    Part(&'a WordPart),
}

/// The most words brace expansion makes of a word (or values a {start..end} range gives), and
/// the most text in all of them (in chars, with each of the word's other parts as one): a word
/// that would make more stays as it is (not expanded), rather than take all the memory there
/// is.  Both are counted before any word is made.
const MAX_BRACE_WORDS: u64 = 1 << 20;
const MAX_BRACE_CHARS: u64 = 1 << 26;

/// Brace expansion, as in bash: a{b,c}d is abd acd, {1..3} is 1 2 3 and {a..c} is a b c.
/// Only unquoted braces and commas count, and a brace with no comma or range is left alone.
/// As in bash, the text before a brace that expands isn't looked at again: {1..{3,5}} is
/// {1..3} {1..5}.  Each result is a word's pieces.  Braces nested too deeply are an error.
fn brace_expand(word: &Word) -> Result<Vec<Vec<Piece<'_>>>, Error> {
    let has_brace = |part: &WordPart| matches!(part, WordPart::Lit(text) if text.contains('{'));
    let unexpanded = || vec![word.0.iter().map(Piece::Part).collect()];
    if !word.0.iter().any(has_brace) {
        return Ok(unexpanded());
    }
    let items: Vec<Item> = word
        .0
        .iter()
        .flat_map(|part| match part {
            WordPart::Lit(text) => text.chars().map(Item::Char).collect(),
            part => vec![Item::Part(part)],
        })
        .collect();
    let braces = Braces::new(&items);
    let too_deep = || Error::from(crate::stack::TOO_DEEP);
    let size = braces.size(0, items.len()).ok_or_else(too_deep)?;
    if size.words > MAX_BRACE_WORDS || size.chars > MAX_BRACE_CHARS {
        return Ok(unexpanded());
    }
    braces.build(0, items.len()).ok_or_else(too_deep)
}

/// A word's items, with each `{`'s matching `}` and the commas between its alternatives, found
/// in one pass: looking at the word again for each brace would take time that grows with the
/// square of its length.
struct Braces<'w, 'a> {
    items: &'w [Item<'a>],
    /// For each `{` with a matching `}`, where that is (None for anything else).
    close: Vec<Option<usize>>,
    /// For each `{` with commas at its level, where they are.
    commas: HashMap<usize, Vec<usize>>,
}

/// A brace's alternatives: the items between its commas (as ranges of the word), or a range's
/// values.
enum Alternatives {
    Commas(Vec<(usize, usize)>),
    Range(BraceRange),
}

/// The size of a brace expansion: how many words, and how many chars in all of them.
#[derive(Clone, Copy)]
struct Size {
    words: u64,
    chars: u64,
}

impl Size {
    /// The size of each of these words followed by each of the next's.
    fn then(self, next: Size) -> Size {
        Size {
            words: self.words.saturating_mul(next.words),
            chars: self
                .chars
                .saturating_mul(next.words)
                .saturating_add(next.chars.saturating_mul(self.words)),
        }
    }
}

impl<'w, 'a> Braces<'w, 'a> {
    fn new(items: &'w [Item<'a>]) -> Self {
        let mut close = vec![None; items.len()];
        let mut commas: HashMap<usize, Vec<usize>> = HashMap::new();
        let mut open = Vec::new();
        for (i, item) in items.iter().enumerate() {
            match item {
                Item::Char('{') => open.push(i),
                Item::Char('}') => {
                    if let Some(o) = open.pop() {
                        close[o] = Some(i);
                    }
                }
                Item::Char(',') => {
                    if let Some(&o) = open.last() {
                        commas.entry(o).or_default().push(i);
                    }
                }
                _ => {}
            }
        }
        Braces {
            items,
            close,
            commas,
        }
    }

    /// The first brace in items[lo..hi] that expands: where it starts and ends, and its
    /// alternatives.
    fn first(&self, lo: usize, hi: usize) -> Option<(usize, usize, Alternatives)> {
        (lo..hi).find_map(|open| {
            let close = self.close[open].filter(|&close| close < hi)?;
            let alternatives = match self.commas.get(&open) {
                Some(commas) => {
                    let bounds: Vec<usize> = std::iter::once(open)
                        .chain(commas.iter().copied())
                        .chain([close])
                        .collect();
                    Alternatives::Commas(bounds.windows(2).map(|w| (w[0] + 1, w[1])).collect())
                }
                None => Alternatives::Range(brace_range(&self.items[open + 1..close])?),
            };
            Some((open, close, alternatives))
        })
    }

    /// The size of the expansion of items[lo..hi], without making it (None if the stack is
    /// nearly used up).  A word is a run of text and braces: each brace is a call, the run is
    /// a loop.
    fn size(&self, mut lo: usize, hi: usize) -> Option<Size> {
        if crate::stack::low() {
            return None;
        }
        let text = |len: usize| Size {
            words: 1,
            chars: len as u64,
        };
        let mut size = text(0);
        while let Some((open, close, alternatives)) = self.first(lo, hi) {
            let alternatives = match alternatives {
                Alternatives::Commas(bounds) => {
                    let mut all = Size { words: 0, chars: 0 };
                    for (start, end) in bounds {
                        let one = self.size(start, end)?;
                        all.words = all.words.saturating_add(one.words);
                        all.chars = all.chars.saturating_add(one.chars);
                    }
                    all
                }
                Alternatives::Range(range) => range.size(),
            };
            size = size.then(text(open - lo)).then(alternatives);
            lo = close + 1;
        }
        Some(size.then(text(hi - lo)))
    }

    /// The expansion of items[lo..hi] (None if the stack is nearly used up).
    fn build(&self, mut lo: usize, hi: usize) -> Option<Vec<Vec<Piece<'a>>>> {
        if crate::stack::low() {
            return None;
        }
        let mut words = vec![Vec::new()];
        while let Some((open, close, alternatives)) = self.first(lo, hi) {
            let mut alternatives: Vec<Vec<Piece>> = match alternatives {
                Alternatives::Commas(bounds) => {
                    let mut all = Vec::new();
                    for (start, end) in bounds {
                        all.extend(self.build(start, end)?);
                    }
                    all
                }
                Alternatives::Range(range) => range
                    .values()
                    .into_iter()
                    .map(|value| vec![Piece::Lit(value)])
                    .collect(),
            };
            let text = self.pieces(lo, open);
            let mut next = Vec::new();
            // Each word is copied for every alternative but the last, which the word itself
            // takes: a one-value group copies nothing.  The last word moves the alternatives
            // (with nested braces, copying them each time would take time that grows with the
            // square of the depth).
            let last = words.len().saturating_sub(1);
            for (i, mut word) in words.into_iter().enumerate() {
                join(&mut word, text.iter().cloned());
                let Some((final_one, rest)) = alternatives.split_last() else {
                    continue;
                };
                for alternative in rest {
                    let mut more = word.clone();
                    join(&mut more, alternative.iter().cloned());
                    next.push(more);
                }
                if i == last {
                    let final_one = alternatives.pop().unwrap_or_default();
                    join(&mut word, final_one);
                } else {
                    join(&mut word, final_one.iter().cloned());
                }
                next.push(word);
            }
            words = next;
            lo = close + 1;
        }
        let text = self.pieces(lo, hi);
        for word in &mut words {
            join(word, text.iter().cloned());
        }
        Some(words)
    }

    /// items[lo..hi] as pieces: each run of characters is one piece of text.
    fn pieces(&self, lo: usize, hi: usize) -> Vec<Piece<'a>> {
        let mut pieces = Vec::new();
        for item in &self.items[lo..hi] {
            match (item, pieces.last_mut()) {
                (Item::Char(ch), Some(Piece::Lit(text))) => text.push(*ch),
                (Item::Char(ch), _) => pieces.push(Piece::Lit(ch.to_string())),
                (Item::Part(part), _) => pieces.push(Piece::Part(part)),
            }
        }
        pieces
    }
}

/// Add pieces to the end of a word: text after text joins it.
fn join<'a>(word: &mut Vec<Piece<'a>>, pieces: impl IntoIterator<Item = Piece<'a>>) {
    for piece in pieces {
        match (piece, word.last_mut()) {
            (Piece::Lit(more), Some(Piece::Lit(text))) => text.push_str(&more),
            (piece, _) => word.push(piece),
        }
    }
}

/// A {start..end} range of numbers or letters (the start and end as given).
enum BraceRange {
    Numbers(i64, i64),
    Letters(u8, u8),
}

impl BraceRange {
    fn values(&self) -> Vec<String> {
        let range = |a: i64, b: i64| -> Vec<i64> {
            if a <= b {
                (a..=b).collect()
            } else {
                (b..=a).rev().collect()
            }
        };
        match *self {
            BraceRange::Numbers(a, b) => range(a, b).iter().map(i64::to_string).collect(),
            BraceRange::Letters(a, b) => range(a.into(), b.into())
                .into_iter()
                .map(|b| (b as u8 as char).to_string())
                .collect(),
        }
    }

    fn size(&self) -> Size {
        match *self {
            BraceRange::Numbers(a, b) => Size {
                words: a.abs_diff(b) + 1,
                chars: decimal_chars(a.min(b), a.max(b)),
            },
            BraceRange::Letters(a, b) => {
                let words = u64::from(a.abs_diff(b)) + 1;
                Size {
                    words,
                    chars: words,
                }
            }
        }
    }
}

/// How many chars all the numbers from lo to hi take written out (with a - for each one below
/// 0).
fn decimal_chars(lo: i64, hi: i64) -> u64 {
    // From lo to hi, both 0 or more: count the numbers with each number of digits.
    let non_negative = |lo: i128, hi: i128| -> i128 {
        let (mut total, mut start, mut end, mut digits) = (0, 0, 9, 1);
        loop {
            let (a, b) = (lo.max(start), hi.min(end));
            if a <= b {
                total += (b - a + 1) * digits;
            }
            if end >= hi {
                return total;
            }
            (start, end, digits) = (end + 1, end * 10 + 9, digits + 1);
        }
    };
    let (lo, hi) = (i128::from(lo), i128::from(hi));
    let mut total = 0;
    if hi >= 0 {
        total += non_negative(lo.max(0), hi);
    }
    if lo < 0 {
        let (a, b) = (-hi.min(-1), -lo);
        total += non_negative(a, b) + (b - a + 1);
    }
    u64::try_from(total).unwrap_or(u64::MAX)
}

/// The range a brace's items give, if they are one: numbers or letters.
fn brace_range(items: &[Item]) -> Option<BraceRange> {
    // The longest is two of i64::MIN and the "..": don't make text of a longer brace.
    if items.len() > 2 * 20 + 2 {
        return None;
    }
    let text: String = items
        .iter()
        .map(|item| match item {
            Item::Char(ch) => Some(*ch),
            Item::Part(_) => None,
        })
        .collect::<Option<_>>()?;
    let (start, end) = text.split_once("..")?;
    if let (Ok(a), Ok(b)) = (start.parse::<i64>(), end.parse::<i64>()) {
        if a.abs_diff(b) >= MAX_BRACE_WORDS {
            return None;
        }
        return Some(BraceRange::Numbers(a, b));
    }
    let letter = |s: &str| match s.as_bytes() {
        [b] if b.is_ascii_alphabetic() => Some(*b),
        _ => None,
    };
    Some(BraceRange::Letters(letter(start)?, letter(end)?))
}

/// An expansion error (`${x?}`, a bad arithmetic expression ...) stops the command, and ends a
/// script (POSIX 2.8.1).  An error inside `$(...)` stops only its child.
fn stop_on_error<T>(result: Result<T, Error>, jobs: &mut Jobs) -> Result<T, Error> {
    if result.is_err() {
        jobs.set_jump(Some(crate::jobs::Jump::Abort));
    }
    result.map_err(Error::in_expansion)
}

/// Expand words into the command's arguments (fields).
pub(crate) fn expand_words(words: &[Word], jobs: &mut Jobs) -> Result<Vec<OsString>, Error> {
    let result = expand_words_here(words, jobs);
    stop_on_error(result, jobs)
}

fn expand_words_here(words: &[Word], jobs: &mut Jobs) -> Result<Vec<OsString>, Error> {
    expand_words_globbing(words, true, jobs)
}

fn expand_words_globbing(
    words: &[Word],
    glob: bool,
    jobs: &mut Jobs,
) -> Result<Vec<OsString>, Error> {
    let mut fields = Fields::new(jobs, Mode::Fields);
    for word in words {
        for pieces in brace_expand(word)? {
            for piece in pieces {
                match piece {
                    Piece::Lit(text) => fields.part(&WordPart::Lit(text), false)?,
                    Piece::Part(part) => fields.part(part, false)?,
                }
            }
            // A ~ at the end of a word doesn't reach into the next one (~ /x).
            fields.tilde_slash = false;
            // Each word ends a field, unless it expanded to nothing ($empty, "$@" with no
            // parameters).
            if let Some(field) = fields.current.take() {
                fields.done.push(field);
            }
        }
    }
    Ok(fields.finish_globbing(glob))
}

/// Expand a word to one string, without field splitting or globbing (an assignment's value, a
/// here-document body).
pub(crate) fn expand_text(word: &Word, jobs: &mut Jobs) -> Result<String, Error> {
    let result = expand_text_here(word, jobs);
    stop_on_error(result, jobs)
}

fn expand_text_here(word: &Word, jobs: &mut Jobs) -> Result<String, Error> {
    let mut fields = Fields::new(jobs, Mode::Text);
    fields.parts(&word.0, false)?;
    Ok(fields.finish_text().0)
}

/// Expand and evaluate an arithmetic expression ($((...))).
pub(crate) fn eval_arith(expr: &Word, jobs: &mut Jobs) -> Result<i64, Error> {
    let text = expand_arith(expr, jobs)?;
    arith_value(&text, jobs)
}

/// Expand an arithmetic expression: its parameters, command substitutions and quotes.
pub(crate) fn expand_arith(expr: &Word, jobs: &mut Jobs) -> Result<String, Error> {
    let result = expand_arith_here(expr, jobs);
    stop_on_error(result, jobs)
}

fn expand_arith_here(expr: &Word, jobs: &mut Jobs) -> Result<String, Error> {
    let mut fields = Fields::new(jobs, Mode::Text);
    fields.parts(&expr.0, true)?;
    Ok(fields.finish_text().0)
}

/// Evaluate an expanded arithmetic expression ($((...)): an error stops the command).
pub(crate) fn arith_value(text: &str, jobs: &mut Jobs) -> Result<i64, Error> {
    let result = arith_status(text, jobs);
    stop_on_error(result, jobs)
}

/// Evaluate an expanded arithmetic expression for `(( ))` and `for (( ))`, where an error is
/// only a failed command (as bash), not one that stops it.
pub(crate) fn arith_status(text: &str, jobs: &mut Jobs) -> Result<i64, Error> {
    Ok(super::arith::eval(text, &mut ShellVars(jobs))?)
}

/// The shell's variables, for arithmetic.
struct ShellVars<'a>(&'a mut Jobs);

impl super::arith::Vars for ShellVars<'_> {
    fn get(&self, name: &str) -> Option<String> {
        param_value(self.0, name)
    }

    fn nounset(&self) -> bool {
        self.0.option(crate::options::Opt::Nounset)
    }

    fn set(&mut self, name: &str, value: i64) -> Result<(), String> {
        if crate::vars::is_readonly(name.as_ref()) {
            return Err(format!("{name}: readonly variable"));
        }
        match crate::builtins::set_var(self.0, name.into(), value.to_string().into()) {
            0 => Ok(()),
            _ => Err(format!("{name}: can not assign")),
        }
    }
}

/// Expand a word as a glob pattern (for ${x#pattern}): quoted characters match themselves.
pub(crate) fn expand_pattern(word: &Word, jobs: &mut Jobs) -> Result<String, Error> {
    let result = expand_pattern_here(word, jobs);
    stop_on_error(result, jobs)
}

fn expand_pattern_here(word: &Word, jobs: &mut Jobs) -> Result<String, Error> {
    let mut fields = Fields::new(jobs, Mode::Pattern);
    fields.parts(&word.0, false)?;
    Ok(fields.finish_text().1)
}

/// Expand a redirection's target to one name.  It isn't split into fields (POSIX lists no field
/// splitting for it; dash and bash --posix), so `> $f` with f="a b" writes the file `a b`.
pub(crate) fn expand_target(word: &Word, jobs: &mut Jobs) -> Result<OsString, Error> {
    let result = expand_target_here(word, jobs);
    match stop_on_error(result, jobs)? {
        Some(name) => Ok(name),
        // Not an expansion error: only this command fails (stop_on_error would stop the shell).
        None => {
            // Writing the word out can fail near the stack's end (format! would panic).
            let text = super::ast::try_text(word).unwrap_or_else(|| "...".into());
            Err(format!("{text}: ambiguous redirect").into())
        }
    }
}

/// The name, or None for more than one.
fn expand_target_here(word: &Word, jobs: &mut Jobs) -> Result<Option<OsString>, Error> {
    // Only an interactive shell globs a redirection's word (POSIX 2.7, as dash and bash), and
    // only to one name.
    let glob = jobs.interactive() && !jobs.option(crate::options::Opt::Noglob);
    let words = brace_expand(word)?;
    let several = words.len() > 1;
    let mut found = None;
    for pieces in words {
        let mut fields = Fields::new(jobs, Mode::Target);
        for piece in pieces {
            match piece {
                Piece::Lit(text) => fields.part(&WordPart::Lit(text), false)?,
                Piece::Part(part) => fields.part(part, false)?,
            }
        }
        // A word from braces that expands to nothing is dropped, as among a command's words
        // (`> {a,}` is `> a`, as in bash).
        if several && fields.current.is_none() {
            continue;
        }
        // Braces that make more than one word are an error, as in bash.
        if found.is_some() {
            return Ok(None);
        }
        found = Some(fields.finish_text());
    }
    let (text, pattern) = found.unwrap_or_default();
    if glob && crate::glob::has_special(&pattern) {
        let mut matches = crate::glob::glob_paths(&pattern);
        match matches.len() {
            0 => {}
            1 => return Ok(Some(matches.remove(0))),
            _ => return Ok(None),
        }
    }
    Ok(Some(text.into()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::posix::parse;

    fn expand(text: &str, jobs: &mut Jobs) -> Vec<String> {
        let program = parse(text, &|_| None).unwrap();
        let command = &program.0[0].and_or.first.commands[0];
        let super::super::ast::CommandKind::Simple { words, .. } = &command.kind else {
            panic!("not simple")
        };
        expand_words(words, jobs)
            .unwrap()
            .into_iter()
            .map(|word| word.to_string_lossy().into_owned())
            .collect()
    }

    #[test]
    fn splitting() {
        let mut jobs = Jobs::new(false);
        crate::vars::set("x".as_ref(), " a  b ".into(), false).unwrap();
        crate::vars::set("e".as_ref(), "".into(), false).unwrap();
        jobs.set_args("sh".into(), vec!["1 2".into(), "3".into()]);
        assert_eq!(expand("echo $x", &mut jobs), ["echo", "a", "b"]);
        assert_eq!(expand("echo \"$x\"", &mut jobs), ["echo", " a  b "]);
        assert_eq!(
            expand("echo c$x'd'", &mut jobs),
            ["echo", "c", "a", "b", "d"]
        );
        assert_eq!(expand("echo $e \"$e\" ''", &mut jobs), ["echo", "", ""]);
        assert_eq!(
            expand("echo \"$@\" $#", &mut jobs),
            ["echo", "1 2", "3", "2"]
        );
        assert_eq!(expand("echo $@", &mut jobs), ["echo", "1", "2", "3"]);
        assert_eq!(expand("echo \"$*\"", &mut jobs), ["echo", "1 2 3"]);
        assert_eq!(
            expand("echo ${u:-a b} \"${u-a b}\" ${x:+y}", &mut jobs),
            ["echo", "a", "b", "a b", "y"]
        );
        crate::vars::set("p".as_ref(), "a/b/c.tar.gz".into(), false).unwrap();
        assert_eq!(
            expand(
                "echo ${p#*/} ${p##*/} ${p%.*} ${p%%.*} ${#p} ${p#'a'}",
                &mut jobs
            ),
            [
                "echo",
                "b/c.tar.gz",
                "c.tar.gz",
                "a/b/c.tar",
                "a/b/c",
                "12",
                "/b/c.tar.gz"
            ]
        );
    }

    #[test]
    fn all_args_and_patterns() {
        let mut jobs = Jobs::new(false);
        jobs.set_args("sh".into(), vec!["a b".into(), "".into(), "c".into()]);
        assert_eq!(
            expand("x ${@:-d} ${#@} \"${*-d}\"", &mut jobs),
            ["x", "a", "b", "c", "3", "a b  c"]
        );
        crate::vars::set("IFS".as_ref(), "".into(), false).unwrap();
        assert_eq!(expand("x $@ $*", &mut jobs), ["x", "a b", "c", "a b", "c"]);
        jobs.set_args("sh".into(), vec![]);
        assert_eq!(expand("x \"$@\" ''\"$@\"", &mut jobs), ["x", ""]);
        crate::vars::set("y".as_ref(), "a*".into(), false).unwrap();
        crate::vars::set("z".as_ref(), "abc".into(), false).unwrap();
        assert_eq!(
            expand("x ${z#$y}. \"${z#\"$y\"}\" ${z#[!a]} ${z#?}", &mut jobs),
            ["x", "bc.", "abc", "abc", "bc"]
        );
    }

    #[test]
    fn braces() {
        let mut jobs = Jobs::new(false);
        crate::vars::set("v".as_ref(), "V".into(), false).unwrap();
        assert_eq!(
            expand("echo a{b,c}d {x,y{1,2}}", &mut jobs),
            ["echo", "abd", "acd", "x", "y1", "y2"]
        );
        assert_eq!(
            expand("echo {1..3} {c..a} {$v,w}", &mut jobs),
            ["echo", "1", "2", "3", "c", "b", "a", "V", "w"]
        );
        // Not expanded: no comma, quoted, or unbalanced.
        assert_eq!(
            expand("echo {} {a} '{a,b}' {a\\,b} {a,b", &mut jobs),
            ["echo", "{}", "{a}", "{a,b}", "{a,b}", "{a,b"]
        );
        // The text before a brace that expands isn't looked at again (as bash).
        assert_eq!(
            expand("echo {1..{3,5}} x{{a,b}}y {a,{b,c}d}e", &mut jobs),
            [
                "echo", "{1..3}", "{1..5}", "x{a}y", "x{b}y", "ae", "bde", "cde"
            ]
        );
        assert_eq!(
            expand("echo {a,b}{1..2}{,x}", &mut jobs),
            ["echo", "a1", "a1x", "a2", "a2x", "b1", "b1x", "b2", "b2x"]
        );
    }

    #[test]
    fn brace_sizes() {
        // The size counted before making the words is the size of the words made.
        for text in [
            "a{b,c}d",
            "{1..3}{a..c}x",
            "{-12..3}",
            "{99..101}y",
            "p{a,{b,c{1..20}}}q{,}r",
            "{{a,b}}",
            "x{a,b",
        ] {
            let items: Vec<Item> = text.chars().map(Item::Char).collect();
            let braces = Braces::new(&items);
            let size = braces.size(0, items.len()).unwrap();
            let words = braces.build(0, items.len()).unwrap();
            let chars: usize = words
                .iter()
                .flatten()
                .map(|piece| match piece {
                    Piece::Lit(text) => text.chars().count(),
                    Piece::Part(_) => 1,
                })
                .sum();
            assert_eq!(
                (size.words, size.chars),
                (words.len() as u64, chars as u64),
                "{text}"
            );
        }
        let written = |lo: i64, hi: i64| (lo..=hi).map(|n| n.to_string().len() as u64).sum::<u64>();
        for (lo, hi) in [
            (0, 0),
            (-1, -1),
            (-10, 10),
            (-1000, -9),
            (9, 1001),
            (-5, 0),
            (0, 99_999),
        ] {
            assert_eq!(decimal_chars(lo, hi), written(lo, hi), "{lo}..{hi}");
        }
        assert_eq!(decimal_chars(i64::MAX, i64::MAX), 19);
        assert_eq!(decimal_chars(i64::MIN, i64::MIN), 20);
    }

    #[test]
    fn ifs() {
        let mut jobs = Jobs::new(false);
        crate::vars::set("IFS".as_ref(), ": ".into(), false).unwrap();
        let mut fields = Fields::new(&mut jobs, Mode::Fields);
        // As in sh: IFS=': ' splits a::b: c into a, "", b, c.
        fields.expanded("a::b: c");
        assert_eq!(fields.finish_globbing(true), ["a", "", "b", "c"]);
    }
}
