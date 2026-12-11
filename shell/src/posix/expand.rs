//! Word expansion (XCU 2.6): tilde, parameters, command substitution, field splitting,
//! pathname expansion and quote removal, in that order.

use super::ast::{Param, Word, WordPart};
use super::exec;
use crate::jobs::Jobs;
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
        field.pattern.push_str(&crate::glob::escape(text));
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
            Mode::Pattern => return self.unquoted(text),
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
        let args = self.jobs.positional().to_vec();
        self.args_as(name, args, quoted);
    }

    /// args (the positional parameters, or each changed by an operator: ${@#x}) as $name
    /// gives them (see all_args).
    fn args_as(&mut self, name: &str, args: Vec<String>, quoted: bool) {
        if quoted && name == "*" || self.mode != Mode::Fields {
            // "$*" (and $@ where nothing is split): one string, joined with the first IFS
            // character ($@ with a space).
            let sep = match param_value(self.jobs, "IFS") {
                Some(ifs) if name == "*" => ifs.chars().take(1).collect(),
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
                let args = (self.jobs.positional().iter())
                    .map(|arg| remove_affix(arg, &pattern, op))
                    .collect();
                self.args_as(name, args, quoted);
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
    // Byte offsets of the char boundaries, for the result.
    let mut bytes: Vec<usize> = value.char_indices().map(|(i, _)| i).collect();
    bytes.push(value.len());
    let mut cuts: Vec<usize> = (0..=chars.len()).collect();
    let longest = op.len() == 2;
    if op.starts_with('#') {
        if longest {
            cuts.reverse();
        }
        cuts.into_iter()
            .filter(|&i| last_literal.is_none_or(|ch| i > 0 && chars[i - 1] == ch))
            .find(|&i| matches(&chars[..i]))
            .map_or(value, |i| &value[bytes[i]..])
            .to_string()
    } else {
        if !longest {
            cuts.reverse();
        }
        cuts.into_iter()
            .filter(|&i| first_literal.is_none_or(|ch| chars.get(i) == Some(&ch)))
            .find(|&i| matches(&chars[i..]))
            .map_or(value, |i| &value[..bytes[i]])
            .to_string()
    }
}

/// An unquoted character of a word, or another part (brace expansion looks only at unquoted
/// text).
#[derive(Clone)]
enum Item<'a> {
    Char(char),
    Part(&'a WordPart),
}

/// A piece of a brace expansion's result: literal text, or one of the word's other parts.  The
/// parts are borrowed, not copied: one can hold a deeply nested `$(...)`, and copying it could
/// take more stack than is left.
enum Piece<'a> {
    Lit(String),
    Part(&'a WordPart),
}

/// Brace expansion, as in bash: a{b,c}d is abd acd, {1..3} is 1 2 3 and {a..c} is a b c.
/// Only unquoted braces and commas count, and a brace with no comma or range is left alone.
/// Each result is a word's pieces.
fn brace_expand(word: &Word) -> Vec<Vec<Piece<'_>>> {
    let has_brace = |part: &WordPart| matches!(part, WordPart::Lit(text) if text.contains('{'));
    if !word.0.iter().any(has_brace) {
        return vec![word.0.iter().map(Piece::Part).collect()];
    }
    let items: Vec<Item> = word
        .0
        .iter()
        .flat_map(|part| match part {
            WordPart::Lit(text) => text.chars().map(Item::Char).collect(),
            part => vec![Item::Part(part)],
        })
        .collect();
    let mut expanded = Vec::new();
    brace_items(&items, &mut expanded);
    if expanded.len() > MAX_BRACE_WORDS {
        return vec![word.0.iter().map(Piece::Part).collect()];
    }
    expanded
        .into_iter()
        .map(|items| {
            let mut pieces = Vec::new();
            for item in items {
                match (item, pieces.last_mut()) {
                    (Item::Char(ch), Some(Piece::Lit(text))) => text.push(ch),
                    (Item::Char(ch), _) => pieces.push(Piece::Lit(ch.to_string())),
                    (Item::Part(part), _) => pieces.push(Piece::Part(part)),
                }
            }
            pieces
        })
        .collect()
}

fn brace_items<'a>(items: &[Item<'a>], out: &mut Vec<Vec<Item<'a>>>) {
    // Too many already (see MAX_BRACE_WORDS): the caller gives up.
    if out.len() > MAX_BRACE_WORDS {
        return;
    }
    let is = |i: usize, c: char| matches!(items[i], Item::Char(ch) if ch == c);
    for open in (0..items.len()).filter(|&i| is(i, '{')) {
        let mut depth = 0;
        let mut commas = Vec::new();
        let Some(close) = (open..items.len()).find(|&i| {
            if is(i, '{') {
                depth += 1;
            } else if is(i, '}') {
                depth -= 1;
            } else if is(i, ',') && depth == 1 {
                commas.push(i);
            }
            depth == 0
        }) else {
            continue;
        };
        let alternatives: Vec<Vec<Item>> = if commas.is_empty() {
            match brace_range(&items[open + 1..close]) {
                Some(range) => range
                    .iter()
                    .map(|s| s.chars().map(Item::Char).collect())
                    .collect(),
                None => continue,
            }
        } else {
            let bounds: Vec<usize> = std::iter::once(open).chain(commas).chain([close]).collect();
            bounds
                .windows(2)
                .map(|w| items[w[0] + 1..w[1]].to_vec())
                .collect()
        };
        for alternative in alternatives {
            let mut new = items[..open].to_vec();
            new.extend(alternative);
            new.extend_from_slice(&items[close + 1..]);
            brace_items(&new, out);
        }
        return;
    }
    out.push(items.to_vec());
}

/// The most words brace expansion makes of a word (or values a {start..end} range gives): a
/// word that would make more stays as it is (not expanded), rather than take all the memory
/// there is.
const MAX_BRACE_WORDS: usize = 1 << 20;

/// The values of a {start..end} range of numbers or letters.
fn brace_range(items: &[Item]) -> Option<Vec<String>> {
    let text: String = items
        .iter()
        .map(|item| match item {
            Item::Char(ch) => Some(*ch),
            Item::Part(_) => None,
        })
        .collect::<Option<_>>()?;
    let (start, end) = text.split_once("..")?;
    let range = |a: i64, b: i64| -> Vec<i64> {
        if a <= b {
            (a..=b).collect()
        } else {
            (b..=a).rev().collect()
        }
    };
    if let (Ok(a), Ok(b)) = (start.parse::<i64>(), end.parse::<i64>()) {
        if (i128::from(a) - i128::from(b)).abs() >= MAX_BRACE_WORDS as i128 {
            return None;
        }
        return Some(range(a, b).iter().map(i64::to_string).collect());
    }
    let letter = |s: &str| match s.as_bytes() {
        [b] if b.is_ascii_alphabetic() => Some(*b as i64),
        _ => None,
    };
    let values = range(letter(start)?, letter(end)?);
    Some(
        values
            .into_iter()
            .map(|b| (b as u8 as char).to_string())
            .collect(),
    )
}

/// An expansion error (`${x?}`, a bad arithmetic expression ...) stops the command, and ends a
/// script (POSIX 2.8.1).  An error inside `$(...)` stops only its child.
fn stop_on_error<T>(result: Result<T, Error>, jobs: &mut Jobs) -> Result<T, Error> {
    if result.is_err() {
        jobs.set_jump(Some(crate::jobs::Jump::Abort));
    }
    result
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
    for pieces in words.iter().flat_map(brace_expand) {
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

/// Expand a redirection's target: it must be one field.
pub(crate) fn expand_target(word: &Word, jobs: &mut Jobs) -> Result<OsString, Error> {
    // Only an interactive shell globs a redirection's word (POSIX 2.7, as dash and bash).
    let glob = jobs.interactive();
    let result = expand_words_globbing(std::slice::from_ref(word), glob, jobs);
    let mut fields = stop_on_error(result, jobs)?;
    if fields.len() == 1 {
        Ok(fields.remove(0))
    } else {
        // Writing the word out can fail near the stack's end (format! would panic).
        let text = super::ast::try_text(word).unwrap_or_else(|| "...".into());
        Err(format!("{text}: ambiguous redirect").into())
    }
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
