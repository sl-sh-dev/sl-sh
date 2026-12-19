//! A hand-written recursive-descent parser for the POSIX shell language (XCU 2.3 and 2.10),
//! with the lexer folded in: it reads characters and builds the tree directly.  Parsing never
//! runs anything.  What it reads (the text, line continuations skipped, with the text of the
//! aliases being substituted) is a Source: the text itself is never changed.

use super::ast::*;
use super::source::{Source, Spot};
use std::fmt::{self, Display, Formatter};
use std::rc::Rc;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ParseError {
    /// The text ends before the command does (an open quote, a trailing `|`, ...): more input
    /// would complete it.
    Incomplete,
    /// The text can never be a valid command.
    Syntax(String),
}

impl Display for ParseError {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        match self {
            ParseError::Incomplete => f.write_str("syntax error: unexpected end of file"),
            ParseError::Syntax(msg) => f.write_str(msg),
        }
    }
}

impl std::error::Error for ParseError {}

type Result<T> = std::result::Result<T, ParseError>;

/// Look up an alias's text by name.
pub(crate) type Aliases<'a> = &'a dyn Fn(&str) -> Option<String>;

/// Parse text as a complete shell program.  aliases gives the text of an alias (pass
/// `&|_| None` for none).
pub fn parse(text: &str, aliases: Aliases) -> Result<Program> {
    parse_ending(text, aliases).0
}

/// parse, and how it ended if it ran out of text.
pub fn parse_ending(text: &str, aliases: Aliases) -> (Result<Program>, Ending) {
    let (result, _, ending) = parse_lines(text, aliases, 1, false, &mut Vec::new());
    (result, ending)
}

/// How a parse that ran out of text (Incomplete) ended: what more text it waits for, if a line
/// at a time can tell (see Wait), and the command boundary it ran out at, if any (see
/// LineByLine).  Empty for a parse that didn't run out.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Ending {
    wait: Option<Wait>,
    mark: Option<Mark>,
    /// The text, all there is, ended in a quote or ${...}: the syntax error is that.
    at_end: bool,
}

impl Ending {
    /// What the parse waits for: until a line that may end it comes, more text leaves it
    /// incomplete (see Wait).
    pub fn wait(self) -> Option<Wait> {
        self.wait
    }

    /// Was the parse's syntax error that the text (all there is) ended too soon?  Nothing
    /// after it can be read past, as for an Incomplete parse of all the text.
    pub(crate) fn at_end(&self) -> bool {
        self.at_end
    }
}

/// A place where a parse ran out of text where a command could start (after a whole line,
/// nothing pending): see LineByLine.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Boundary {
    /// In (...) or $(...): the text after it is parsed by itself.
    Parens,
    /// In (...) or $(...), after an `&&` or `||` (or a `|`) at the end of a line: the text
    /// after it is parsed by itself after this text (`\: &&`), and once that is complete the
    /// boundary is a Parens one after it.
    ParensAfter(&'static str),
    /// The text after it parses as it does after start: text that opens the compound command
    /// the parse was in (nested), or not (the text's own list), and ends where the parse ran
    /// out (`if \:; then`, `case _ in _)`, `while \: &&`, `\: |`).  Its words are quoted, so
    /// that no alias can stand for them.
    After { start: &'static str, nested: bool },
}

/// Where a parse ran out at a boundary: of what kind, how many lists the list it ran out in is
/// in (0: the text's own list), and whether that is in the first command line's own list,
/// where a newline after it ends the line (see LineByLine).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Mark {
    boundary: Boundary,
    level: usize,
    top: bool,
}

impl Boundary {
    /// The boundary where a command could start in the list that ends with close or one of
    /// ends (see Parser::program), with commands in it or not (a list that must have one is an
    /// error without).  None for the text's own list.
    fn in_list(close: Option<char>, ends: &[&str], empty: bool) -> Option<Boundary> {
        let start = match (ends, empty) {
            _ if close.is_some() => return Some(Boundary::Parens),
            ([], _) => return None,
            (["}"], true) => "{\n",
            (["}"], false) => "{ \\:\n",
            (["then"], true) => "if\n",
            (["then"], false) => "if \\:\n",
            (["elif", "else", "fi"], true) => "if \\:; then\n",
            (["elif", "else", "fi"], false) => "if \\:; then \\:\n",
            (["fi"], true) => "if \\:; then \\:; else\n",
            (["fi"], false) => "if \\:; then \\:; else \\:\n",
            (["do"], true) => "while\n",
            (["do"], false) => "while \\:\n",
            (["done"], true) => "while \\:; do\n",
            (["done"], false) => "while \\:; do \\:\n",
            (["esac", ";;"], _) => "case _ in _)\n",
            _ => return Some(Boundary::Parens),
        };
        Some(Boundary::After {
            start,
            nested: true,
        })
    }

    /// The boundary after an `&&` or `||` (or a `|`, if pipe) at the end of a line, in the list
    /// that ends with close or one of ends.
    fn after_operator(close: Option<char>, ends: &[&str], pipe: bool) -> Option<Boundary> {
        let start = match (ends, pipe) {
            // (What follows the `)` is not commands: see Boundary::ParensAfter.)
            _ if close.is_some() => {
                return Some(Boundary::ParensAfter(if pipe {
                    "\\: |\n"
                } else {
                    "\\: &&\n"
                }));
            }
            ([], false) => "\\: &&\n",
            ([], true) => "\\: |\n",
            (["}"], false) => "{ \\: &&\n",
            (["}"], true) => "{ \\: |\n",
            (["then"], false) => "if \\: &&\n",
            (["then"], true) => "if \\: |\n",
            (["elif", "else", "fi"], false) => "if \\:; then \\: &&\n",
            (["elif", "else", "fi"], true) => "if \\:; then \\: |\n",
            (["fi"], false) => "if \\:; then \\:; else \\: &&\n",
            (["fi"], true) => "if \\:; then \\:; else \\: |\n",
            (["do"], false) => "while \\: &&\n",
            (["do"], true) => "while \\: |\n",
            (["done"], false) => "while \\:; do \\: &&\n",
            (["done"], true) => "while \\:; do \\: |\n",
            (["esac", ";;"], false) => "case _ in _) \\: &&\n",
            (["esac", ";;"], true) => "case _ in _) \\: |\n",
            _ => return None,
        };
        Some(Boundary::After {
            start,
            nested: !ends.is_empty(),
        })
    }
}

/// Where plain_word looked (Source::here), and the length of the plain word there, if any.
type PlainAt = ((u32, usize), Option<usize>);

/// Checks, a line at a time, whether a command read a line at a time is complete, in time
/// linear in its length rather than quadratic.  The readers of a script on a pipe can't read
/// past the end of a command (what follows may be a command's input), so they parse what they
/// have after each line; a long compound command (a function, an `if`), or a long chain of
/// `&&` lines, was parsed again in full for each line.
///
/// When a parse runs out of text at a command boundary inside a compound command (after a whole
/// line, nothing pending), the text after that point is parsed by itself: if it is complete
/// commands, or itself needs more, the whole text still needs more, as the parse of the whole
/// would read it the same way.  Only a line that is an error by itself (a `fi`, `done`, `}` or
/// `)` that closes something from before, or a real error) needs the text before it: it is
/// parsed from the boundary before that, and so on out to a parse of the whole text, which
/// gives the answer as before.  A parse by itself of text after a boundary is never wrong: a
/// word that ends the list it is in (`fi`, `esac`, `;;`, `}`, `)`...) is an error by itself,
/// and nothing else a parse keeps (aliases, here-documents, line continuations) carries over a
/// boundary.  Except arithmetic: try_arith reads `((` or `$((` as arithmetic if that ends,
/// otherwise as commands, and later text can change which, so there is no boundary in or
/// after one that ran out of text (see Parser::arith_fell_back).
///
/// That holds in (...) and $(...) (Boundary::Parens).  There, after an operator at the end of a
/// line, the text after it is parsed after a short text that ends with the operator
/// (Boundary::ParensAfter): if that is complete, the command line ended, but not the `)`'s
/// list (a `)` that ends it is an error by itself), so the boundary moves to the end, as a
/// Parens one.  Elsewhere the text after a boundary
/// is parsed after a short text that opens what the parse was in, up to where it ran out
/// (Boundary::After: `if \:; then`, `case _ in _)`, `while \: &&`), so a line that goes on
/// with the compound command (`elif`, `;;`, a case pattern) or with the command after an
/// operator (`&&`, `||` or `|` at the end of a line) parses as in the whole: if that needs
/// more, so does the whole; if it is complete, the compound command or command line ended,
/// and the boundary before it says more.  In the first command line's own list (Mark::top),
/// it is parsed as a first command line: a newline after it ends the line.
#[derive(Debug, Default)]
pub struct LineByLine {
    /// Where in the text a parse ran out at a command boundary, innermost last.
    marks: Vec<(usize, Mark)>,
}

/// More marks than this (compound commands nested this deep) and the whole text is parsed
/// again: a parse after a mark starts shallow, and would not find nesting too deep.
const MAX_MARKS: usize = 100;

impl LineByLine {
    /// Some (how the parse that found it ended) if text (the text checked before, with more
    /// lines after it) certainly still needs more, found without parsing all of it.  If None,
    /// parse it all and tell parsed.
    pub fn still_incomplete(&mut self, text: &str, aliases: Aliases) -> Option<Ending> {
        if !text.ends_with('\n') {
            self.marks.clear();
            return None;
        }
        while let Some(&(at, mark)) = self.marks.last() {
            match parse_after_boundary(&text[at..], aliases, mark) {
                Some(Ok(()))
                    if matches!(mark.boundary, Boundary::Parens | Boundary::ParensAfter(_)) =>
                {
                    // Complete commands: the boundary is now at the end.
                    self.marks.pop();
                    let boundary = Boundary::Parens;
                    self.marks.push((text.len(), Mark { boundary, ..mark }));
                    return Some(Ending::default());
                }
                // The compound command or command line is complete.
                Some(Ok(())) => {
                    self.marks.pop();
                }
                Some(Err(ending)) => match ending.mark {
                    Some(new) if self.marks.len() < MAX_MARKS => {
                        // A boundary in the list or compound command the text was parsed in:
                        // the text from there says as much, and ends when it does.
                        let same = match mark.boundary {
                            Boundary::Parens | Boundary::ParensAfter(_) => false,
                            Boundary::After { nested, .. } => new.level == usize::from(nested),
                        };
                        if same {
                            self.marks.pop();
                        }
                        self.marks.push((text.len(), new));
                        return Some(ending);
                    }
                    Some(_) => {
                        self.marks.clear();
                        return None;
                    }
                    None => return Some(ending),
                },
                // An error by itself: it may end something from before the mark.
                None => {
                    self.marks.pop();
                }
            }
        }
        None
    }

    /// After a parse of all of text, that ended so (where it stopped, if it needed more).
    pub fn parsed(&mut self, text: &str, ending: &Ending) {
        self.marks.clear();
        if let Some(mark) = ending.mark
            && text.ends_with('\n')
        {
            self.marks.push((text.len(), mark));
        }
    }

    /// The text checked starts somewhere else now.
    pub fn reset(&mut self) {
        self.marks.clear();
    }
}

/// Parse text that follows a command boundary (see LineByLine), as LineByLine says: Some(Ok)
/// if it is complete, Some(Err(how it ended: the boundary it ran out at and the lists it was
/// in, if any)) if it needs more, None if it is an error.
fn parse_after_boundary(
    text: &str,
    aliases: Aliases,
    after: Mark,
) -> Option<std::result::Result<(), Ending>> {
    let text = match after.boundary {
        Boundary::After { start, .. } | Boundary::ParensAfter(start) => &format!("{start}{text}"),
        Boundary::Parens => text,
    };
    let mut parser = Parser::new(text, aliases, 1);
    parser.one_line = after.top;
    let result = parser.program(None, &[]);
    let result = parser
        .incomplete(result)
        .and_then(|mut program| parser.finish(&mut program));
    let ending = note_end(&parser, &result);
    match result {
        Ok(()) => Some(Ok(())),
        // (What it ran out in is waited for as after any parse.)
        Err(ParseError::Incomplete) => Some(Err(ending)),
        Err(ParseError::Syntax(_)) => None,
    }
}

/// After a parse of text that is not all there is: if it ran out of text, what it waits for
/// (see Wait) and where (see LineByLine).
fn note_end<T>(parser: &Parser, result: &Result<T>) -> Ending {
    if !matches!(result, Err(ParseError::Incomplete)) {
        return Ending {
            at_end: matches!(result, Err(ParseError::Syntax(_))) && parser.eof_line.get().is_some(),
            ..Ending::default()
        };
    }
    let mut wait = parser.wait.take();
    if wait.is_none() && !parser.whole && !parser.arith_fell_back && parser.src.continued_at_end() {
        // (A line that makes the text an error is found once a line that may end this
        // comes: the error, and where it is, are the same.)
        wait = Some(Wait::Continued);
    }
    let mark = parser.at_boundary.map(|(boundary, level)| Mark {
        boundary,
        level,
        top: parser.one_line
            && match boundary {
                // (In (...) the text after the boundary is parsed by itself: no line ends.)
                Boundary::Parens | Boundary::ParensAfter(_) => false,
                Boundary::After { nested, .. } => level == usize::from(nested),
            },
    });
    Ending {
        wait,
        mark,
        at_end: false,
    }
}

/// Why a parse ran out of text, when what comes next can be checked a line at a time: until a
/// line that may change it comes (Wait::line_may_end), more text leaves the parse incomplete, so
/// it needn't be done again.  This makes reading a long here-document, quoted string or
/// continued line a line at a time linear, not quadratic.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Wait {
    /// In a here-document's body.
    HereDoc(HereDocWait),
    /// In '...', "..." or `...`: only a line with that quote can end it.
    Quote(char),
    /// The text ends with a line continuation (outside single quotes and comments): while
    /// each line ends with one too, the line goes on.
    Continued,
    /// In `((` or `$((` read as arithmetic (see Parser::try_arith): it is read as commands
    /// instead only if a `)` ends it too soon (or a `'` was in it), and nothing else it reads
    /// ends or breaks it without one of these characters.
    Arith,
}

impl Wait {
    /// Could line (the next line of text after where the parse stopped, or after the line
    /// given last) end the wait?  A line without its newline (the text ends) may.
    pub fn line_may_end(&mut self, line: &str) -> bool {
        match self {
            Wait::HereDoc(wait) => wait.line_may_end(line),
            Wait::Quote(quote) => !line.ends_with('\n') || line.contains(*quote),
            Wait::Arith => {
                !line.ends_with('\n') || line.contains([')', '}', ';', '\'', '"', '`', '$', '\\'])
            }
            // The line is read as the one before it left off (outside single quotes, not in
            // a comment), so without a ' or # it ends as that did: with a line continuation if
            // it ends with an odd number of backslashes.
            Wait::Continued => match line.strip_suffix('\n') {
                Some(line) => {
                    line.contains(['\'', '#'])
                        || line.chars().rev().take_while(|&ch| ch == '\\').count() % 2 == 0
                }
                None => true,
            },
        }
    }
}

/// A here-document body that needs more lines: its delimiter, and how a line is compared.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct HereDocWait {
    pub(crate) delimiter: String,
    pub(crate) strip_tabs: bool,
    pub(crate) quoted: bool,
    /// In a body that is expanded, the lines before the next one that end in a backslash,
    /// joined (the backslash-newlines taken out): the next line goes on from them.
    joined: String,
}

impl HereDocWait {
    /// Could line (the next line of text after where the parse stopped, or after the line
    /// given last) end the body?  If not, a reader that has been told the text is incomplete
    /// needn't parse it again with this line: only the delimiter line can end it (in a body
    /// that is expanded, after lines a backslash joins).  A line without its newline (the text
    /// ends) may.
    pub fn line_may_end(&mut self, line: &str) -> bool {
        let Some(line) = line.strip_suffix('\n') else {
            return true;
        };
        if !self.quoted && line.chars().rev().take_while(|&ch| ch == '\\').count() % 2 == 1 {
            self.joined.push_str(&line[..line.len() - 1]);
            return false;
        }
        let joined = std::mem::take(&mut self.joined);
        let line = if joined.is_empty() {
            line
        } else {
            &(joined + line)
        };
        let line = if self.strip_tabs {
            line.trim_start_matches('\t')
        } else {
            line
        };
        line == self.delimiter
    }
}

/// parse, for text that starts on line first_line of its script, to run: each command gets its
/// line (Command::line) counted from there, and an error makes its line the current one
/// (crate::lineno), so the message says where it is (for an unexpected end, where the text
/// ends).  The text is all there is, so as in sh its end ends a here-document, and a backslash
/// at the end is itself.
pub fn parse_at(text: &str, aliases: Aliases, first_line: usize) -> Result<Program> {
    let mut warnings = Vec::new();
    let (result, line, _) = parse_lines(text, aliases, first_line, true, &mut warnings);
    if result.is_err() {
        crate::set_lineno(line);
    } else {
        print_warnings(warnings);
    }
    result
}

/// Print the warnings of a parse that is run (not one that only checks if text is complete, or
/// is done again with more text), each with its line.
fn print_warnings(warnings: Vec<(usize, String)>) {
    let line = crate::lineno();
    for (at, warning) in warnings {
        crate::set_lineno(at);
        errln!("{}: warning: {warning}", crate::msg_prefix());
    }
    crate::set_lineno(line);
}

/// parse_at for the first command line of text only (the and-or lists up to a newline, and the
/// bodies of its here-documents after it), as sh reads a script: returns it and how many bytes
/// of text it took.  Unless whole (the text is all there is), a line that may go on in more
/// text is Incomplete.  Blank lines and comments alone are an empty program.
#[cfg(test)]
pub(crate) fn parse_first(
    text: &str,
    aliases: Aliases,
    first_line: usize,
    whole: bool,
) -> Result<(Program, usize)> {
    parse_first_ending(text, aliases, first_line, whole).0
}

/// parse_first, and how it ended if it ran out of text.
pub(crate) fn parse_first_ending(
    text: &str,
    aliases: Aliases,
    first_line: usize,
    whole: bool,
) -> (Result<(Program, usize)>, Ending) {
    let mut parser = Parser::new(text, aliases, first_line);
    parser.whole = whole;
    parser.one_line = true;
    let result = parser.program(None, &[]);
    let result = parser.incomplete(result).and_then(|mut program| {
        parser.finish(&mut program)?;
        Ok((program, parser.src.script_read()))
    });
    let ending = note_end(&parser, &result);
    if result.is_err() {
        crate::set_lineno(parser.error_line(&result));
    } else {
        print_warnings(parser.warnings);
    }
    (result, ending)
}

/// Text to be expanded as a here-document body is (parameters, `$(...)`, `$((...))` and
/// backslashes before `$`, `` ` `` and `\\`), such as `$PS4`.
pub(crate) fn parse_expandable(text: &str) -> Result<Word> {
    let mut parser = Parser::new(text, &|_| None, crate::lineno());
    let parts = parser.dquoted(true)?;
    let mut word = Word(vec![WordPart::DQuoted(parts)]);
    parser.fill_heredocs_word(&mut word).map(|()| word)
}

/// parse_at, without making the line of an error the current one (it is returned) or printing
/// warnings (they are added to warnings); and how it ended if it ran out of text.
fn parse_lines(
    text: &str,
    aliases: Aliases,
    first_line: usize,
    whole: bool,
    warnings: &mut Vec<(usize, String)>,
) -> (Result<Program>, usize, Ending) {
    let mut parser = Parser::new(text, aliases, first_line);
    parser.whole = whole;
    let result = parser.program(None, &[]);
    let result = parser.incomplete(result).and_then(|mut program| {
        parser.finish(&mut program)?;
        Ok(program)
    });
    let ending = note_end(&parser, &result);
    let line = parser.error_line(&result);
    warnings.append(&mut parser.warnings);
    (result, line, ending)
}

/// Text as written, without its line continuations (as a message shows it).
fn without_continuations(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut chars = text.chars();
    while let Some(ch) = chars.next() {
        match ch {
            '\\' => match chars.next() {
                Some('\n') => {}
                Some(next) => {
                    out.push('\\');
                    out.push(next);
                }
                None => out.push('\\'),
            },
            // (In '...' a backslash is itself.)
            '\'' => {
                out.push('\'');
                for ch in chars.by_ref() {
                    out.push(ch);
                    if ch == '\'' {
                        break;
                    }
                }
            }
            ch => out.push(ch),
        }
    }
    out
}

/// A here-document whose body is read after the next newline.
struct PendingHereDoc {
    id: usize,
    /// The $(...) nesting it is in: its body follows a newline at the same depth.
    depth: usize,
    delimiter: String,
    strip_tabs: bool,
    quoted: bool,
    /// The line of its `<<`.
    line: usize,
    /// An inner $(...) already moved it out (and warned).
    moved: bool,
}

struct Parser<'a> {
    /// The line the text starts on (see parse_at).
    first_line: usize,
    /// The last script position line_at was asked about, and its line (from 0).
    line_at: std::cell::Cell<(usize, usize)>,
    src: Source<'a>,
    aliases: Aliases<'a>,
    /// The id of the next frame pushed on src (see Source::here).
    next_frame: u32,
    /// Here-documents waiting for the next newline.
    pending: Vec<PendingHereDoc>,
    /// Here-document bodies by id; a here-document's target holds its id until it is filled in.
    bodies: Vec<Option<Word>>,
    /// The text is all there is (see parse_at): its end ends a here-document.
    whole: bool,
    /// Parse only the first command line (see parse_first).
    one_line: bool,
    /// Warnings to print if what was parsed runs (see print_warnings).
    /// Warnings, and their lines (see print_warnings).
    warnings: Vec<(usize, String)>,
    /// Was the nesting limit hit?  The error then stands: reading the text another way (see
    /// try_arith) would only hit it again, once more for every level.
    too_deep: bool,
    /// How many `'` arith_expr has met (see try_arith).
    arith_squotes: usize,
    /// Where try_arith found a `((` that is not arithmetic: it doesn't read it as that again
    /// (nested `$((echo $((echo ...`, each level read twice, would take 2^levels).
    not_arith: std::collections::HashSet<(u32, usize)>,
    /// The text ran out where a command could start (see Boundary and LineByLine), in a list
    /// in this many lists (see Mark).  Only for the Incomplete that is the parse's result
    /// (try_arith, which reads text again after one, clears it).
    at_boundary: Option<(Boundary, usize)>,
    /// The lists (program) the parser is in, innermost last: the boundaries after an `&&` or
    /// `||`, and after a `|`, at the end of a line in each (see Boundary::after_operator).
    lists: Vec<(Option<Boundary>, Option<Boundary>)>,
    /// The command about to be read follows an operator: `|` (true), or `&&` or `||` (false).
    after_op: Option<bool>,
    /// How many `((` try_arith is reading as arithmetic (no boundary in one: see LineByLine).
    in_arith: usize,
    /// try_arith read a `((` as commands because the text ran out in it: more text may make it
    /// arithmetic, so the parse has no boundary, and waits for no here-document.
    arith_fell_back: bool,
    /// Room to collect a simple command's words in, kept between commands: each command's
    /// list is then allocated once, at its size.
    scratch_words: Vec<Word>,
    /// What plain_word found last, and where (Source::here): the length of a plain word in
    /// the frame, or None if the word isn't plain.  (Where a command starts, it is asked
    /// several times: for a reserved word, an alias, a function's name.)
    plain_at: std::cell::Cell<Option<PlainAt>>,
    /// What the parse waits for, if it ran out of text in a way that can be checked a line at
    /// a time (see Ending).
    wait: std::cell::RefCell<Option<Wait>>,
    /// The text (all there is) ended in a quote or ${...}: the line it opened on, where the
    /// error is (see error_line).
    eof_line: std::cell::Cell<Option<usize>>,
    /// How many $(...) the parser is inside.
    depth: usize,
    /// Parsing the value of an assignment (x=...): in ${x-word} there, a ~ after a : is expanded
    /// too (as dash).
    assign_value: bool,
}

fn is_blank(ch: char) -> bool {
    ch == ' ' || ch == '\t'
}

/// Characters that end an unquoted word.
fn is_word_end(ch: char) -> bool {
    matches!(
        ch,
        ' ' | '\t' | '\n' | ';' | '&' | '|' | '<' | '>' | '(' | ')'
    )
}

fn is_name_start(ch: char) -> bool {
    ch == '_' || ch.is_ascii_alphabetic()
}

fn is_name_char(ch: char) -> bool {
    ch == '_' || ch.is_ascii_alphanumeric()
}

/// The reserved words (2.4), recognized only where a command starts (and `in` and `do` where
/// for and case expect them).
pub(crate) const RESERVED: [&str; 16] = [
    "{", "}", "if", "then", "else", "elif", "fi", "do", "done", "case", "esac", "while", "until",
    "for", "in", "function",
];

fn syntax_near(token: &str) -> ParseError {
    ParseError::Syntax(format!("syntax error near unexpected token `{token}'"))
}

impl<'a> Parser<'a> {
    fn new(text: &'a str, aliases: Aliases<'a>, first_line: usize) -> Self {
        Self {
            first_line,
            line_at: std::cell::Cell::new((0, 0)),
            src: Source::new(text),
            aliases,
            next_frame: 1,
            pending: Vec::new(),
            bodies: Vec::new(),
            whole: false,
            one_line: false,
            warnings: Vec::new(),
            too_deep: false,
            arith_squotes: 0,
            not_arith: std::collections::HashSet::new(),
            at_boundary: None,
            lists: Vec::new(),
            after_op: None,
            in_arith: 0,
            arith_fell_back: false,
            scratch_words: Vec::new(),
            plain_at: std::cell::Cell::new(None),
            wait: std::cell::RefCell::new(None),
            eof_line: std::cell::Cell::new(None),
            depth: 0,
            assign_value: false,
        }
    }

    fn peek(&self) -> Option<char> {
        self.src.peek()
    }

    fn peek_at(&self, offset: usize) -> Option<char> {
        self.src.peek_at(offset)
    }

    fn looking_at(&self, text: &str) -> bool {
        self.src.looking_at(text)
    }

    fn bump(&mut self) {
        self.src.bump();
    }

    /// Read n characters (all of them part of a token the parser looked ahead at).
    fn bump_n(&mut self, n: usize) {
        self.src.bump_n(n);
    }

    fn frame_id(&mut self) -> u32 {
        self.next_frame += 1;
        self.next_frame - 1
    }

    /// The line (counted from first_line) of a script position.  Lines are counted from the
    /// last place asked about, as commands are parsed in order.
    fn line_at(&self, pos: usize) -> usize {
        let text = self.src.script().as_bytes();
        let (from, line) = self.line_at.get();
        let pos = pos.min(text.len());
        let newlines = |a: usize, b: usize| text[a..b].iter().filter(|&&b| b == b'\n').count();
        let line = if pos >= from {
            line + newlines(from, pos)
        } else {
            line - newlines(pos, from)
        };
        self.line_at.set((pos, line));
        self.first_line + line
    }

    /// The line of the next character.
    fn line(&self) -> usize {
        self.line_at(self.src.script_pos())
    }

    /// The token at the current position, for an error message.
    fn token(&self) -> String {
        for op in [";;", "&&", "||", ";", "&", "|", "(", ")"] {
            if self.looking_at(op) {
                return op.to_string();
            }
        }
        if let Some(word) = self.plain_word() {
            return word.into_owned();
        }
        match self.peek() {
            None | Some('\n') => "newline".to_string(),
            Some(ch) => ch.to_string(),
        }
    }

    /// Skip blanks and a comment (up to, not including, the newline).  An alias's text that is
    /// used up is taken off (see Source::settle).
    fn skip_blanks(&mut self) {
        loop {
            self.src.settle();
            match self.peek() {
                Some(ch) if is_blank(ch) => self.bump(),
                Some('#') => {
                    // A backslash-newline in a comment is text: the comment ends at the newline.
                    while self.peek().is_some_and(|ch| ch != '\n') {
                        self.src.bump_raw();
                    }
                    self.src.normalize();
                }
                _ => return,
            }
        }
    }

    /// A syntax error after the parser came to a line continuation at the end of the text
    /// (where it was reading a token: `>\<newline>`) may not be one once more text follows,
    /// unless the text is all there is.
    fn incomplete<T>(&self, result: Result<T>) -> Result<T> {
        match result {
            Err(ParseError::Syntax(_)) if self.src.continued_at_end() && !self.whole => {
                Err(ParseError::Incomplete)
            }
            result => result,
        }
    }

    /// After the program was read: every here-document needs its body, and a line continued at
    /// the end needs the next line, unless the text is all there is.  Then fill the bodies in.
    fn finish(&mut self, program: &mut Program) -> Result<()> {
        if self.whole {
            self.read_bodies()?;
        } else if !self.pending.is_empty() || self.src.continued_at_end() {
            return Err(ParseError::Incomplete);
        }
        self.fill_heredocs_program(program)
    }

    /// The line to report an error in result at: where the parser stopped, or for an
    /// unexpected end, where the text ends.
    fn error_line<T>(&self, result: &Result<T>) -> usize {
        match result {
            Err(ParseError::Incomplete) => self.line_at(self.src.script().len()),
            Err(ParseError::Syntax(_)) if let Some(line) = self.eof_line.get() => line,
            _ => self.line(),
        }
    }

    /// Consume a newline and read the bodies of the here-documents waiting for it.
    fn newline(&mut self) -> Result<()> {
        self.newline_then_bodies()?;
        self.src.normalize();
        Ok(())
    }

    /// newline, leaving what follows as it is (a line continuation there is not skipped).
    fn newline_then_bodies(&mut self) -> Result<()> {
        // A body starts right after the newline: a line continuation there is its text if its
        // delimiter is quoted.
        self.src.bump_raw();
        self.read_bodies()
    }

    /// Read the bodies of the here-documents waiting (here, after a newline).
    fn read_bodies(&mut self) -> Result<()> {
        if self.pending.is_empty() {
            return Ok(());
        }
        let (here, other) = std::mem::take(&mut self.pending)
            .into_iter()
            .partition(|heredoc| heredoc.depth == self.depth);
        self.pending = other;
        for heredoc in here {
            let body = self.heredoc_body(&heredoc)?;
            self.bodies[heredoc.id] = Some(body);
        }
        Ok(())
    }

    /// Skip blanks, comments and newlines (after `&&`, `||` and `|`, and between commands).
    fn skip_linebreaks(&mut self) -> Result<()> {
        loop {
            self.skip_blanks();
            if self.peek() == Some('\n') {
                self.newline()?;
            } else {
                return Ok(());
            }
        }
    }

    /// program: and-or lists separated by `;`, `&` or newlines, up to the end of the text or
    /// (for a subshell or `$(...)`) the closing `)`, or (in a compound command) one of the
    /// reserved words in ends where a command would start, or `;;` if ends has it.  The
    /// closing `)` or word is not consumed.
    fn program(&mut self, close: Option<char>, ends: &[&str]) -> Result<Program> {
        self.lists.push((
            Boundary::after_operator(close, ends, false),
            Boundary::after_operator(close, ends, true),
        ));
        let program = self.list(close, ends);
        self.lists.pop();
        program
    }

    /// Could more text go on from here as from a fresh start (see Boundary)?  The text ends
    /// after a whole line of its own, with nothing pending.
    fn at_fresh_line(&self) -> bool {
        !self.whole
            && self.in_arith == 0
            && !self.arith_fell_back
            && self.pending.is_empty()
            && !self.src.continued_at_end()
            && self.src.at_script_end()
            && self.src.after_script_newline()
    }

    /// See program.
    fn list(&mut self, close: Option<char>, ends: &[&str]) -> Result<Program> {
        let mut items = Vec::new();
        let first_line_only = self.one_line && close.is_none() && ends.is_empty();
        loop {
            if first_line_only && !items.is_empty() {
                // The line ends here (at a newline of the text, not of an alias), or goes on
                // after a ; or &.
                let mut line_ends = false;
                loop {
                    self.skip_blanks();
                    match self.peek() {
                        Some('\n') if self.src.in_script() => {
                            self.newline_then_bodies()?;
                            line_ends = true;
                            break;
                        }
                        // An alias's newline: the line goes on.
                        Some('\n') => self.newline()?,
                        None if !self.whole => return Err(ParseError::Incomplete),
                        _ => break,
                    }
                }
                if line_ends {
                    break;
                }
            }
            self.skip_linebreaks()?;
            match self.peek() {
                None if close.is_some() || !ends.is_empty() => {
                    self.at_boundary = Boundary::in_list(close, ends, items.is_empty())
                        .filter(|_| self.at_fresh_line())
                        .map(|boundary| (boundary, self.lists.len() - 1));
                    return Err(ParseError::Incomplete);
                }
                // More text could go on with the line (a comment or word cut short).
                None if first_line_only
                    && !self.whole
                    && self.src.started()
                    && !self.src.after_script_newline() =>
                {
                    return Err(ParseError::Incomplete);
                }
                None => break,
                Some(ch) if Some(ch) == close => break,
                _ => {}
            }
            // An alias can stand for the word that ends the list (alias end=fi), or for nothing
            // (alias a=''): then the line is empty.
            if self.command_aliases() && matches!(self.peek(), None | Some('\n')) {
                continue;
            }
            if ends.contains(&";;") && self.case_arm_end()
                || self
                    .reserved_word()
                    .is_some_and(|word| ends.contains(&word))
            {
                break;
            }
            let and_or = self.and_or()?;
            self.skip_blanks();
            let background = match self.peek() {
                Some('&') => {
                    self.bump();
                    true
                }
                Some(';') if ends.contains(&";;") && self.case_arm_end() => false,
                // `;&` is one token in bash (a case fall-through), not `;` then `&>file`.
                Some(';') if self.peek_at(1) == Some('&') => return Err(syntax_near(";&")),
                Some(';') if self.peek_at(1) != Some(';') => {
                    self.bump();
                    false
                }
                None | Some('\n') => false,
                Some(ch) if Some(ch) == close => false,
                // The word that ends the list needs no separator after a compound command
                // (`if (a) then`, `{ { a; } }`).
                _ if self
                    .reserved_word()
                    .is_some_and(|word| ends.contains(&word)) =>
                {
                    false
                }
                _ => return Err(syntax_near(&self.token())),
            };
            items.push(ListItem { and_or, background });
        }
        items.shrink_to_fit();
        Ok(Program(items))
    }

    fn and_or(&mut self) -> Result<AndOr> {
        let first = self.pipeline()?;
        let mut rest = Vec::new();
        loop {
            self.skip_blanks();
            let op = if self.looking_at("&&") {
                AndOrOp::And
            } else if self.looking_at("||") {
                AndOrOp::Or
            } else {
                return Ok(AndOr { first, rest });
            };
            self.bump_n(2);
            self.linebreak_aliases()?;
            self.after_op = Some(false);
            rest.push((op, self.pipeline()?));
        }
    }

    fn pipeline(&mut self) -> Result<Pipeline> {
        self.skip_blanks();
        // `! ! cmd` is cmd (as bash).
        let mut bang = false;
        while self.at_bang() {
            bang = !bang;
            self.after_op = None;
            self.bump();
            // A command starts here: an alias too (`alias not='! '; not not cmd`, as bash).
            self.command_aliases();
            self.skip_blanks();
            // A pipeline follows (`!` alone, or `! | cmd`, is an error, as in bash and dash).
            if matches!(self.peek(), Some('\n' | ';' | '&' | '|' | ')')) && !self.at_out_err() {
                return Err(syntax_near(&self.token()));
            }
        }
        let mut commands = vec![self.command()?];
        loop {
            self.skip_blanks();
            if self.peek() == Some('|') && self.peek_at(1) != Some('|') {
                // `|&` is one token in bash (stdout and stderr into the pipe), which this shell
                // doesn't have: not `|` then `&>file`.
                if self.peek_at(1) == Some('&') {
                    return Err(syntax_near("|&"));
                }
                self.bump();
                self.linebreak_aliases()?;
                // Only a pipeline starts with `!`, not a command in one.
                if self.at_bang() {
                    return Err(syntax_near("!"));
                }
                self.after_op = Some(true);
                commands.push(self.command()?);
            } else {
                return Ok(Pipeline { bang, commands });
            }
        }
    }

    /// Is `&>` (or `&>>`) next: a redirection, not the `&` operator?
    fn at_out_err(&self) -> bool {
        self.peek() == Some('&') && self.peek_at(1) == Some('>')
    }

    /// Is the `!` reserved word next?  A word of its own: `!` then a blank, a newline, the end
    /// or an operator (but not !x, or `!=`).
    fn at_bang(&self) -> bool {
        self.peek() == Some('!')
            && self.peek_at(1).is_none_or(|ch| {
                is_blank(ch) || matches!(ch, '\n' | ';' | '&' | '|' | '(' | ')' | '<' | '>')
            })
    }

    fn command(&mut self) -> Result<Command> {
        if crate::stack::low() {
            self.too_deep = true;
            return Err(ParseError::Syntax(crate::stack::TOO_DEEP.into()));
        }
        let after_op = self.after_op.take();
        // A blank-ended alias before this command says nothing about its words.
        self.src.take_after_blank_alias();
        // Substitute an alias for the command name first: its text can start a subshell.
        self.command_aliases();
        let line = self.line();
        let kind = match self.peek() {
            None => {
                if let Some(pipe) = after_op
                    && let Some(&(and_or, piped)) = self.lists.last()
                {
                    self.at_boundary = if pipe { piped } else { and_or }
                        .filter(|_| self.at_fresh_line())
                        .map(|boundary| (boundary, self.lists.len() - 1));
                }
                return Err(ParseError::Incomplete);
            }
            _ if let Some(word) = self.reserved_word() => {
                // Only some start a command (the error is at the word, not after it).
                if !matches!(
                    word,
                    "{" | "if" | "while" | "until" | "for" | "case" | "function"
                ) {
                    return Err(syntax_near(word));
                }
                self.bump_n(word.len());
                self.compound(word)?
            }
            // name() compound-command
            _ if let Some((name, length)) = self.function_head() => {
                self.bump_n(length);
                let body = self.function_body()?;
                return Ok(Command {
                    kind: CommandKind::FuncDef {
                        name,
                        body: Rc::new(body),
                    },
                    redirects: Vec::new(),
                    line,
                });
            }
            // (( expression )) (bash), unless it is a subshell in a subshell: ((a) | b).
            Some('(')
                if self.peek_at(1) == Some('(')
                    && let Some(expr) = self.try_arith()? =>
            {
                CommandKind::Arith(expr)
            }
            Some('(') => {
                self.bump();
                let program = self.program(Some(')'), &[])?;
                if program.0.is_empty() {
                    return Err(syntax_near(")"));
                }
                self.bump();
                CommandKind::Subshell(program)
            }
            // `&>file cmd`: a redirection starts the command (bash; `cmd &>file` too).
            Some('&') if self.at_out_err() => return self.simple_command(line),
            Some(';' | '&' | '|' | ')' | '\n') => return Err(syntax_near(&self.token())),
            Some(_) => return self.simple_command(line),
        };
        let mut redirects = Vec::new();
        loop {
            self.skip_blanks();
            if let Some(redirect) = self.redirect()? {
                redirects.push(redirect);
            } else if redirects.is_empty() && self.reserved_word().is_some() {
                // `if (a) then`: the list it ends decides if the word belongs there.  Not
                // after a redirection: `(a) >f then` is an error, as in sh.
                break;
            } else if self.peek().is_some_and(|ch| !is_word_end(ch)) {
                // The word as written.
                let start = self.src.spot();
                let word = self.word(false)?;
                let text = match self.src.text_since(start) {
                    Some(text) => without_continuations(text),
                    None => super::ast::try_text(&word).unwrap_or_default(),
                };
                return Err(syntax_near(&text));
            } else {
                break;
            }
        }
        Ok(Command {
            kind,
            redirects,
            line,
        })
    }

    /// Substitute aliases for the word here, where a command starts (after blanks), until it is
    /// not an alias.  A reserved word is not an alias.  Returns true if one was substituted.
    fn command_aliases(&mut self) -> bool {
        let mut substituted = false;
        loop {
            self.skip_blanks();
            if self.reserved_word().is_some() {
                return substituted;
            }
            let Some(name) = self.plain_word() else {
                return substituted;
            };
            // 2>f: the 2 is a redirection's fd, not a word.
            if self.io_number().is_some() {
                return substituted;
            }
            let length = name.chars().count();
            let origin = self.src.script_pos();
            let Some(value) = self.alias_value(&name) else {
                return substituted;
            };
            let name = name.into_owned();
            self.bump_n(length);
            let id = self.frame_id();
            self.src.push_alias(&name, value, origin, id);
            substituted = true;
        }
    }

    /// The text of name's alias, if it has one and it is not being substituted already (an
    /// alias is not substituted inside its own text).
    fn alias_value(&self, name: &str) -> Option<String> {
        if self.src.alias_active(name) {
            return None;
        }
        (self.aliases)(name)
    }

    /// After `|`, `&&` or `||`: skip newlines, and the newlines after an alias for nothing
    /// (`a | b<newline>cat` with alias b=' ' is `a | cat`).
    fn linebreak_aliases(&mut self) -> Result<()> {
        loop {
            self.skip_linebreaks()?;
            if !(self.command_aliases() && self.peek() == Some('\n')) {
                return Ok(());
            }
        }
    }

    /// The reserved word here, if there is one (a plain word that is one of RESERVED).
    fn reserved_word(&self) -> Option<&'static str> {
        let word = self.plain_word()?;
        RESERVED.into_iter().find(|reserved| *reserved == word)
    }

    /// Consume the reserved word `word` (after any newlines), or fail.
    fn expect(&mut self, word: &str) -> Result<()> {
        self.skip_linebreaks()?;
        // then, do and the rest are where a command starts, so an alias can stand for them;
        // `in` is not.
        if word != "in" {
            self.command_aliases();
        }
        match self.reserved_word() {
            Some(found) if found == word => {
                self.bump_n(word.len());
                Ok(())
            }
            _ if self.peek().is_none() => Err(ParseError::Incomplete),
            _ => Err(syntax_near(&self.token())),
        }
    }

    /// A compound command's list, up to one of the reserved words in ends: it must not be
    /// empty.
    fn body(&mut self, ends: &[&str]) -> Result<Program> {
        let program = self.program(None, ends)?;
        if program.0.is_empty() {
            return Err(syntax_near(&self.token()));
        }
        Ok(program)
    }

    /// The rest of a compound command after its first reserved word (2.9.4).
    fn compound(&mut self, word: &str) -> Result<CommandKind> {
        Ok(match word {
            "function" => self.function_keyword()?,
            "{" => {
                let body = self.body(&["}"])?;
                self.expect("}")?;
                CommandKind::Group(body)
            }
            "if" => {
                let mut branches = Vec::new();
                let mut otherwise = None;
                loop {
                    let cond = self.body(&["then"])?;
                    self.expect("then")?;
                    branches.push((cond, self.body(&["elif", "else", "fi"])?));
                    match self.reserved_word() {
                        Some("elif") => self.bump_n(4),
                        Some("else") => {
                            self.bump_n(4);
                            otherwise = Some(self.body(&["fi"])?);
                            break;
                        }
                        _ => break,
                    }
                }
                self.expect("fi")?;
                CommandKind::If {
                    branches,
                    otherwise,
                }
            }
            "while" | "until" => {
                let cond = self.body(&["do"])?;
                self.expect("do")?;
                let body = self.body(&["done"])?;
                self.expect("done")?;
                CommandKind::Loop {
                    until: word == "until",
                    cond,
                    body: Box::new(body),
                }
            }
            "for" => self.for_loop()?,
            "case" => self.case()?,
            _ => return Err(syntax_near(word)),
        })
    }

    /// `name ( )` here (a function definition): the name and how many characters it all is.
    /// As bash, any plain word without `=` is a name (`git-clean() { ...; }`).
    fn function_head(&self) -> Option<(String, usize)> {
        let name = self.plain_word()?;
        if name.contains('=') {
            return None;
        }
        let mut ahead = self.src.ahead().skip(name.chars().count());
        let mut length = name.chars().count();
        let mut next = ahead.next();
        for want in ['(', ')'] {
            while next.is_some_and(is_blank) {
                length += 1;
                next = ahead.next();
            }
            if next != Some(want) {
                return None;
            }
            length += 1;
            next = ahead.next();
        }
        Some((name.into_owned(), length))
    }

    /// A function's body (after any newlines): a compound command, with its redirections.
    fn function_body(&mut self) -> Result<Command> {
        self.skip_linebreaks()?;
        match self.peek() {
            None => return Err(ParseError::Incomplete),
            Some('(') => {}
            _ if matches!(
                self.reserved_word(),
                Some("{" | "if" | "while" | "until" | "for" | "case")
            ) => {}
            _ => return Err(syntax_near(&self.token())),
        }
        self.command()
    }

    /// `function name [()] compound-command` (bash) after the `function`.
    fn function_keyword(&mut self) -> Result<CommandKind> {
        self.skip_blanks();
        let Some(name) = self.plain_word().map(std::borrow::Cow::into_owned) else {
            return match self.peek() {
                None => Err(ParseError::Incomplete),
                _ => Err(syntax_near(&self.token())),
            };
        };
        if name.contains('=') || RESERVED.contains(&name.as_str()) {
            return Err(syntax_near(&name));
        }
        match self.function_head() {
            Some((_, length)) => self.bump_n(length),
            None => self.bump_n(name.chars().count()),
        }
        let body = self.function_body()?;
        Ok(CommandKind::FuncDef {
            name,
            body: Rc::new(body),
        })
    }

    /// `for (( init; cond; step ))` after the `((`, then `do list; done`.
    fn arith_for(&mut self) -> Result<CommandKind> {
        let mut exprs = Vec::new();
        for i in 0..3 {
            // A third `;` is an error too.
            let (expr, at_semicolon) = self.arith_expr(true)?;
            if at_semicolon != (i < 2) {
                return Err(syntax_near(if at_semicolon { ";" } else { "))" }));
            }
            exprs.push(expr);
        }
        self.skip_blanks();
        if self.peek() == Some(';') {
            self.bump();
        }
        self.expect("do")?;
        let body = self.body(&["done"])?;
        self.expect("done")?;
        let step = exprs.pop().unwrap_or_default();
        let cond = exprs.pop().unwrap_or_default();
        let init = exprs.pop().unwrap_or_default();
        Ok(CommandKind::ArithFor(Box::new(super::ast::ArithFor {
            init,
            cond,
            step,
            body,
        })))
    }

    /// `for name [in word...]; do list; done` after the `for`.
    fn for_loop(&mut self) -> Result<CommandKind> {
        self.skip_blanks();
        if self.looking_at("((") {
            self.bump_n(2);
            return self.arith_for();
        }
        let Some(name) = self.plain_word().map(std::borrow::Cow::into_owned) else {
            return match self.peek() {
                None => Err(ParseError::Incomplete),
                _ => Err(syntax_near(&self.token())),
            };
        };
        if !name.chars().next().is_some_and(is_name_start) || !name.chars().all(is_name_char) {
            return Err(ParseError::Syntax(format!(
                "`{name}': not a valid identifier"
            )));
        }
        self.bump_n(name.len());
        self.skip_blanks();
        let mut words = None;
        if self.peek() == Some(';') {
            self.bump();
        } else {
            self.skip_linebreaks()?;
            if self.reserved_word() == Some("in") {
                self.bump_n(2);
                let mut list = Vec::new();
                loop {
                    self.skip_blanks();
                    match self.peek() {
                        None => return Err(ParseError::Incomplete),
                        Some(';') if self.peek_at(1) != Some(';') => {
                            self.bump();
                            break;
                        }
                        Some('\n') => {
                            self.newline()?;
                            break;
                        }
                        Some(ch) if is_word_end(ch) => return Err(syntax_near(&self.token())),
                        _ => list.push(self.word(false)?),
                    }
                }
                words = Some(list);
            }
        }
        self.expect("do")?;
        let body = self.body(&["done"])?;
        self.expect("done")?;
        Ok(CommandKind::For {
            name: name.into_boxed_str(),
            words,
            body: Box::new(body),
        })
    }

    /// `case word in [(]pattern[|pattern]...) list;; ... esac` after the `case`.
    fn case(&mut self) -> Result<CommandKind> {
        self.skip_blanks();
        match self.peek() {
            None => return Err(ParseError::Incomplete),
            Some(ch) if is_word_end(ch) => return Err(syntax_near(&self.token())),
            _ => {}
        }
        let word = self.word(false)?;
        self.expect("in")?;
        let mut arms = Vec::new();
        loop {
            self.skip_linebreaks()?;
            if self.reserved_word() == Some("esac") {
                self.bump_n(4);
                break;
            }
            if self.peek() == Some('(') {
                self.bump();
            }
            let mut patterns = Vec::new();
            loop {
                self.skip_blanks();
                match self.peek() {
                    None => {
                        // Before an arm's first pattern.
                        if patterns.is_empty() {
                            let boundary = Boundary::After {
                                start: "case _ in\n",
                                nested: true,
                            };
                            self.at_boundary =
                                self.at_fresh_line().then_some((boundary, self.lists.len()));
                        }
                        return Err(ParseError::Incomplete);
                    }
                    Some(ch) if is_word_end(ch) => return Err(syntax_near(&self.token())),
                    _ => patterns.push(self.word(false)?),
                }
                self.skip_blanks();
                match self.peek() {
                    Some('|') => self.bump(),
                    Some(')') => {
                        self.bump();
                        break;
                    }
                    None => return Err(ParseError::Incomplete),
                    _ => return Err(syntax_near(&self.token())),
                }
            }
            let body = self.program(None, &["esac", ";;"])?;
            let end = if self.looking_at(";;&") {
                self.bump_n(3);
                CaseEnd::Continue
            } else if self.looking_at(";;") {
                self.bump_n(2);
                CaseEnd::Break
            } else if self.looking_at(";&") {
                self.bump_n(2);
                CaseEnd::FallThrough
            } else {
                self.expect("esac")?;
                arms.push(CaseArm {
                    patterns,
                    body,
                    end: CaseEnd::Break,
                });
                break;
            };
            arms.push(CaseArm {
                patterns,
                body,
                end,
            });
        }
        Ok(CommandKind::Case { word, arms })
    }

    /// Is a case arm's end (`;;`, `;&` or `;;&`) here?
    fn case_arm_end(&self) -> bool {
        self.looking_at(";;") || self.looking_at(";&")
    }

    /// The word here if it is plain text (no quotes, $, ` or \\), else None.
    fn plain_word(&self) -> Option<std::borrow::Cow<'_, str>> {
        // Most often it ends in the frame, with no backslash (a line continuation) in it.
        let rest = self.src.rest_of_frame();
        let here = self.src.here();
        if let Some((at, len)) = self.plain_at.get()
            && at == here
            && !rest.is_empty()
        {
            return len.map(|len| rest[..len].into());
        }
        for (i, ch) in rest.char_indices() {
            if is_word_end(ch) {
                let len = (i > 0).then_some(i);
                self.plain_at.set(Some((here, len)));
                return len.map(|len| rest[..len].into());
            }
            match ch {
                '\\' => break,
                '\'' | '"' | '$' | '`' => {
                    self.plain_at.set(Some((here, None)));
                    return None;
                }
                _ => {}
            }
        }
        let mut word = String::new();
        for ch in self.src.ahead() {
            if is_word_end(ch) {
                break;
            }
            if matches!(ch, '\'' | '"' | '\\' | '$' | '`') {
                return None;
            }
            word.push(ch);
        }
        (!word.is_empty()).then_some(word.into())
    }

    /// A simple command, on line.
    fn simple_command(&mut self, line: usize) -> Result<Command> {
        let mut assigns = Vec::new();
        // (A word may be a command substitution with commands of its own: they take their
        // own room.)
        let mut words = std::mem::take(&mut self.scratch_words);
        let mut redirects = Vec::new();
        // An alias was just substituted for a word: the first word of its text is checked too.
        let mut substituted = false;
        loop {
            self.skip_blanks();
            // Right after the text of an alias that ends with a blank: this word is checked
            // for an alias too (if it is a word, not a redirection).
            let after_alias = self.src.take_after_blank_alias() || std::mem::take(&mut substituted);
            if let Some(redirect) = self.redirect()? {
                redirects.push(redirect);
                continue;
            }
            match self.peek() {
                None | Some('\n' | ';' | '&' | '|' | ')') => break,
                Some('(') => return Err(syntax_near("(")),
                _ => {}
            }
            let origin = self.src.script_pos();
            // A command's assignments, or the arguments of a declaration utility (also after
            // `command`): a tilde after = is expanded there (export NAME=~/x).
            let assignment_place = words.is_empty()
                || words
                    .iter()
                    .find(|word| word.as_literal() != Some("command"))
                    .is_some_and(|word| {
                        matches!(word.as_literal(), Some("export" | "readonly" | "local"))
                    });
            let word = self.word(assignment_place)?;
            if (words.is_empty() || after_alias)
                && let Some(name) = word.as_literal()
                && let Some(value) = self.alias_value(name)
            {
                let id = self.frame_id();
                self.src.push_alias(name, value, origin, id);
                substituted = true;
                continue;
            }
            if words.is_empty()
                && let Some(assign) = assignment(&word)
            {
                assigns.push(assign);
                continue;
            }
            words.push(word);
        }
        // (A big script's tree is mostly simple commands: no room left over in them.)
        let mut used = Vec::with_capacity(words.len());
        used.append(&mut words);
        self.scratch_words = words;
        let words = used;
        assigns.shrink_to_fit();
        redirects.shrink_to_fit();
        Ok(Command {
            kind: CommandKind::Simple { assigns, words },
            redirects,
            line,
        })
    }

    /// A redirection at the current position, if there is one.
    fn redirect(&mut self) -> Result<Option<Redirect>> {
        // (Most words aren't: an IO number or an operator starts one.)
        if !matches!(self.peek(), Some('<' | '>' | '&' | '0'..='9')) {
            return Ok(None);
        }
        let fd = self.io_number().map(|(fd, digits)| {
            self.bump_n(digits);
            fd
        });
        let ops = [
            ("<<<", RedirOp::HereString),
            ("<<-", RedirOp::HereDocTabs),
            ("<<", RedirOp::HereDoc),
            ("<>", RedirOp::InOut),
            ("<&", RedirOp::DupIn),
            ("<", RedirOp::In),
            (">>", RedirOp::Append),
            (">&", RedirOp::DupOut),
            (">|", RedirOp::Clobber),
            (">", RedirOp::Out),
            ("&>>", RedirOp::AppendOutErr),
            ("&>", RedirOp::OutErr),
        ];
        let Some((text, op)) = ops.into_iter().find(|(text, _)| self.looking_at(text)) else {
            return Ok(None);
        };
        self.bump_n(text.len());
        self.skip_blanks();
        // (`2>2>f`: the second 2 is a file descriptor too, not the target.  After `>&` and
        // `<&` it is the target, as bash: `2>&1>f`.)
        let dup = matches!(op, RedirOp::DupOut | RedirOp::DupIn);
        if self.peek().is_none_or(is_word_end) || (!dup && self.io_number().is_some()) {
            return Err(syntax_near(&self.token()));
        }
        let target = self.word(false)?;
        let mut delimiter = None;
        let target = if matches!(op, RedirOp::HereDoc | RedirOp::HereDocTabs) {
            let id = self.bodies.len();
            self.bodies.push(None);
            let text = literal_text(&target);
            delimiter = Some(text.clone().into_boxed_str());
            self.pending.push(PendingHereDoc {
                id,
                depth: self.depth,
                delimiter: text,
                strip_tabs: op == RedirOp::HereDocTabs,
                line: self.line(),
                moved: false,
                quoted: target
                    .0
                    .iter()
                    .any(|part| matches!(part, WordPart::Quoted(_) | WordPart::DQuoted(_))),
            });
            Word(vec![WordPart::Lit(id.to_string())])
        } else {
            target
        };
        Ok(Some(Redirect {
            fd,
            op,
            target,
            delimiter,
        }))
    }

    /// A file descriptor number before a redirection here (digits, then `<` or `>`), and how
    /// many digits: as bash, digits that don't fit in an int are a word (dash takes only one
    /// digit).
    fn io_number(&self) -> Option<(i32, usize)> {
        let digits = self.src.ahead().take_while(char::is_ascii_digit).count();
        if digits == 0 || !matches!(self.peek_at(digits), Some('<' | '>')) {
            return None;
        }
        let fd: String = self.src.ahead().take(digits).collect();
        fd.parse().ok().map(|fd| (fd, digits))
    }

    /// Read a word (the caller has checked that one starts here).  assignment_place: a word that
    /// starts with NAME= is an assignment, where a tilde after the first = or a : is expanded.
    fn word(&mut self, assignment_place: bool) -> Result<Word> {
        // Most words are plain text that ends in the frame: read at once, in one allocation.
        let rest = self.src.rest_of_frame();
        if let Some(end) =
            rest.find(|ch| is_word_end(ch) || matches!(ch, '\\' | '\'' | '"' | '$' | '`' | '~'))
            && end > 0
            && rest[end..].starts_with(is_word_end)
        {
            let text = rest[..end].to_string();
            self.src.skip_text(end);
            return Ok(Word(vec![WordPart::Lit(text)]));
        }
        let mut parts = Vec::new();
        let mut lit = String::new();
        let mut assign_like = false;
        // The length of lit just after the first = of NAME=.
        let mut value_start = None;
        while let Some(ch) = self.peek() {
            if is_word_end(ch) {
                break;
            }
            let part = match ch {
                '\\' => {
                    self.bump();
                    match self.peek() {
                        // At the end of all the text, a backslash is itself (as sh).
                        None if self.whole => WordPart::Quoted("\\".into()),
                        None => return Err(ParseError::Incomplete),
                        Some(ch) => {
                            self.bump();
                            WordPart::Quoted(ch.to_string())
                        }
                    }
                }
                '\'' => WordPart::Quoted(self.single_quoted()?),
                '"' => {
                    self.bump();
                    WordPart::DQuoted(self.dquoted(false)?)
                }
                '$' => {
                    let outer = std::mem::replace(&mut self.assign_value, assign_like);
                    let part = self.dollar(false);
                    self.assign_value = outer;
                    part?
                }
                '`' => self.backquote(false)?,
                // In an assignment's value: at its start (nothing expanded or quoted before:
                // lit restarts after each), or after a `:`.
                '~' if (parts.is_empty() && lit.is_empty())
                    || (assign_like
                        && ((parts.is_empty() && Some(lit.len()) == value_start)
                            || lit.ends_with(':'))) =>
                {
                    match self.tilde(assign_like, false) {
                        Some(part) => part,
                        None => {
                            self.bump();
                            lit.push('~');
                            continue;
                        }
                    }
                }
                _ => {
                    self.bump();
                    lit.push(ch);
                    if ch == '=' && assignment_place && parts.is_empty() && value_start.is_none() {
                        value_start = Some(lit.len());
                        assign_like = lit[..lit.len() - 1]
                            .chars()
                            .next()
                            .is_some_and(is_name_start)
                            && lit[..lit.len() - 1].chars().all(is_name_char);
                    }
                    continue;
                }
            };
            if !lit.is_empty() {
                parts.push(WordPart::Lit(std::mem::take(&mut lit)));
            }
            parts.push(part);
        }
        if !lit.is_empty() {
            lit.shrink_to_fit();
            parts.push(WordPart::Lit(lit));
        }
        parts.shrink_to_fit();
        Ok(Word(parts))
    }

    /// '...' at the opening quote: the text up to the closing quote (consumed), with nothing
    /// special in it.
    fn single_quoted(&mut self) -> Result<String> {
        let line = self.line();
        self.src.bump_raw();
        let mut text = String::new();
        loop {
            match self.peek() {
                None => return Err(self.in_quote('\'', line)),
                Some('\'') => {
                    self.bump();
                    return Ok(text);
                }
                Some(ch) => {
                    text.push(ch);
                    self.src.bump_raw();
                }
            }
        }
    }

    /// ~ or ~user at the current position (a ~ followed by a name up to a / or the end of the
    /// word, or the } of ${...} in_braces), or None if it is just a ~.
    fn tilde(&mut self, assign_like: bool, in_braces: bool) -> Option<WordPart> {
        let mut user = String::new();
        for ch in self.src.ahead().skip(1) {
            if ch == '/'
                || (in_braces && ch == '}')
                || is_word_end(ch)
                || (assign_like && ch == ':')
            {
                break;
            }
            if !(is_name_char(ch) || ch == '.' || ch == '-') {
                return None;
            }
            user.push(ch);
        }
        self.bump_n(1 + user.len());
        Some(WordPart::Tilde(user))
    }

    /// The inside of "..." after the opening quote, up to and including the closing quote; or
    /// (heredoc) a here-document body up to the end of the text.  Inside, $ and ` are special
    /// and a backslash quotes only $ ` " \ and newline.
    fn dquoted(&mut self, heredoc: bool) -> Result<Vec<WordPart>> {
        let line = self.line();
        let mut parts = Vec::new();
        let mut text = String::new();
        loop {
            let Some(ch) = self.peek() else {
                if heredoc {
                    break;
                }
                return Err(self.in_quote('"', line));
            };
            let part = match ch {
                '"' if !heredoc => {
                    self.bump();
                    break;
                }
                '\\' => {
                    self.bump();
                    match self.peek() {
                        Some(next @ ('$' | '`' | '\\')) => {
                            text.push(next);
                            self.bump();
                        }
                        Some('"') if !heredoc => {
                            text.push('"');
                            self.bump();
                        }
                        // Itself, and the character after it is read as usual.
                        _ => text.push('\\'),
                    }
                    continue;
                }
                '$' => self.dollar(true)?,
                '`' => self.backquote(true)?,
                _ => {
                    text.push(ch);
                    self.bump();
                    continue;
                }
            };
            if !text.is_empty() {
                parts.push(WordPart::Quoted(std::mem::take(&mut text)));
            }
            parts.push(part);
        }
        if !text.is_empty() {
            parts.push(WordPart::Quoted(text));
        }
        Ok(parts)
    }

    /// An expansion starting with $ (or a lone $).  In "..." (dquoted), $'...' and $"..." are not
    /// special.
    fn dollar(&mut self, dquoted: bool) -> Result<WordPart> {
        if crate::stack::low() {
            self.too_deep = true;
            return Err(ParseError::Syntax(crate::stack::TOO_DEEP.into()));
        }
        self.bump();
        let param = |name: String| {
            WordPart::Param(Box::new(Param {
                name,
                op: None,
                length: false,
                braces: false,
            }))
        };
        Ok(match self.peek() {
            // $((cmd) ...) is a command substitution of a subshell, as in bash.
            Some('(') if self.peek_at(1) == Some('(') => match self.try_arith()? {
                Some(expr) => WordPart::Arith(expr),
                None => self.command_subst()?,
            },
            Some('(') => self.command_subst()?,
            Some('{') => {
                self.bump();
                self.brace_param(dquoted)?
            }
            Some('\'') if !dquoted => WordPart::Quoted(self.ansi_c()?),
            Some('"') if !dquoted => {
                self.bump();
                WordPart::DQuoted(self.dquoted(false)?)
            }
            Some(ch) if is_name_start(ch) => {
                let mut name = String::new();
                while let Some(ch) = self.peek().filter(|&ch| is_name_char(ch)) {
                    name.push(ch);
                    self.bump();
                }
                param(name)
            }
            Some(ch @ ('0'..='9' | '?' | '$' | '!' | '#' | '@' | '*' | '-')) => {
                self.bump();
                param(ch.to_string())
            }
            _ => WordPart::Lit("$".to_string()),
        })
    }

    /// $( program ) from the (.
    fn command_subst(&mut self) -> Result<WordPart> {
        self.bump();
        self.depth += 1;
        let program = self.program(Some(')'), &[]);
        self.depth -= 1;
        let program = program?;
        // A here-document whose body didn't start before the `)` (`$(cat <<E)`) takes the
        // lines after the newline that ends the command around it, as in bash (which warns).
        let mut unterminated = 0;
        for heredoc in &mut self.pending {
            if heredoc.depth > self.depth {
                heredoc.depth = self.depth;
                // (Once, by the innermost $(...), as bash.)
                if !heredoc.moved {
                    heredoc.moved = true;
                    unterminated += 1;
                }
            }
        }
        if unterminated > 0 {
            self.warnings.push((
                self.line(),
                format!("command substitution: {unterminated} unterminated here-document"),
            ));
        }
        self.bump();
        Ok(WordPart::CmdSubst(program))
    }

    /// `(( expression ))` at a `((` (of `$((` or the `((` command), if it is one: None, with
    /// nothing consumed, if bash would read it as a subshell (an unmatched `)` before the
    /// `))`).
    fn try_arith(&mut self) -> Result<Option<Word>> {
        let here = self.src.here();
        if self.not_arith.contains(&here) {
            return Ok(None);
        }
        let start = self.src.clone();
        let (pending, bodies, warnings, squotes) = (
            self.pending.len(),
            self.bodies.len(),
            self.warnings.len(),
            self.arith_squotes,
        );
        self.bump_n(2);
        self.in_arith += 1;
        let result = self.arith_expr(false);
        self.in_arith -= 1;
        match result {
            Ok((expr, _)) => Ok(Some(expr)),
            // Not arithmetic.  Nor if it never ends after a `'`: that quotes in a command
            // (`$((echo ')') )`), and is an error in arithmetic anyway.
            Err(err)
                if !self.too_deep
                    && match err {
                        ParseError::Syntax(_) => true,
                        ParseError::Incomplete => self.arith_squotes > squotes,
                    } =>
            {
                // Read it again as commands, from where it started: aliases substituted on the
                // way are taken back, and here-documents met are read again (one the text ran
                // out in is waited for only if that reading runs out in it too).
                *self.wait.borrow_mut() = None;
                self.eof_line.set(None);
                self.arith_squotes = squotes;
                self.at_boundary = None;
                self.arith_fell_back |=
                    matches!(err, ParseError::Incomplete) || self.src.continued_at_end();
                self.src = start;
                self.pending.truncate(pending);
                self.bodies.truncate(bodies);
                self.warnings.truncate(warnings);
                self.not_arith.insert(here);
                Ok(None)
            }
            Err(ParseError::Incomplete) => {
                // Only a line that may end or break the arithmetic changes that (a long
                // `((...) &&` on a pipe isn't parsed again for every line).
                if self.wait.borrow().is_none()
                    && !self.arith_fell_back
                    && !self.whole
                    && !self.too_deep
                {
                    *self.wait.borrow_mut() = Some(Wait::Arith);
                }
                Err(ParseError::Incomplete)
            }
            Err(err) => Err(err),
        }
    }

    /// An arithmetic expression up to the matching `))` (consumed), or (semicolon set, in
    /// `for ((a; b; c))`) up to a `;` (consumed) or the `))`.  Returns it, and true if it ended
    /// at a `;`.  It is read as in "...", but a `"` is removed (2.6.4).  A `)` with no `(` that
    /// is not `))` is a syntax error: the caller can then read `$((a) b)` as a command
    /// substitution.
    fn arith_expr(&mut self, semicolon: bool) -> Result<(Word, bool)> {
        let mut parts = Vec::new();
        let mut text = String::new();
        let mut depth = 0;
        let ended_at_semicolon = loop {
            let Some(ch) = self.peek() else {
                return Err(ParseError::Incomplete);
            };
            let part = match ch {
                '(' => {
                    depth += 1;
                    text.push(ch);
                    self.bump();
                    continue;
                }
                ')' if depth > 0 => {
                    depth -= 1;
                    text.push(ch);
                    self.bump();
                    continue;
                }
                ')' if self.peek_at(1) == Some(')') => {
                    self.bump_n(2);
                    break false;
                }
                ')' if self.peek_at(1).is_none() => return Err(ParseError::Incomplete),
                ')' => return Err(syntax_near(")")),
                ';' if semicolon && depth == 0 => {
                    self.bump();
                    break true;
                }
                // Quotes are removed, but what they quote stays quoted (a `)` or `;` in them
                // ends nothing).
                '"' => {
                    self.bump();
                    WordPart::DQuoted(self.dquoted(false)?)
                }
                // As in "...": \$ \` \\ \" are the character; another backslash stays, with the
                // character after it (an escaped paren doesn't nest).  Either is a Quoted part
                // of its own, so Display can write it back.
                '\\' => {
                    self.bump();
                    match self.peek() {
                        Some(next @ ('$' | '`' | '\\' | '"')) => {
                            self.bump();
                            WordPart::Quoted(next.to_string())
                        }
                        Some(next) => {
                            self.bump();
                            WordPart::Quoted(format!("\\{next}"))
                        }
                        None => return Err(ParseError::Incomplete),
                    }
                }
                '$' => self.dollar(true)?,
                '`' => self.backquote(true)?,
                _ => {
                    if ch == '\'' {
                        self.arith_squotes += 1;
                    }
                    text.push(ch);
                    self.bump();
                    continue;
                }
            };
            if !text.is_empty() {
                parts.push(WordPart::Lit(std::mem::take(&mut text)));
            }
            parts.push(part);
        };
        if !text.is_empty() {
            parts.push(WordPart::Lit(text));
        }
        // Only blanks is an empty expression (`for (( ; ; ))` has no condition).
        if let [WordPart::Lit(text)] = parts.as_slice()
            && text.trim().is_empty()
        {
            parts.clear();
        }
        Ok((Word(parts), ended_at_semicolon))
    }

    /// ${...} after the ${.  dquoted: it is inside "...".
    fn brace_param(&mut self, dquoted: bool) -> Result<WordPart> {
        let line = self.line();
        match self.brace_param_rest(dquoted) {
            Err(ParseError::Incomplete) if self.whole && self.peek().is_none() => {
                Err(self.eof_in('}', line))
            }
            result => result,
        }
    }

    /// brace_param, but an end of the text is Incomplete.
    fn brace_param_rest(&mut self, dquoted: bool) -> Result<WordPart> {
        let start = self.src.spot();
        // ${#x} is x's length, but ${#-word} ${#:+word} ${##pattern} ... are $# with an op
        // (${#-} and ${##} are lengths).
        let length = self.peek() == Some('#')
            && match self.peek_at(1) {
                None | Some('}') => false,
                Some('-' | '=' | '?' | '+' | '#' | '%') => self.peek_at(2) == Some('}'),
                Some(':') => false,
                Some(_) => true,
            };
        if length {
            self.bump();
        }
        let mut name = String::new();
        match self.peek() {
            None => return Err(ParseError::Incomplete),
            Some(ch) if is_name_start(ch) => {
                while let Some(ch) = self.peek().filter(|&ch| is_name_char(ch)) {
                    name.push(ch);
                    self.bump();
                }
            }
            Some(ch) if ch.is_ascii_digit() => {
                while let Some(ch) = self.peek().filter(char::is_ascii_digit) {
                    name.push(ch);
                    self.bump();
                }
            }
            Some(ch @ ('?' | '$' | '!' | '#' | '@' | '*' | '-')) => {
                name.push(ch);
                self.bump();
            }
            Some(_) => return self.bad_subst(start, dquoted),
        }
        let op = if self.peek() == Some('}') {
            None
        } else {
            let ops = [
                ":-", ":=", ":?", ":+", "-", "=", "?", "+", "##", "#", "%%", "%",
            ];
            let Some(op) = ops.into_iter().find(|op| self.looking_at(op)) else {
                return self.bad_subst(start, dquoted);
            };
            if length {
                return self.bad_subst(start, dquoted);
            }
            self.bump_n(op.len());
            // In "${x-word}" the word follows "..." rules (in a pattern, quotes still quote).
            let dquoted = dquoted && !op.starts_with(['#', '%']);
            Some((op.to_string(), self.brace_word(dquoted)?))
        };
        if self.peek() != Some('}') {
            return Err(ParseError::Incomplete);
        }
        self.bump();
        Ok(WordPart::Param(Box::new(Param {
            name,
            op,
            length,
            braces: true,
        })))
    }

    /// The rest of a ${...} that is not one the shell knows (${x//a/b}, ${a[0]}, ${!x}), from
    /// start (after the `${`): read to its `}` as the word of an operator would be, and kept as
    /// text that is an error when it is expanded.  Bash and dash say so only then: scripts keep
    /// bash's forms in code that other shells don't run (`if [ -n "$BASH_VERSION" ]`).
    fn bad_subst(&mut self, start: Spot, dquoted: bool) -> Result<WordPart> {
        let word = self.brace_word(dquoted)?;
        self.bump();
        Ok(WordPart::BadSubst(match self.src.text_since(start) {
            Some(text) => format!("${{{}", without_continuations(text)),
            // (An alias's text ended in it.)
            None => format!("${{{word}}}"),
        }))
    }

    /// The word in ${name<op>word}: up to the closing }, with blanks as part of it.  dquoted:
    /// inside "...", where ' is an ordinary character and \ quotes only $ ` " \ and }.
    fn brace_word(&mut self, dquoted: bool) -> Result<Word> {
        let mut parts = Vec::new();
        let mut lit = String::new();
        loop {
            let part = match self.peek() {
                None => return Err(ParseError::Incomplete),
                Some('}') => break,
                Some('\\') => {
                    self.bump();
                    match self.peek() {
                        None => return Err(ParseError::Incomplete),
                        Some(ch) if !dquoted || matches!(ch, '$' | '`' | '"' | '\\' | '}') => {
                            self.bump();
                            WordPart::Quoted(ch.to_string())
                        }
                        Some(_) => {
                            lit.push('\\');
                            continue;
                        }
                    }
                }
                Some('\'') if !dquoted => WordPart::Quoted(self.single_quoted()?),
                Some('"') => {
                    self.bump();
                    WordPart::DQuoted(self.dquoted(false)?)
                }
                Some('$') => self.dollar(dquoted)?,
                Some('`') => self.backquote(dquoted)?,
                Some('~')
                    if !dquoted
                        && ((parts.is_empty() && lit.is_empty())
                            || (self.assign_value && lit.ends_with(':'))) =>
                {
                    match self.tilde(self.assign_value, true) {
                        Some(part) => part,
                        None => {
                            self.bump();
                            lit.push('~');
                            continue;
                        }
                    }
                }
                Some(ch) => {
                    lit.push(ch);
                    self.bump();
                    continue;
                }
            };
            if !lit.is_empty() {
                parts.push(WordPart::Lit(std::mem::take(&mut lit)));
            }
            parts.push(part);
        }
        if !lit.is_empty() {
            lit.shrink_to_fit();
            parts.push(WordPart::Lit(lit));
        }
        parts.shrink_to_fit();
        Ok(Word(parts))
    }

    /// $'...' at the opening quote: the text with C escapes replaced.
    fn ansi_c(&mut self) -> Result<String> {
        let mut line = self.line();
        self.src.bump_raw();
        // Bytes: \x, octal and \c escapes give one each, and the text is UTF-8 only once they
        // are put together ($'\xe2\x9c\x93' is one character), also those of $'...' strings
        // right after it ($'\xe2'$'\x9c\x93', as bash).  Bytes that are not UTF-8 are U+FFFD
        // (bash keeps them; a word here is a string).
        let mut bytes = Vec::new();
        // Where this $'...' string's bytes start.
        let mut start = 0;
        let push = |bytes: &mut Vec<u8>, ch: char| {
            bytes.extend_from_slice(ch.encode_utf8(&mut [0; 4]).as_bytes());
        };
        loop {
            let ch = self.peek().ok_or_else(|| self.in_quote('\'', line))?;
            if ch == '\'' {
                self.bump();
                // A NUL (\0, \x00) ends the string: what follows it is dropped (as bash; a C
                // string can't hold it).
                if let Some(end) = bytes[start..].iter().position(|&byte| byte == 0) {
                    bytes.truncate(start + end);
                }
                if self.looking_at("$'") {
                    line = self.line();
                    self.bump();
                    self.src.bump_raw();
                    start = bytes.len();
                    continue;
                }
                return Ok(String::from_utf8_lossy(&bytes).into_owned());
            }
            self.src.bump_raw();
            if ch != '\\' {
                push(&mut bytes, ch);
                continue;
            }
            let esc = self.peek().ok_or_else(|| self.in_quote('\'', line))?;
            self.src.bump_raw();
            let byte = |value: Option<u32>| value.map(|value| value as u8);
            let value = match esc {
                'a' => Some(7),
                'b' => Some(8),
                'e' | 'E' => Some(0x1b),
                'f' => Some(0xc),
                'n' => Some(10),
                'r' => Some(13),
                't' => Some(9),
                'v' => Some(0xb),
                // (\777 is 0xff, \400 a NUL, as bash.)
                '0'..='7' => byte(self.ansi_digits(8, 3, esc.to_string())),
                'x' => byte(self.ansi_digits(16, 2, String::new())),
                'u' | 'U' => {
                    let max = if esc == 'u' { 4 } else { 8 };
                    if let Some(value) = self.ansi_digits(16, max, String::new()) {
                        // (Not a character, a surrogate or past U+10FFFF: bash writes bytes
                        // that are not UTF-8.)
                        push(&mut bytes, char::from_u32(value).unwrap_or('\u{fffd}'));
                        continue;
                    }
                    None
                }
                // A control character: its low 5 bits (\c? is DEL), as bash and ksh.
                'c' => {
                    let ch = self.peek().ok_or_else(|| self.in_quote('\'', line))?;
                    self.src.bump_raw();
                    // \c\\ is control-backslash (both backslashes), as in bash.
                    if ch == '\\' && self.peek() == Some('\\') {
                        self.src.bump_raw();
                    }
                    Some(if ch == '?' { 0x7f } else { ch as u8 & 0x1f })
                }
                '\\' | '\'' | '"' | '?' => Some(esc as u8),
                _ => {
                    bytes.push(b'\\');
                    push(&mut bytes, esc);
                    continue;
                }
            };
            match value {
                Some(byte) => bytes.push(byte),
                // \x or \u with no digits: keep it as it was.
                None => {
                    bytes.push(b'\\');
                    push(&mut bytes, esc);
                }
            }
        }
    }

    /// The digits of a $'...' escape (up to max of them, after those in digits): their value.
    fn ansi_digits(&mut self, radix: u32, max: usize, mut digits: String) -> Option<u32> {
        while digits.len() < max
            && let Some(ch) = self.peek().filter(|ch| ch.is_digit(radix))
        {
            digits.push(ch);
            self.src.bump_raw();
        }
        u32::from_str_radix(&digits, radix).ok()
    }

    /// `...` at the opening backquote: a backslash quotes only $ ` and \ (and " inside "..."),
    /// then the text is parsed as a program.
    fn backquote(&mut self, dquoted: bool) -> Result<WordPart> {
        let line = self.line();
        self.bump();
        let mut text = String::new();
        loop {
            match self.peek() {
                None => return Err(self.in_quote('`', line)),
                Some('`') => break,
                Some('\\') => {
                    self.bump();
                    match self.peek() {
                        Some(next @ ('$' | '`' | '\\')) => {
                            text.push(next);
                            self.bump();
                        }
                        Some('"') if dquoted => {
                            text.push('"');
                            self.bump();
                        }
                        _ => text.push('\\'),
                    }
                }
                Some(ch) => {
                    text.push(ch);
                    self.bump();
                }
            }
        }
        self.bump();
        // Its text is all there (the closing ` was found).
        let (program, _, _) = parse_lines(&text, self.aliases, line, true, &mut self.warnings);
        let program = program.map_err(|err| match err {
            ParseError::Incomplete => ParseError::Syntax("unexpected end of file in `...`".into()),
            err => err,
        })?;
        Ok(WordPart::CmdSubst(program))
    }

    /// The text, all there is, ended in what opened on line and ends with close: the error, as
    /// bash says it, on that line.
    fn eof_in(&self, close: char, line: usize) -> ParseError {
        self.eof_line.set(Some(line));
        ParseError::Syntax(format!(
            "unexpected EOF while looking for matching `{close}'"
        ))
    }

    /// A here-document's body ended at the end of the text (see parse_at): as bash, say so.
    fn heredoc_at_end(&mut self, heredoc: &PendingHereDoc) {
        // (Said on the text's last line, as bash.)
        let last = self.line_at(self.src.script().len().saturating_sub(1));
        self.warnings.push((
            last,
            format!(
                "here-document at line {} delimited by end-of-file (wanted `{}')",
                heredoc.line, heredoc.delimiter
            ),
        ));
    }

    /// The text ran out in heredoc's body: Incomplete, noting what it waits for (heredoc_wait,
    /// the parse's result unless try_arith reads the text again, which clears it).  joined:
    /// the lines (backslash-newlines out) that the line where the text ends (or the next one)
    /// goes on from.
    fn wait_for(&self, heredoc: &PendingHereDoc, joined: &str) -> ParseError {
        if self.arith_fell_back {
            // The lines may make a `((` before it arithmetic, without this here-document.
            return ParseError::Incomplete;
        }
        *self.wait.borrow_mut() = Some(Wait::HereDoc(HereDocWait {
            delimiter: heredoc.delimiter.clone(),
            strip_tabs: heredoc.strip_tabs,
            quoted: heredoc.quoted,
            joined: joined.to_string(),
        }));
        ParseError::Incomplete
    }

    /// The text ran out in a quote that opened on line: Incomplete, noting it (see wait_for);
    /// or if the text is all there is, the error (see eof_in).
    fn in_quote(&self, quote: char, line: usize) -> ParseError {
        if self.whole {
            return self.eof_in(quote, line);
        }
        if !self.arith_fell_back && !self.whole {
            *self.wait.borrow_mut() = Some(Wait::Quote(quote));
        }
        ParseError::Incomplete
    }

    /// Read a here-document body (the lines after the newline, up to the delimiter line).  In a
    /// body that is expanded, line continuations join lines before the delimiter is looked for.
    fn heredoc_body(&mut self, heredoc: &PendingHereDoc) -> Result<Word> {
        let cooked = !heredoc.quoted;
        self.src.settle();
        if cooked {
            self.src.normalize();
        }
        let body_line = self.line();
        let start_spot = self.src.spot();
        let mut body = String::new();
        // Where the delimiter line starts, if it came.
        let mut end_spot = None;
        // The text ended in a line of the body: body has the newline it lacks (as bash).
        let mut partial_end = false;
        loop {
            if self.peek().is_none() {
                if self.whole {
                    self.heredoc_at_end(heredoc);
                    break;
                }
                return Err(self.wait_for(heredoc, ""));
            }
            let line_spot = self.src.spot();
            let mut line = String::new();
            // Where in line its last physical line starts.
            let mut last_start = 0;
            let mut skipped = self.src.continuations();
            let mut at_end = true;
            while let Some(ch) = self.peek() {
                if ch == '\n' {
                    at_end = false;
                    break;
                }
                line.push(ch);
                if cooked {
                    self.bump();
                } else {
                    self.src.bump_raw();
                }
                if self.src.continuations() != skipped {
                    skipped = self.src.continuations();
                    last_start = line.len();
                }
            }
            let text = if heredoc.strip_tabs {
                line.trim_start_matches('\t')
            } else {
                &line
            };
            if text == heredoc.delimiter {
                end_spot = Some(line_spot);
                if !at_end {
                    self.src.bump_raw();
                }
                break;
            }
            if at_end && !self.whole {
                // The lines a partial last line goes on from.
                return Err(self.wait_for(heredoc, &line[..last_start]));
            }
            body.push_str(text);
            // A last line that ends in a backslash (an odd number) gets no newline: the two
            // would be a line continuation, and the backslash would go (bash keeps it).
            let continued = cooked && (text.len() - text.trim_end_matches('\\').len()) % 2 == 1;
            if at_end && continued {
                // (The text as it is, in place, or body for <<-: no newline either way.)
                self.heredoc_at_end(heredoc);
                break;
            }
            body.push('\n');
            if at_end {
                partial_end = true;
                self.heredoc_at_end(heredoc);
                break;
            }
            if cooked {
                self.bump();
            } else {
                self.src.bump_raw();
            }
        }
        if heredoc.quoted {
            return Ok(Word(vec![WordPart::Quoted(body)]));
        }
        let end_spot = end_spot.unwrap_or_else(|| self.src.spot());
        // The body is complete, so an unfinished $( or ` in it is a syntax error.
        let word = if !heredoc.strip_tabs && !partial_end && end_spot.frames == start_spot.frames {
            // All in one text, as it is: parse it there.
            drop(body);
            self.body_in_place(start_spot.pos, end_spot.pos)
        } else {
            let mut parser = Parser::new(&body, self.aliases, body_line);
            parser.dquoted(true).and_then(|parts| {
                let mut word = Word(vec![WordPart::DQuoted(parts)]);
                if !parser.pending.is_empty() {
                    return Err(ParseError::Incomplete);
                }
                parser.fill_heredocs_word(&mut word)?;
                Ok(word)
            })
        };
        word.map_err(|err| match err {
            ParseError::Incomplete => {
                ParseError::Syntax("unexpected end of file in a here-document".into())
            }
            err => err,
        })
    }

    /// Parse a here-document body that is the text from start up to end of the frame read
    /// last, there (then go on after its delimiter line, where that frame is now).
    fn body_in_place(&mut self, start: usize, end: usize) -> Result<Word> {
        let id = self.frame_id();
        let saved = self.src.push_body(start, end, id);
        let pending = std::mem::take(&mut self.pending);
        let (whole, at_boundary) = (self.whole, self.at_boundary);
        self.whole = false;
        let word = self.dquoted(true).and_then(|parts| {
            let mut word = Word(vec![WordPart::DQuoted(parts)]);
            if !self.pending.is_empty() {
                return Err(ParseError::Incomplete);
            }
            self.fill_heredocs_word(&mut word)?;
            Ok(word)
        });
        self.pending = pending;
        self.whole = whole;
        self.at_boundary = at_boundary;
        self.src.pop_body(saved);
        word
    }

    /// Put the here-document bodies into their redirections.
    fn fill_heredocs_program(&mut self, program: &mut Program) -> Result<()> {
        for item in &mut program.0 {
            let pipelines = std::iter::once(&mut item.and_or.first)
                .chain(item.and_or.rest.iter_mut().map(|(_, p)| p));
            for pipeline in pipelines {
                for command in &mut pipeline.commands {
                    self.fill_heredocs_command(command)?;
                }
            }
        }
        Ok(())
    }

    fn fill_heredocs_command(&mut self, command: &mut Command) -> Result<()> {
        for redirect in &mut command.redirects {
            if matches!(redirect.op, RedirOp::HereDoc | RedirOp::HereDocTabs)
                && let Some(id) = redirect.target.as_literal()
                && let Ok(id) = id.parse::<usize>()
            {
                redirect.target = self
                    .bodies
                    .get_mut(id)
                    .and_then(Option::take)
                    .ok_or(ParseError::Incomplete)?;
            }
        }
        for program in command.kind.programs_mut() {
            self.fill_heredocs_program(program)?;
        }
        for word in command_words(command) {
            self.fill_heredocs_word(word)?;
        }
        // The body is only shared once the function is defined.
        if let CommandKind::FuncDef { body, .. } = &mut command.kind
            && let Some(body) = Rc::get_mut(body)
        {
            self.fill_heredocs_command(body)?;
        }
        Ok(())
    }

    fn fill_heredocs_word(&mut self, word: &mut Word) -> Result<()> {
        for part in &mut word.0 {
            self.fill_heredocs_part(part)?;
        }
        Ok(())
    }

    fn fill_heredocs_part(&mut self, part: &mut WordPart) -> Result<()> {
        match part {
            WordPart::CmdSubst(program) => self.fill_heredocs_program(program),
            WordPart::DQuoted(parts) => {
                for part in parts {
                    self.fill_heredocs_part(part)?;
                }
                Ok(())
            }
            WordPart::Param(param) => match &mut param.op {
                Some((_, word)) => self.fill_heredocs_word(word),
                None => Ok(()),
            },
            WordPart::Arith(word) => self.fill_heredocs_word(word),
            _ => Ok(()),
        }
    }
}

/// The words of a command, its assignment values and its redirect targets.
fn command_words(command: &mut Command) -> impl Iterator<Item = &mut Word> {
    let (assigns, words, arms): (&mut [Assign], Vec<&mut Word>, &mut [CaseArm]) = match &mut command
        .kind
    {
        CommandKind::Simple { assigns, words } => (assigns, words.iter_mut().collect(), &mut []),
        CommandKind::For {
            words: Some(words), ..
        } => (&mut [], words.iter_mut().collect(), &mut []),
        CommandKind::Case { word, arms } => (&mut [], vec![word], arms),
        CommandKind::Arith(expr) => (&mut [], vec![expr], &mut []),
        CommandKind::ArithFor(arith) => {
            let super::ast::ArithFor {
                init, cond, step, ..
            } = &mut **arith;
            (&mut [], vec![init, cond, step], &mut [])
        }
        _ => (&mut [], Vec::new(), &mut []),
    };
    assigns
        .iter_mut()
        .map(|assign| &mut assign.value)
        .chain(words)
        .chain(arms.iter_mut().flat_map(|arm| arm.patterns.iter_mut()))
        .chain(command.redirects.iter_mut().map(|r| &mut r.target))
}

/// NAME=value as an assignment (NAME unquoted, at the start of the word).
pub(crate) fn assignment(word: &Word) -> Option<Assign> {
    let WordPart::Lit(first) = word.0.first()? else {
        return None;
    };
    let (name, value) = first.split_once('=')?;
    if !name.chars().next().is_some_and(is_name_start) || !name.chars().all(is_name_char) {
        return None;
    }
    let mut parts = Vec::new();
    if !value.is_empty() {
        parts.push(WordPart::Lit(value.to_string()));
    }
    parts.extend(word.0[1..].iter().cloned());
    Some(Assign {
        name: name.to_string(),
        value: Word(parts),
    })
}

/// The text of a word with quotes removed and nothing expanded (a here-document delimiter).
fn literal_text(word: &Word) -> String {
    fn part_text(part: &WordPart, out: &mut String) {
        match part {
            WordPart::Lit(text) | WordPart::Quoted(text) => out.push_str(text),
            WordPart::DQuoted(parts) => parts.iter().for_each(|part| part_text(part, out)),
            // (write!, not to_string: the printer stops with an error near the stack's end, and
            // to_string would panic on it; I5.)
            part => {
                use std::fmt::Write as _;
                let _ = write!(out, "{part}");
            }
        }
    }
    let mut text = String::new();
    word.0.iter().for_each(|part| part_text(part, &mut text));
    text
}

#[cfg(test)]
mod tests {
    use super::*;

    fn no_aliases(_: &str) -> Option<String> {
        None
    }

    /// parse_first: how many items the first line has and how many bytes it took.
    fn first(text: &str, whole: bool) -> Result<(usize, usize)> {
        let aliases = |name: &str| (name == "two").then(|| "echo a\necho b\n".to_string());
        parse_first(text, &aliases, 1, whole).map(|(program, used)| (program.0.len(), used))
    }

    #[test]
    fn first_line() {
        assert_eq!(first("a; b &\nc\n", false), Ok((2, 7)));
        assert_eq!(first("\n# c\nb\nc", false), Ok((1, 7)));
        assert_eq!(first("\n\n", false), Ok((0, 2)));
        // Text that could go on.
        assert_eq!(first("a", false), Err(ParseError::Incomplete));
        assert_eq!(first("a", true), Ok((1, 1)));
        assert_eq!(first("# comm", false), Err(ParseError::Incomplete));
        assert_eq!(first("a;", false), Err(ParseError::Incomplete));
        assert_eq!(first("a \\\n", false), Err(ParseError::Incomplete));
        assert_eq!(first("a \\\n", true), Ok((1, 4)));
        assert_eq!(first("a &&\nb\nc\n", false), Ok((1, 7)));
        assert_eq!(first("if a\nthen b\nfi\nc\n", false), Ok((1, 15)));
        assert_eq!(first("if a\nthen b\n", false), Err(ParseError::Incomplete));
        // The here-document's body is part of the line.
        assert_eq!(first("cat <<E\nx\nE\nb\n", false), Ok((1, 12)));
        assert_eq!(first("cat <<E\nx\n", false), Err(ParseError::Incomplete));
        // Bytes, not chars; an alias's text doesn't count.
        assert_eq!(first("é; b\nc", false), Ok((2, 6)));
        assert_eq!(first("two\nc", false), Ok((2, 4)));
        assert_eq!(first("x; two\nc", false), Ok((3, 7)));
        // An alias at the end of what was read could be the start of a longer word.
        assert_eq!(first("x; two", false), Err(ParseError::Incomplete));
        assert!(matches!(first("fi\n", false), Err(ParseError::Syntax(_))));
    }

    fn check(input: &str, expected: &str) {
        let program = parse(input, &no_aliases).unwrap_or_else(|err| panic!("{input}: {err}"));
        assert_eq!(program.to_string(), expected, "parsing {input:?}");
        // What Display prints parses to the same tree.
        let again = parse(expected, &no_aliases).unwrap();
        assert_eq!(again.to_string(), expected, "parsing {expected:?}");
    }

    fn error(input: &str) -> ParseError {
        parse(input, &no_aliases).unwrap_err()
    }

    #[test]
    fn lists_and_pipes() {
        check("ls", "ls");
        check("ls -al|grep lisp", "ls -al | grep lisp");
        check("a;b", "a; b");
        check("a\nb\n\nc", "a; b; c");
        check("a && b || c", "a && b || c");
        check("a && b &", "a && b &");
        check("a & b", "a & b");
        check("! a | b", "! a | b");
        check("a |\n b", "a | b");
        check("a &&\n\n b", "a && b");
        check("(a; b) | c", "(a; b) | c");
        check("(a\nb) >out", "(a; b) >out");
        check("a # comment\nb", "a; b");
        check("# only a comment", "");
        check("a#b", "a#b");
        check("echo a\\\nb", "echo ab");
    }

    #[test]
    fn continuations() {
        // A line continuation can split any token.
        check("a &\\\n& b", "a && b");
        check("a |\\\n| b", "a || b");
        check("a\\\n;\\\n b", "a; b");
        check("i\\\nf a; then b; fi", "if a; then b; fi");
        check("echo 1 >\\\n> o", "echo 1 >>o");
        check("echo 1 2\\\n>&\\\n1", "echo 1 2>&1");
        let heredoc = parse("cat <<\\\nE\\\nOF\nx\nEOF\n", &no_aliases).unwrap();
        assert_eq!(heredoc.to_string(), "cat <<EOF");
        check("echo $\\\n{\\\nx\\\n:\\\n-\\\ny\\\n}", "echo ${x:-y}");
        check("echo ${#\\\nx}", "echo ${#x}");
        check("echo $\\\n(\\\n(1+\\\n2)\\\n)", "echo $((1+2))");
        check("fo\\\no=bar", "foo=bar");
        check("case a i\\\nn a) b;\\\n; esac", "case a in a) b;; esac");
        // Not in single quotes or a comment.
        check("echo 'a\\\nb'", "echo 'a\\\nb'");
        check("echo a # c \\\necho b", "echo a; echo b");
    }

    #[test]
    fn redirects() {
        check("</some/file grep test", "grep test </some/file");
        check("a 2>&1 >out", "a 2>&1 >out");
        check("a >>log 2>/dev/null <in", "a >>log 2>/dev/null <in");
        check("a <>f 3<&- >|x", "a <>f 3<&- >|x");
        check("a &>all &>>more", "a &>all &>>more");
        check("a<<<'some text'", "a <<<'some text'");
        check("a >b>c", "a >b >c");
        check("x=1 >f", "x=1 >f");
    }

    #[test]
    fn words() {
        check(
            "echo 'it''s' \"a \\\"b\\\" 'c'\"",
            "echo 'its' \"a \\\"b\\\" 'c'\"",
        );
        check("echo \\* a\\ b", "echo '*' a' 'b");
        check(
            "echo $x ${y} $1 $? ${#z} ${a:-b c}",
            "echo $x ${y} $1 $? ${#z} ${a:-b c}",
        );
        check("echo $x.y $_a1-b", "echo $x.y $_a1-b");
        check("echo $ a$ \"$\"", "echo $ a$ \"$\"");
        check("echo $(ls -l | wc) `pwd`", "echo $(ls -l | wc) $(pwd)");
        check("echo $(echo ')')", "echo $(echo ')')");
        check("echo $((1 + (2 * 3)))", "echo $((1 + (2 * 3)))");
        check("echo ~ ~/x ~root/y a~", "echo ~ ~/x ~root/y a~");
        check("echo $'a\\tb\\'c'", "echo 'a\tb'\\''c'");
        check("echo \"a\\nb\"", "echo \"a\\\\nb\"");
    }

    #[test]
    fn assignments() {
        check("a=1 b=$x c", "a=1 b=$x c");
        check("a=1", "a=1");
        check("PATH=~/bin:~/x", "PATH=~/bin:~/x");
        check("c a=1", "c a=1");
        check("'a'=1", "'a'=1");
        let program = parse("a=~/x b=c=d", &no_aliases).unwrap();
        let CommandKind::Simple { assigns, words } = &program.0[0].and_or.first.commands[0].kind
        else {
            panic!("not a simple command")
        };
        assert!(words.is_empty());
        assert_eq!(assigns[0].value.0[0], WordPart::Tilde(String::new()));
        assert_eq!(assigns[1].value.to_string(), "c=d");
    }

    #[test]
    fn heredocs() {
        let program = parse("cat <<EOF | wc\nhi $x\nEOF\necho", &no_aliases).unwrap();
        assert_eq!(program.to_string(), "cat <<EOF | wc; echo");
        let redirect = &program.0[0].and_or.first.commands[0].redirects[0];
        assert_eq!(redirect.target.to_string(), "\"hi $x\n\"");
        let program = parse("cat <<-'E'\n\t$x\n\tE\n", &no_aliases).unwrap();
        let redirect = &program.0[0].and_or.first.commands[0].redirects[0];
        assert_eq!(redirect.target.0, vec![WordPart::Quoted("$x\n".into())]);
        assert_eq!(error("cat <<EOF\nhi"), ParseError::Incomplete);
        assert_eq!(error("cat <<EOF"), ParseError::Incomplete);
    }

    #[test]
    fn compound_commands() {
        check("{ echo a; echo b; }", "{ echo a; echo b; }");
        check("{ sleep 1 & }", "{ sleep 1 & }");
        check(
            "if a\nthen b\nelif c; then d\nelse e\nfi > out",
            "if a; then b; elif c; then d; else e; fi >out",
        );
        check("while a; do b; done", "while a; do b; done");
        check("until a\ndo\n  b\ndone | c", "until a; do b; done | c");
        check(
            "for x in a 'b c'; do echo $x; done",
            "for x in a 'b c'; do echo $x; done",
        );
        check("for x\ndo echo $x; done", "for x; do echo $x; done");
        check("for x do :; done", "for x; do :; done");
        check("for x in; do :; done", "for x in; do :; done");
        check(
            "case $x in\n(a|b) echo ab;;\n*.c) ;;\nz) echo z\nesac",
            "case $x in a|b) echo ab;; *.c);; z) echo z;; esac",
        );
        check("case x in esac", "case x in esac");
        check(
            "echo $(case a in a) echo y;; esac)",
            "echo $(case a in a) echo y;; esac)",
        );
        check("if { a; }; then (b); fi", "if { a; }; then (b); fi");
        // Reserved words only where a command starts.
        check("echo if then fi { } in", "echo if then fi { } in");
        check("{ echo }; }", "{ echo }; }");
        // The word that ends a list needs no separator after a compound command.
        check("if (a) then b; fi", "if (a); then b; fi");
        check("if { a; } then (b) fi", "if { a; }; then (b); fi");
        check("{ { a; } }", "{ { a; }; }");
        check(
            "for i in a; do for j in b; do c; done done",
            "for i in a; do for j in b; do c; done; done",
        );
        check("case a in a) (b) esac", "case a in a) (b);; esac");
        // A bare esac as the first pattern needs its parenthesis.
        check(
            "case esac in (esac) a;; esac",
            "case esac in (esac) a;; esac",
        );
        // A here-document inside a compound command gets its body.
        let program = parse("if a; then cat <<E\nbody\nE\nfi", &no_aliases).unwrap();
        let CommandKind::If { branches, .. } = &program.0[0].and_or.first.commands[0].kind else {
            panic!("not an if");
        };
        let target = &branches[0].1.0[0].and_or.first.commands[0].redirects[0].target;
        assert_eq!(target.to_string(), "\"body\n\"");
    }

    #[test]
    fn arithmetic() {
        check("echo $((1 + 2))", "echo $((1 + 2))");
        check(
            "echo $(( $x * ${y} + $(z) ))",
            "echo $(( $x * ${y} + $(z) ))",
        );
        check("echo $((\"3\" + 4))", "echo $((\"3\" + 4))");
        check(
            "for ((a; \"1;2\"; )); do b; done",
            "for ((a; \"1;2\";)); do b; done",
        );
        check("echo \"$((a))\"", "echo \"$((a))\"");
        check("echo $(( (1) + (2) ))", "echo $(( (1) + (2) ))");
        // $((a) b) is a command substitution of a subshell.
        check("echo $((a) | b)", "echo $( (a) | b)");
        check("((x = 1)) >f", "((x = 1)) >f");
        check("((a) | b)", "( (a) | b)");
        check("( (a) )", "( (a))");
        // Escapes inside an expression print back as they were.
        check("echo $(( \\( 1 ))", "echo $(( \\( 1 ))");
        check("echo $(( 1 \\) ))", "echo $(( 1 \\) ))");
        check("echo $(( \\\\ \\$x \\\" ))", "echo $(( \\\\ \\$x \\\" ))");
        check(
            "for ((a; \\; ; )); do b; done",
            "for ((a; \\; ;)); do b; done",
        );
        check(
            "for ((i = 0; i < 3; i++)); do a; done",
            "for ((i = 0; i < 3; i++)); do a; done",
        );
        check("for ((;;))\ndo a; done", "for ((;;)); do a; done");
        check("for (( ; ; )) do a; done", "for ((;;)); do a; done");
        for input in [
            "echo $((1 +",
            "((1",
            "for ((i = 0; i < 3",
            "for ((;;)); do a",
        ] {
            assert_eq!(error(input), ParseError::Incomplete, "{input:?}");
        }
        assert!(matches!(
            error("for ((a)); do b; done"),
            ParseError::Syntax(_)
        ));
        assert!(matches!(
            error("for ((a; b; c; d)); do b; done"),
            ParseError::Syntax(_)
        ));
    }

    #[test]
    fn functions() {
        check("f() { echo a; }", "f() { echo a; }");
        check("f ( ) {\n echo a\n}", "f() { echo a; }");
        check("f()\n{ a; } >out 2>&1", "f() { a; } >out 2>&1");
        check("f() (a)", "f() (a)");
        check("f() if a; then b; fi", "f() if a; then b; fi");
        check("function g { a; }", "g() { a; }");
        check("function g() { a; }", "g() { a; }");
        check(
            "git-clean() { a; }; git-clean",
            "git-clean() { a; }; git-clean",
        );
        check("echo function", "echo function");
        check("a=b", "a=b");
        // A here-document in a function body.
        let program = parse("f() { cat <<E; }\nbody\nE\n", &no_aliases).unwrap();
        let CommandKind::FuncDef { body, .. } = &program.0[0].and_or.first.commands[0].kind else {
            panic!("not a function");
        };
        let CommandKind::Group(group) = &body.kind else {
            panic!("not a group");
        };
        let target = &group.0[0].and_or.first.commands[0].redirects[0].target;
        assert_eq!(target.to_string(), "\"body\n\"");
        for input in [
            "f()",
            "f() {",
            "f()\n",
            "function",
            "function g",
            "f() { a; } |",
        ] {
            assert_eq!(error(input), ParseError::Incomplete, "{input:?}");
        }
        for input in ["f() echo a", "f() }", "function {", "function if { a; }"] {
            assert!(matches!(error(input), ParseError::Syntax(_)), "{input:?}");
        }
    }

    #[test]
    fn compound_errors() {
        for input in [
            "if a; then",
            "if a; then b",
            "if a; then b; else",
            "while a",
            "while a; do b",
            "for x",
            "for x in a b",
            "for x in a; do b",
            "case a",
            "case a in",
            "case a in a) b",
            "case a in a) b;;",
            "{ a",
            "{ echo }",
        ] {
            assert_eq!(error(input), ParseError::Incomplete, "{input:?}");
        }
        for (input, token) in [
            ("fi", "fi"),
            ("then a", "then"),
            ("if a; then fi", "fi"),
            ("{ }", "}"),
            ("while a; do done", "done"),
            ("for x in a; do b; done; done", "done"),
            ("case a in a) b;; esac esac", "esac"),
            ("if a; then b; done", "done"),
            ("case a in ) b;; esac", ")"),
            ("{ a; } if", "if"),
            ("while a; do b; done done", "done"),
            ("if (a) >f then b; fi", "then"),
        ] {
            assert_eq!(
                error(input),
                ParseError::Syntax(format!("syntax error near unexpected token `{token}'")),
                "{input:?}"
            );
        }
        assert!(matches!(
            error("for 1 in a; do b; done"),
            ParseError::Syntax(_)
        ));
    }

    #[test]
    fn incomplete() {
        for input in [
            "echo 'a",
            "echo \"a",
            "a |",
            "a &&",
            "a ||\n",
            "(a",
            "echo $(a",
            "echo ${a",
            "echo `a",
            "echo \\",
            "echo $'a",
            "a |\n# comment\n",
            "echo a \\\n",
            "echo a\\\n",
        ] {
            assert_eq!(error(input), ParseError::Incomplete, "{input:?}");
        }
    }

    #[test]
    fn syntax_errors() {
        for (input, token) in [
            (";", ";"),
            ("a ;;", ";;"),
            ("| a", "|"),
            ("a && && b", "&&"),
            ("a & ; b", ";"),
            (")", ")"),
            ("()", ")"),
            ("a >", "newline"),
            ("a > ;", ";"),
            ("echo (", "("),
            ("(a) b", "b"),
        ] {
            assert_eq!(error(input), syntax_near(token), "{input:?}");
        }
        // A ${...} the shell doesn't know is an error only when expanded; it prints as it was.
        for text in [
            "echo ${a b}",
            "echo ${x//a/b} \"${a[0]}\" ${!x}${x:0:1}",
            "echo ${}",
            "echo ${#x-y}",
            "echo \"${y/\"}\"/a}\"",
        ] {
            check(text, text);
        }
        assert_eq!(error("echo ${x/a"), ParseError::Incomplete);
        // Messages show text without its line continuations.
        let bad = parse("echo ${x\\\n!\\\\\\\ny'\\\n'}", &no_aliases).unwrap();
        assert_eq!(bad.to_string(), "echo ${x!\\\\y'\\\n'}");
        assert_eq!(error("(a) b\\\n=\n"), syntax_near("b="));
        // An fd number where a redirection's target goes is an error; one too large is a word.
        assert_eq!(error("echo 2>2>f"), syntax_near("2"));
        check("echo 2>&1>f <&0<g", "echo 2>&1 >f <&0 <g");
        check("echo 99999999999>f", "echo 99999999999 >f");
    }

    #[test]
    fn review_cases() {
        let parse_ok =
            |text: &str| parse(text, &no_aliases).unwrap_or_else(|e| panic!("{text:?}: {e}"));
        // In "${x-word}" a ' is an ordinary character and \ quotes little.
        assert_eq!(
            parse_ok("echo \"${u:-it's}\"").to_string(),
            "echo \"${u:-it's}\""
        );
        assert_eq!(
            parse_ok("echo \"${u:-\\a}\"").to_string(),
            "echo \"${u:-\\a}\""
        );
        // A ` inside "..." removes the backslash before ".
        assert_eq!(
            parse_ok("echo \"`echo \\\"a\\\"`\"").to_string(),
            "echo \"$(echo \"a\")\""
        );
        // A here-document in a here-document's $(...), and one read after a $(...) line.
        parse_ok("cat <<EOF\n$(cat <<X\ninner\nX\n)\nEOF\n");
        let program = parse_ok("cat <<EOF; echo $(echo a\necho b)\nbody\nEOF\n");
        let redirect = &program.0[0].and_or.first.commands[0].redirects[0];
        assert_eq!(redirect.target.to_string(), "\"body\n\"");
        // Backslash-newline in an expanded body joins lines before the delimiter is checked.
        let program = parse_ok("cat <<EOF\na\\\nEOF\nb\nEOF\n");
        let redirect = &program.0[0].and_or.first.commands[0].redirects[0];
        assert_eq!(redirect.target.to_string(), "\"aEOF\nb\n\"");
        // An unfinished $( in a complete body is a syntax error, not incomplete.
        assert!(matches!(
            error("cat <<EOF\n$(\nEOF\n"),
            ParseError::Syntax(_)
        ));
        // <<$x is not a quoted delimiter.
        let program = parse_ok("cat <<$x\n$y\n$x\n");
        let redirect = &program.0[0].and_or.first.commands[0].redirects[0];
        assert_eq!(redirect.target.to_string(), "\"$y\n\"");
        // Tilde only in assignments (after the first =) and declaration arguments.
        assert_eq!(parse_ok("echo a=~/x").to_string(), "echo a=~/x");
        let program = parse_ok("a=b=~/x c=~ export d=~");
        assert!(!program.to_string().is_empty());
        let CommandKind::Simple { assigns, words } = &program.0[0].and_or.first.commands[0].kind
        else {
            panic!()
        };
        assert_eq!(assigns[0].value.0, vec![WordPart::Lit("b=~/x".into())]);
        assert_eq!(assigns[1].value.0, vec![WordPart::Tilde(String::new())]);
        assert_eq!(words[1].0[1], WordPart::Tilde(String::new()));
        // ~ at the start of ${x:-word}.
        let program = parse_ok("echo ${u:-~}");
        assert!(program.to_string().contains("${u:-~}"));
        // $((cmd) ) is a command substitution; $((1+2) is unfinished.
        assert_eq!(
            parse_ok("echo $((echo a) )").to_string(),
            "echo $( (echo a))"
        );
        check("echo $( (echo a))", "echo $( (echo a))");
        assert_eq!(error("echo $((1+2)"), ParseError::Incomplete);
    }

    #[test]
    fn aliases() {
        let aliases = |name: &str| match name {
            "ll" => Some("ls -l".to_string()),
            "ls" => Some("ls --color".to_string()),
            "s" => Some("sudo ".to_string()),
            "two" => Some("a; b".to_string()),
            _ => None,
        };
        let parse = |text| parse(text, &aliases).unwrap().to_string();
        assert_eq!(parse("ll x"), "ls --color -l x");
        assert_eq!(parse("s ll"), "sudo ls --color -l");
        assert_eq!(parse("two | c"), "a; b | c");
        assert_eq!(parse("echo ll; 'll'"), "echo ll; 'll'");
        let aliases = |name: &str| match name {
            "sub" => Some("(echo sub)".to_string()),
            "a" => Some("x\\".to_string()),
            "xfoo" => Some(String::new()),
            _ => None,
        };
        assert_eq!(
            super::parse("sub", &aliases).unwrap().to_string(),
            "(echo sub)"
        );
        // Used to underflow: the alias text ends in a backslash that joins the next word.
        let _ = super::parse("a\nfoo bar", &aliases);
        // An alias can stand for a reserved word where a command starts.
        let aliases = |name: &str| match name {
            "end" => Some("fi".to_string()),
            "d" => Some("do echo".to_string()),
            "s" => Some("sudo ".to_string()),
            "in" => Some("x".to_string()),
            _ => None,
        };
        let parse = |text| super::parse(text, &aliases).unwrap().to_string();
        assert_eq!(parse("if a; then b; end"), "if a; then b; fi");
        assert_eq!(
            parse("for i in a; d $i; done"),
            "for i in a; do echo $i; done"
        );
        assert_eq!(
            parse("for i in a; do s end; done"),
            "for i in a; do sudo fi; done"
        );
        assert_eq!(parse("case a in a) b;; esac"), "case a in a) b;; esac");
        assert_eq!(parse("for i in a; do b; done"), "for i in a; do b; done");
    }

    /// Feed a script a line at a time as the readers do: whenever LineByLine says the text
    /// still needs more, a parse of all of it must say so too.  Returns how many times it
    /// answered without a full parse.
    fn line_by_line(script: &str) -> usize {
        line_by_line_with(script, &|_| None)
    }

    /// line_by_line, the text growing by step lines at a time (a read can get more than one).
    fn lines_at_a_time(script: &str, step: usize) -> usize {
        LINES_AT_A_TIME.set(step);
        let quick = line_by_line(script);
        LINES_AT_A_TIME.set(1);
        quick
    }

    /// line_by_line, parsing the whole text (as slosh's reader).
    fn whole_text(script: &str) -> usize {
        WHOLE_TEXT.set(true);
        let quick = line_by_line(script);
        WHOLE_TEXT.set(false);
        quick
    }

    thread_local! {
        /// How many times line_by_line_with found a Wait said a line needs more.
        static WAITED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
        /// How many lines line_by_line_with adds at a time.
        static LINES_AT_A_TIME: std::cell::Cell<usize> = const { std::cell::Cell::new(1) };
        /// line_by_line_with parses the whole text, not its first command line.
        static WHOLE_TEXT: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    }

    /// line_by_line, with aliases.  It checks the waits (see Ending) the same way: when one
    /// says a line can't end it, a parse of all the text must say it needs more.  As the
    /// readers do, it waits for what LineByLine's own parse ran out in when that answered.
    fn line_by_line_with(script: &str, aliases: Aliases) -> usize {
        let mut lines = LineByLine::default();
        let mut text = String::new();
        let mut quick = 0;
        let mut waiting: Option<Wait> = None;
        let all: Vec<&str> = script.split_inclusive('\n').collect();
        for chunk in all.chunks(LINES_AT_A_TIME.get()) {
            let mut waits = waiting.is_some();
            for line in chunk {
                text.push_str(line);
                waits &= waiting
                    .as_mut()
                    .is_some_and(|wait| !wait.line_may_end(line));
            }
            while !text.is_empty() {
                let more = lines.still_incomplete(&text, aliases);
                // A parse of the first command line (as the shell's reader), or of the whole
                // text (as slosh's), which is taken whole once complete.
                let (full, ending) = if WHOLE_TEXT.get() {
                    let (result, _, ending) =
                        parse_lines(&text, aliases, 1, false, &mut Vec::new());
                    (result.map(|_| (Program::default(), text.len())), ending)
                } else {
                    parse_first_ending(&text, aliases, 1, false)
                };
                let incomplete = matches!(full, Err(ParseError::Incomplete));
                if std::mem::take(&mut waits) {
                    // (Or an error, found the same once a line that may end the wait comes.)
                    assert!(
                        full.is_err(),
                        "{script:?}: {waiting:?} said {text:?} needs more, the parse: {full:?}"
                    );
                    WAITED.set(WAITED.get() + 1);
                }
                waiting = match &more {
                    Some(quick) => quick.clone().wait(),
                    None if incomplete => ending.clone().wait(),
                    None => None,
                };
                if more.is_some() {
                    assert!(
                        matches!(full, Err(ParseError::Incomplete)),
                        "{script:?}: LineByLine said {text:?} needs more, the parse: {full:?}"
                    );
                    quick += 1;
                    break;
                }
                lines.parsed(&text, &ending);
                match full {
                    Ok((_, used)) if used > 0 => {
                        text.drain(..used);
                        lines.reset();
                    }
                    Err(ParseError::Syntax(_)) => {
                        text.clear();
                        lines.reset();
                    }
                    _ => break,
                }
            }
        }
        quick
    }

    /// Scripts with compound commands nested and split over lines in many ways.
    fn generated_scripts() -> Vec<String> {
        let mut seed = 12345u64;
        let mut rand = move |n: u64| {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            (seed >> 33) % n
        };
        let mut scripts = Vec::new();
        for _ in 0..300 {
            let mut out = String::new();
            let mut open: Vec<&str> = Vec::new();
            for _ in 0..40 {
                let pick = rand(42);
                let line = match pick {
                    0 => {
                        open.push("fi");
                        "if true; then".to_string()
                    }
                    1 => {
                        open.push("done");
                        "while false; do".to_string()
                    }
                    2 => {
                        open.push("done");
                        "for i in a b\ndo".to_string()
                    }
                    3 => {
                        open.push("}");
                        "{".to_string()
                    }
                    4 => {
                        open.push(")");
                        "(".to_string()
                    }
                    5 => {
                        open.push(";; esac");
                        "case x in x)".to_string()
                    }
                    6 => {
                        open.push(")\"");
                        "y=\"$(".to_string()
                    }
                    7 => {
                        open.push("}");
                        "f() {".to_string()
                    }
                    8 => {
                        open.push("fi");
                        "if true\nthen".to_string()
                    }
                    9..=11 => match open.pop() {
                        Some(close) => close.to_string(),
                        None => "echo top".to_string(),
                    },
                    12 => "cat <<E\nbody fi )\n}\nE".to_string(),
                    13 => "echo 'a\nfi done )\n}'".to_string(),
                    14 => "echo a |\n  cat".to_string(),
                    15 => "echo a \\\n  b".to_string(),
                    16 => "# a comment with fi and ) in it".to_string(),
                    17 => "echo $(( 1 +\n 2 ))".to_string(),
                    18 => "echo `echo a`; echo \"b\"".to_string(),
                    19 => "else".to_string(),
                    20 => "echo a; fi".to_string(),
                    21 => "x=1 y=2; echo \"$x\" > /dev/null &".to_string(),
                    22 => "".to_string(),
                    23 => "echo \"${x:-a b}\" ${y#*/}".to_string(),
                    24 => "(echo a; echo b) | { read x; }".to_string(),
                    25 => "case y in (a|b) echo;; *) ;; esac".to_string(),
                    26 => "echo $(echo a\necho b)".to_string(),
                    27 => "true &&".to_string(),
                    28 => "done".to_string(),
                    29 => "elif false; then".to_string(),
                    30 => "elif true\nthen".to_string(),
                    31 => ";;\ny) echo y".to_string(),
                    32 => "(a|b)\necho ab ;;".to_string(),
                    33 => "esac".to_string(),
                    34 => "echo a ||".to_string(),
                    35 => "echo a |".to_string(),
                    36 => "then".to_string(),
                    37 => "! echo not".to_string(),
                    38 => {
                        open.push(")");
                        "x=$(true &&".to_string()
                    }
                    39 => {
                        open.push("2 ))");
                        "echo $(( 1 +".to_string()
                    }
                    40 => {
                        open.push(")");
                        "((cd /tmp) &&".to_string()
                    }
                    _ => "echo plain line".to_string(),
                };
                out.push_str(&line);
                out.push('\n');
            }
            while let Some(close) = open.pop() {
                out.push_str(close);
                out.push('\n');
            }
            scripts.push(out);
        }
        scripts
    }

    #[test]
    fn line_by_line_agrees_with_full_parses() {
        let mut quick = 0;
        for script in generated_scripts() {
            quick += line_by_line(&script);
            lines_at_a_time(&script, 2);
            lines_at_a_time(&script, 3);
            whole_text(&script);
        }
        // The sh-spec cases' scripts.
        let dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../slosh/tests/sh-spec");
        for entry in std::fs::read_dir(&dir).expect("sh-spec cases") {
            let path = entry.expect("sh-spec case").path();
            if path.extension().is_none_or(|ext| ext != "test") {
                continue;
            }
            let text = std::fs::read_to_string(&path).expect("sh-spec case");
            for case in text.split("\n#### ").skip(1) {
                let body = case.split_once('\n').map_or("", |(_, body)| body);
                let script = format!("{}\n", body.split("\n## ").next().unwrap_or_default());
                quick += line_by_line(&script);
                lines_at_a_time(&script, 2);
                lines_at_a_time(&script, 3);
                whole_text(&script);
            }
        }
        // (It is used, not only never wrong.)
        assert!(quick > 1000, "only {quick} quick answers");
    }

    #[test]
    fn line_by_line_aliases() {
        let aliases = |name: &str| match name {
            "end" => Some("fi".to_string()),
            "begin" => Some("if true; then".to_string()),
            "nothing" => Some(String::new()),
            "two" => Some("echo a\necho b".to_string()),
            "cont" => Some("echo \\".to_string()),
            _ => None,
        };
        let script = "if true; then\n  echo a\n  nothing\n  two\n  begin\n    echo b\n  end\n  echo c\nend\necho after\nbegin\necho x; end\n";
        assert!(line_by_line_with(script, &aliases) > 3);
        // An alias's text that ends with a backslash continues the line (no boundary there).
        for script in ["f() (\ncont\n((a) | b)\n", "(\ncont\n#)\necho after\n"] {
            line_by_line_with(script, &aliases);
        }
        // Aliases with the names of the words in Boundary::After's text: a reserved word is never
        // an alias where it is one.
        let reserved = |name: &str| match name {
            "if" | "then" | "else" | "elif" | "fi" | "while" | "do" | "done" | "case" | "esac"
            | "{" | "}" | "_" | ":" => Some("echo ) ; done fi".to_string()),
            _ => None,
        };
        for script in generated_scripts() {
            line_by_line_with(&script, &reserved);
        }
    }

    #[test]
    fn line_by_line_arithmetic() {
        // try_arith reads earlier text again when later text changes how a `((` reads: no
        // boundary inside one, or after one that ran out of text and fell back to commands.
        for script in [
            "echo $(( <<E # $(\n'\nE\n)) #' ; echo $(( ' ))\nread x\n",
            "echo $(( ; $(\n(( ' ))\nread x\n",
            "(( $' '\n' )) #'\nread x\n",
            "if true; then\n  (( $' '\n  echo a\n' )) #'\nfi\nread x\n",
        ] {
            line_by_line(script);
        }
        // Nor does it wait for a here-document after such a `((`: the next line may end it as
        // arithmetic.
        let (result, ending) = parse_first_ending("(( <<'E' \n", &|_| None, 1, false);
        assert!(matches!(result, Err(ParseError::Incomplete)));
        assert_eq!(ending.wait(), None);
        assert!(parse_first("(( <<'E' \nx )) ; echo hi\n", &|_| None, 1, false).is_ok());
    }

    #[test]
    fn line_by_line_parens_and_arith() {
        let lines = |line: &str| line.repeat(200);
        // Operator chains in (...) and $(...), with what can follow the `)`.
        let chain = format!("((cd /tmp) &&\n{}true) | cat\n", lines("true &&\n"));
        assert!(line_by_line(&chain) >= 199);
        let chain = format!("x=\"$(: &&\n{}true)\" ; echo\n", lines("true |\n"));
        assert!(line_by_line(&chain) >= 199);
        let chain = format!("(\n{}true\n)\n", lines("a &&\nb\n"));
        assert!(line_by_line(&chain) >= 399);
        for script in [
            "x=$(a &&\nb)'\nc'\n",
            "echo \"$(a &&\nb)\"\" &&\nc\"\n",
            "echo \"$(a |\nb)\" &&\nc\n",
            "(a ||\nb) )\nc\n",
            "(a &&\nb\nc &&\n) d\n",
            "x=$(a &&\ncase b in b) c;; esac)\n",
            "x=$(a &&\n# )\nb)\n",
        ] {
            line_by_line(script);
            lines_at_a_time(script, 2);
            whole_text(script);
        }
        // A `$((` that runs out of text: only a line that may end it is parsed.
        let before = WAITED.get();
        line_by_line(&format!("echo $((1 +\n{}2))\n", lines("1 +\n")));
        assert!(WAITED.get() - before >= 199, "{}", WAITED.get() - before);
        for script in [
            "echo $((1 +\n2 ) )\n",
            "echo $((1 +\n${x\n}))\n",
            "echo $((1 +\n`a`))\n",
            "for ((i = 0;\ni < 2;\ni++)); do :; done\n",
            "echo $((1 +\n'a' ) ; echo ')\n",
            "echo $((1 +\nfi\n2))\n",
        ] {
            line_by_line(script);
            lines_at_a_time(script, 2);
        }
    }

    #[test]
    fn line_by_line_deep() {
        // Past MAX_MARKS the whole text is parsed: nesting too deep is found where it was.
        let depth = MAX_MARKS + 20;
        let script = format!("{}{}", "{\n".repeat(depth), "}\n".repeat(depth));
        assert!(line_by_line(&script) >= MAX_MARKS);
    }

    #[test]
    fn line_by_line_long_command() {
        let mut script = String::from("if true; then\n");
        for i in 0..300 {
            script.push_str(&format!("  echo \"line {i}\" > /dev/null\n"));
        }
        script.push_str("fi\n");
        assert_eq!(line_by_line(&script), 300);
    }

    #[test]
    fn line_by_line_long_lines() {
        // A line continued many times, a long quoted string, and a long chain of && lines: a
        // line at a time, each is known to need more without a parse of all of it.
        let lines = |line: &str| line.repeat(200);
        let before = WAITED.get();
        line_by_line(&format!("set -- \\\n{}x\n", lines("a b \\\n")));
        line_by_line(&format!("echo 'a\n{}b'\n", lines("x \" $ \\\n")));
        line_by_line(&format!("echo \"a\n{}b\"\n", lines("x ' \\\n")));
        assert!(WAITED.get() - before >= 600, "{}", WAITED.get() - before);
        // The text after an operator is parsed as the command after it: `!` can't start one
        // after `|`, and a function's body after a newline is not after an operator.
        line_by_line("f()\na &&\nb\n");
        line_by_line("a |\n! b &&\nc\n");
        line_by_line("{ a |\n! b &&\nc\n}\n");
        // A chain of && lines in a compound command.
        let nested = format!("if a; then\n{}b\nfi\n", lines("true &&\n"));
        assert_eq!(line_by_line(&nested), 201);
        assert_eq!(whole_text(&nested), 201);
        // A line that makes the text an error while it waits.
        line_by_line("echo \"$(\nfi\n)\"\n");
        line_by_line("echo a \\\n) \\\nb\n");
        assert_eq!(
            line_by_line(&format!("true &&\n{}true\n", lines("echo a |\n"))),
            200
        );
        assert_eq!(
            whole_text(&format!("true &&\n{}true\n", lines("echo a |\n"))),
            200
        );
        assert_eq!(
            line_by_line(&format!(
                "true &&\n{}true\n",
                lines("echo a <<E &&\nbody\nE\n")
            )),
            600
        );
        // Case arms and elif chains: each line goes on with the compound command.
        assert_eq!(
            line_by_line(&format!(
                "case a in\n{}esac\n",
                lines("b) echo b\n  echo c ;;\n")
            )),
            400
        );
        assert_eq!(
            line_by_line(&format!("if a\nthen b\n{}fi\n", lines("elif c\nthen d\n"))),
            401
        );
        // Ended, and another started after it: the first command line ended.
        for step in 1..4 {
            for script in [
                "if a; then\nb\nfi\nwhile\nc\ndo d; done\n",
                "case a in\nb) c;;\nesac\ncase d in\ne) f;;\nesac\n",
                "{ if a; then\nb\nfi\nwhile\nc\ndo d; done\n}\n",
                "a &&\nif b; then\nc\nfi\nd &&\ne\n",
            ] {
                lines_at_a_time(script, step);
                whole_text(script);
            }
        }
    }
}
