//! A hand-written recursive-descent parser for the POSIX shell language (XCU 2.3 and 2.10),
//! with the lexer folded in: it reads characters and builds the tree directly.  Parsing never
//! runs anything.  Aliases are substituted as text, as POSIX describes (2.3.1).

use super::ast::*;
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
    parse_lines(text, aliases, 1, false, &mut Vec::new()).0
}

thread_local! {
    /// The here-document the last parse that ran out of text stopped in (see heredoc_wait).
    static HEREDOC_WAIT: std::cell::RefCell<Option<HereDocWait>> =
        const { std::cell::RefCell::new(None) };
    /// The last parse_first or parse_lines ran out of text at a command boundary (see
    /// Parser::at_boundary).
    static AT_BOUNDARY: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Did the last parse (parse_first, parse, parse_lines) that was Incomplete run out of text at a
/// command boundary inside a compound command (see LineByLine)?
pub(crate) fn incomplete_at_boundary() -> bool {
    AT_BOUNDARY.get()
}

/// Checks, a line at a time, whether a command read a line at a time is complete, in time
/// linear in its length rather than quadratic.  The readers of a script on a pipe can't read
/// past the end of a command (what follows may be a command's input), so they parse what they
/// have after each line; a long compound command (a function, an `if`) was parsed again in
/// full for each line.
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
#[derive(Debug, Default)]
pub struct LineByLine {
    /// Where in the text a parse ran out at a command boundary, innermost last.
    marks: Vec<usize>,
}

/// More marks than this (compound commands nested this deep) and the whole text is parsed
/// again: a parse after a mark starts shallow, and would not find nesting too deep.
const MAX_MARKS: usize = 100;

impl LineByLine {
    /// True if text (the text checked before, with more lines after it) certainly still needs
    /// more, found without parsing all of it.  If false, parse it all and tell parsed.
    pub fn still_incomplete(&mut self, text: &str, aliases: Aliases) -> bool {
        if !text.ends_with('\n') {
            self.marks.clear();
            return false;
        }
        while let Some(&mark) = self.marks.last() {
            match parse_after_boundary(&text[mark..], aliases) {
                Some(Ok(())) => {
                    // Complete commands: the boundary is now at the end.
                    self.marks.pop();
                    self.marks.push(text.len());
                    return true;
                }
                Some(Err(true)) if self.marks.len() < MAX_MARKS => {
                    self.marks.push(text.len());
                    return true;
                }
                Some(Err(true)) => {
                    self.marks.clear();
                    return false;
                }
                Some(Err(false)) => return true,
                // An error by itself: it may end something from before the mark.
                None => {
                    self.marks.pop();
                }
            }
        }
        false
    }

    /// After a parse of all of text: incomplete if it needed more (and then
    /// incomplete_at_boundary says where it stopped).
    pub fn parsed(&mut self, text: &str, incomplete: bool) {
        self.marks.clear();
        if incomplete && incomplete_at_boundary() && text.ends_with('\n') {
            self.marks.push(text.len());
        }
    }

    /// The text checked starts somewhere else now.
    pub fn reset(&mut self) {
        self.marks.clear();
    }
}

/// Parse text that follows a command boundary (see LineByLine) by itself: Some(Ok) if it is
/// complete, Some(Err(at a boundary)) if it needs more, None if it is an error.
fn parse_after_boundary(text: &str, aliases: Aliases) -> Option<std::result::Result<(), bool>> {
    set_heredoc_wait(None);
    let mut parser = Parser::new(text, aliases, 1);
    let result = parser.program(None, &[]);
    let result = parser
        .incomplete(result)
        .and_then(|mut program| parser.finish(&mut program));
    match result {
        Ok(()) => {
            set_heredoc_wait(None);
            Some(Ok(()))
        }
        // (A here-document it ran out in is waited for as after any parse.)
        Err(ParseError::Incomplete) => Some(Err(parser.at_boundary)),
        Err(ParseError::Syntax(_)) => {
            set_heredoc_wait(None);
            None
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

/// If the last parse (parse, parse_at, parse_first) was incomplete because it was reading a
/// here-document body when the text ran out, that body: until a line that may end it comes
/// (HereDocWait::line_may_end), more text leaves the parse incomplete, so it needn't be done
/// again.  This makes reading a long here-document a line at a time linear, not quadratic.
pub fn heredoc_wait() -> Option<HereDocWait> {
    HEREDOC_WAIT.with(|wait| wait.borrow().clone())
}

fn set_heredoc_wait(wait: Option<HereDocWait>) {
    HEREDOC_WAIT.with(|cell| *cell.borrow_mut() = wait);
}

/// parse, for text that starts on line first_line of its script, to run: each command gets its
/// line (Command::line) counted from there, and an error makes its line the current one
/// (crate::lineno), so the message says where it is (for an unexpected end, where the text
/// ends).  The text is all there is, so as in sh its end ends a here-document, and a backslash
/// at the end is itself.
pub fn parse_at(text: &str, aliases: Aliases, first_line: usize) -> Result<Program> {
    let mut warnings = Vec::new();
    let (result, line) = parse_lines(text, aliases, first_line, true, &mut warnings);
    if result.is_err() {
        crate::set_lineno(line);
    } else {
        print_warnings(warnings);
    }
    result
}

/// Print the warnings of a parse that is run (not one that only checks if text is complete, or
/// is done again with more text).
fn print_warnings(warnings: Vec<String>) {
    for warning in warnings {
        errln!("{}: warning: {warning}", crate::msg_prefix());
    }
}

/// parse_at for the first command line of text only (the and-or lists up to a newline, and the
/// bodies of its here-documents after it), as sh reads a script: returns it and how many bytes
/// of text it took.  Unless whole (the text is all there is), a line that may go on in more
/// text is Incomplete.  Blank lines and comments alone are an empty program.
pub(crate) fn parse_first(
    text: &str,
    aliases: Aliases,
    first_line: usize,
    whole: bool,
) -> Result<(Program, usize)> {
    set_heredoc_wait(None);
    let mut parser = Parser::new(text, aliases, first_line);
    parser.whole = whole;
    parser.one_line = true;
    let result = parser.program(None, &[]);
    let result = parser.incomplete(result).and_then(|mut program| {
        parser.finish(&mut program)?;
        // Where it ends in text (alias substitutions changed the chars).
        let used = parser.pos.saturating_add_signed(-parser.spliced);
        let bytes = text
            .char_indices()
            .nth(used)
            .map_or(text.len(), |(at, _)| at);
        Ok((program, bytes))
    });
    if !matches!(result, Err(ParseError::Incomplete)) {
        set_heredoc_wait(None);
    }
    AT_BOUNDARY.set(matches!(result, Err(ParseError::Incomplete)) && parser.at_boundary);
    if result.is_err() {
        crate::set_lineno(parser.error_line(&result));
    } else {
        print_warnings(parser.warnings);
    }
    result
}

/// Text to be expanded as a here-document body is (parameters, `$(...)`, `$((...))` and
/// backslashes before `$`, `` ` `` and `\\`), such as `$PS4`.
pub(crate) fn parse_expandable(text: &str) -> Result<Word> {
    let mut parser = Parser::new(text, &|_| None, crate::lineno());
    let parts = parser.dquoted(true)?;
    let mut word = Word(vec![WordPart::DQuoted(parts)]);
    let result = parser.fill_heredocs_word(&mut word);
    // Not a reader's parse: nothing waits.
    set_heredoc_wait(None);
    result.map(|()| word)
}

/// parse_at, without making the line of an error the current one (it is returned) or printing
/// warnings (they are added to warnings).
fn parse_lines(
    text: &str,
    aliases: Aliases,
    first_line: usize,
    whole: bool,
    warnings: &mut Vec<String>,
) -> (Result<Program>, usize) {
    set_heredoc_wait(None);
    let mut parser = Parser::new(text, aliases, first_line);
    parser.whole = whole;
    let result = parser.program(None, &[]);
    let result = parser.incomplete(result).and_then(|mut program| {
        parser.finish(&mut program)?;
        Ok(program)
    });
    if !matches!(result, Err(ParseError::Incomplete)) {
        set_heredoc_wait(None);
    }
    AT_BOUNDARY.set(matches!(result, Err(ParseError::Incomplete)) && parser.at_boundary);
    let line = parser.error_line(&result);
    warnings.append(&mut parser.warnings);
    (result, line)
}

/// A here-document whose body is read after the next newline.
struct PendingHereDoc {
    id: usize,
    /// The $(...) nesting it is in: its body follows a newline at the same depth.
    depth: usize,
    delimiter: String,
    strip_tabs: bool,
    quoted: bool,
}

struct Parser<'a> {
    /// The line the text starts on (see parse_at).
    first_line: usize,
    /// The last place line_at was asked about, and its line (from 0).
    line_at: std::cell::Cell<(usize, usize)>,
    /// Once an alias was substituted: for each char, whether it is the script's own (an
    /// alias's newlines are not lines of the script).
    own_chars: Option<Vec<bool>>,
    chars: Vec<char>,
    pos: usize,
    aliases: Aliases<'a>,
    /// Aliases being substituted: the name and the end of its text (an alias is not substituted
    /// again inside its own text).
    active_aliases: Vec<(String, usize)>,
    /// Where the text of the last alias substituted for a command name ends, if that text ended
    /// with a blank (the word after it is checked for an alias too).
    alias_after: Option<usize>,
    /// Here-documents waiting for the next newline.
    pending: Vec<PendingHereDoc>,
    /// Here-document bodies by id; a here-document's target holds its id until it is filled in.
    bodies: Vec<Option<Word>>,
    /// The text ends with a line continuation (a backslash-newline outside quotes).
    continued_at_end: bool,
    /// The line continuations the text ends with were moved there by join: the text's own end
    /// is the char before them.
    moved_to_end: bool,
    /// Each rotation join made (from, to), so that try_arith can undo them when it reads the
    /// text again.
    rotations: Vec<(usize, usize)>,
    /// The text is all there is (see parse_at): its end ends a here-document.
    whole: bool,
    /// Parse only the first command line (see parse_first).
    one_line: bool,
    /// How many chars alias substitutions added (or took away, if negative).
    spliced: isize,
    /// Warnings to print if what was parsed runs (see print_warnings).
    warnings: Vec<String>,
    /// Was the nesting limit hit?  The error then stands: reading the text another way (see
    /// try_arith) would only hit it again, once more for every level.
    too_deep: bool,
    /// How many `'` arith_expr has met (see try_arith).
    arith_squotes: usize,
    /// Where try_arith found a `((` that is not arithmetic: it doesn't read it as that again
    /// (nested `$((echo $((echo ...`, each level read twice, would take 2^levels).  Forgotten
    /// when chars move (an alias, a join).
    not_arith: std::collections::HashSet<usize>,
    /// The text ran out where a command could start, in the list of a compound command (after
    /// a whole line, nothing pending): see LineByLine.  Only for the Incomplete that is the
    /// parse's result (try_arith, which reads text again after one, clears it).
    at_boundary: bool,
    /// How many `((` try_arith is reading as arithmetic (no boundary in one: see LineByLine).
    in_arith: usize,
    /// try_arith read a `((` as commands because the text ran out in it: more text may make it
    /// arithmetic, so the parse has no boundary, and waits for no here-document.
    arith_fell_back: bool,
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
    fn new(text: &str, aliases: Aliases<'a>, first_line: usize) -> Self {
        Self {
            first_line,
            line_at: std::cell::Cell::new((0, 0)),
            own_chars: None,
            chars: text.chars().collect(),
            pos: 0,
            aliases,
            active_aliases: Vec::new(),
            alias_after: None,
            pending: Vec::new(),
            bodies: Vec::new(),
            continued_at_end: false,
            moved_to_end: false,
            rotations: Vec::new(),
            whole: false,
            one_line: false,
            spliced: 0,
            warnings: Vec::new(),
            too_deep: false,
            arith_squotes: 0,
            not_arith: std::collections::HashSet::new(),
            at_boundary: false,
            in_arith: 0,
            arith_fell_back: false,
            depth: 0,
            assign_value: false,
        }
    }

    fn peek(&self) -> Option<char> {
        self.chars.get(self.pos).copied()
    }

    fn peek_at(&self, offset: usize) -> Option<char> {
        self.chars.get(self.pos + offset).copied()
    }

    fn looking_at(&self, text: &str) -> bool {
        text.chars()
            .enumerate()
            .all(|(i, ch)| self.peek_at(i) == Some(ch))
    }

    /// Line continuations (backslash-newlines) at `at`, in front of a char that continues the
    /// token being read (one that `continues` accepts): move them after that char, so the
    /// token's chars are together (`&\<newline>&` is `&&`).  Where they end up, after the token,
    /// they are skipped as a blank is.  The char before `at` must be part of the token (not a
    /// backslash).  Returns the char at `at`.
    fn join(&mut self, at: usize, continues: impl Fn(char) -> bool) -> Option<char> {
        let mut end = at;
        while self.chars.get(end) == Some(&'\\') && self.chars.get(end + 1) == Some(&'\n') {
            end += 2;
        }
        if end > at && end == self.chars.len() && !self.moved_to_end {
            // The token may go on in more text (see incomplete).
            self.continued_at_end = true;
        }
        // Not a backslash: it would quote the char after it (one char is moved).
        if end > at
            && self
                .chars
                .get(end)
                .is_some_and(|&ch| ch != '\\' && continues(ch))
        {
            if self.chars[end] == '\'' {
                // Moved into single quotes they would be literal ($\<newline>'a' is $'a'):
                // skip them if they are next, else leave them.
                if at == self.pos {
                    self.pos = end;
                }
                return self.chars.get(at.max(self.pos)).copied();
            }
            if self.line_at.get().0 > at {
                // Newlines after at move: count lines from at.
                self.line_at(at);
            }
            self.chars[at..=end].rotate_right(1);
            self.rotations.push((at, end));
            self.not_arith.clear();
            self.moved_to_end |= end + 1 == self.chars.len();
            if let Some(own) = &mut self.own_chars {
                own[at..=end].rotate_right(1);
            }
        }
        self.chars.get(at).copied()
    }

    /// peek_at(offset), where the chars from pos on are a token's while `continues` accepts
    /// them: they are joined (see join) up to offset.
    fn op_at(&mut self, offset: usize, continues: impl Fn(char) -> bool) -> Option<char> {
        for i in 1..=offset {
            self.join(self.pos + i, &continues)?;
        }
        self.peek_at(offset)
    }

    /// looking_at for an operator, with its chars joined (see join).
    fn looking_at_op(&mut self, text: &str) -> bool {
        for (i, ch) in text.chars().enumerate() {
            let found = if i == 0 {
                self.peek()
            } else {
                self.join(self.pos + i, |found| found == ch)
            };
            if found != Some(ch) {
                return false;
            }
        }
        true
    }

    /// Join (see join) the chars of a plain word from `at`, as for a reserved word or a name;
    /// returns its end.
    fn join_word_at(&mut self, mut at: usize) -> usize {
        let plain = |ch: char| !is_word_end(ch) && !matches!(ch, '\'' | '"' | '\\' | '`');
        while self.join(at, plain).is_some_and(plain) {
            at += 1;
        }
        at
    }

    fn join_word(&mut self) {
        self.join_word_at(self.pos);
    }

    /// Is the char at pos the text's own (not from an alias)?
    fn own_char(&self, pos: usize) -> bool {
        self.own_chars.as_ref().is_none_or(|own| own[pos])
    }

    /// The line (counted from first_line) of the char at pos.  Lines are counted from the last
    /// place asked about, as commands are parsed in order.
    fn line_at(&self, pos: usize) -> usize {
        let (from, line) = self.line_at.get();
        let pos = pos.min(self.chars.len());
        let newlines = |a: usize, b: usize| match &self.own_chars {
            None => self.chars[a..b].iter().filter(|&&c| c == '\n').count(),
            Some(own) => (a..b).filter(|&i| self.chars[i] == '\n' && own[i]).count(),
        };
        let line = if pos >= from {
            line + newlines(from, pos)
        } else {
            line - newlines(pos, from)
        };
        self.line_at.set((pos, line));
        self.first_line + line
    }

    fn text(&self, start: usize, end: usize) -> String {
        self.chars[start..end].iter().collect()
    }

    /// The token at the current position, for an error message.
    fn token(&self) -> String {
        for op in [";;", "&&", "||", ";", "&", "|", "(", ")"] {
            if self.looking_at(op) {
                return op.to_string();
            }
        }
        if let Some(end) = self.plain_word_end() {
            return self.text(self.pos, end);
        }
        match self.peek() {
            None | Some('\n') => "newline".to_string(),
            Some(ch) => ch.to_string(),
        }
    }

    /// Skip a backslash-newline (a line continuation).
    fn continuation(&mut self) {
        self.pos += 2;
        self.continued_at_end |= self.pos == self.chars.len() && !self.moved_to_end;
    }

    /// Skip blanks, line continuations and a comment (up to, not including, the newline).  The
    /// plain word after them, if any, is joined (see join_word), so a reserved word or name can
    /// be recognized.
    fn skip_blanks(&mut self) {
        loop {
            match self.peek() {
                Some(ch) if is_blank(ch) => self.pos += 1,
                Some('\\') if self.peek_at(1) == Some('\n') => self.continuation(),
                Some('#') => {
                    while self.peek().is_some_and(|ch| ch != '\n') {
                        self.pos += 1;
                    }
                }
                _ => return self.join_word(),
            }
        }
    }

    /// A syntax error after the parser came to a line continuation at the end of the text
    /// (where it was reading a token: `>\<newline>`) may not be one once more text follows,
    /// unless the text is all there is.
    fn incomplete<T>(&self, result: Result<T>) -> Result<T> {
        match result {
            Err(ParseError::Syntax(_)) if self.continued_at_end && !self.whole => {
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
        } else if !self.pending.is_empty() || self.continued_at_end {
            return Err(ParseError::Incomplete);
        }
        self.fill_heredocs_program(program)
    }

    /// The line to report an error in result at: where the parser stopped, or for an
    /// unexpected end, where the text ends.
    fn error_line<T>(&self, result: &Result<T>) -> usize {
        match result {
            Err(ParseError::Incomplete) => self.line_at(self.chars.len()),
            _ => self.line_at(self.pos),
        }
    }

    /// Consume a newline and read the bodies of the here-documents waiting for it.
    fn newline(&mut self) -> Result<()> {
        self.pos += 1;
        self.read_bodies()
    }

    /// Read the bodies of the here-documents waiting (here, after a newline).
    fn read_bodies(&mut self) -> Result<()> {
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
                        Some('\n') if self.own_char(self.pos) => {
                            self.newline()?;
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
                    self.at_boundary = !self.whole
                        && self.in_arith == 0
                        && !self.arith_fell_back
                        && self.pending.is_empty()
                        && !self.continued_at_end
                        && !self.moved_to_end
                        && self.pos == self.chars.len()
                        && self.pos > 0
                        && self.chars[self.pos - 1] == '\n'
                        && self.own_char(self.pos - 1);
                    return Err(ParseError::Incomplete);
                }
                // More text could go on with the line (a comment or word cut short).
                None if first_line_only
                    && !self.whole
                    && self.pos > 0
                    && (self.chars[self.pos - 1] != '\n' || !self.own_char(self.pos - 1)) =>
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
                self.alias_after = None;
                break;
            }
            let and_or = self.and_or()?;
            self.skip_blanks();
            let background = match self.peek() {
                Some('&') => {
                    self.pos += 1;
                    true
                }
                Some(';') if ends.contains(&";;") && self.case_arm_end() => false,
                Some(';') if self.op_at(1, |ch| ch == ';') != Some(';') => {
                    self.pos += 1;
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
        Ok(Program(items))
    }

    fn and_or(&mut self) -> Result<AndOr> {
        let first = self.pipeline()?;
        let mut rest = Vec::new();
        loop {
            self.skip_blanks();
            let op = if self.looking_at_op("&&") {
                AndOrOp::And
            } else if self.looking_at_op("||") {
                AndOrOp::Or
            } else {
                return Ok(AndOr { first, rest });
            };
            self.pos += 2;
            self.linebreak_aliases()?;
            rest.push((op, self.pipeline()?));
        }
    }

    fn pipeline(&mut self) -> Result<Pipeline> {
        self.skip_blanks();
        // `! ! cmd` is cmd (as bash).
        let mut bang = false;
        while self.at_bang() {
            bang = !bang;
            self.pos += 1;
            // A command starts here: an alias too (`alias not='! '; not not cmd`, as bash).
            self.command_aliases();
            self.skip_blanks();
            // A pipeline follows (`!` alone, or `! | cmd`, is an error, as in bash and dash).
            if matches!(self.peek(), Some('\n' | ';' | '&' | '|' | ')')) {
                return Err(syntax_near(&self.token()));
            }
        }
        let mut commands = vec![self.command()?];
        loop {
            self.skip_blanks();
            if self.peek() == Some('|') && self.op_at(1, |ch| ch == '|') != Some('|') {
                self.pos += 1;
                self.linebreak_aliases()?;
                // Only a pipeline starts with `!`, not a command in one.
                if self.at_bang() {
                    return Err(syntax_near("!"));
                }
                commands.push(self.command()?);
            } else {
                return Ok(Pipeline { bang, commands });
            }
        }
    }

    /// Is the `!` reserved word next?  A word of its own: `!` then a blank, a newline, the end
    /// or an operator, maybe after line continuations (but not !\x, or `!=`).
    fn at_bang(&mut self) -> bool {
        self.peek() == Some('!') && {
            let _ = self.op_at(1, |_| false);
            let mut at = self.pos + 1;
            while self.chars.get(at) == Some(&'\\') && self.chars.get(at + 1) == Some(&'\n') {
                at += 2;
            }
            self.chars.get(at).is_none_or(|&ch| {
                is_blank(ch) || matches!(ch, '\n' | ';' | '&' | '|' | '(' | ')' | '<' | '>')
            })
        }
    }

    fn command(&mut self) -> Result<Command> {
        if crate::stack::low() {
            self.too_deep = true;
            return Err(ParseError::Syntax(crate::stack::TOO_DEEP.into()));
        }
        // Substitute an alias for the command name first: its text can start a subshell.
        self.command_aliases();
        let alias_after = self.alias_after.take();
        let start = self.pos;
        let kind = match self.peek() {
            None => return Err(ParseError::Incomplete),
            _ if let Some(word) = self.reserved_word() => {
                self.pos += word.chars().count();
                self.compound(word)?
            }
            // name() compound-command
            _ if let Some((name, after)) = self.function_head() => {
                self.pos = after;
                let body = self.function_body()?;
                return Ok(Command {
                    kind: CommandKind::FuncDef {
                        name,
                        body: Rc::new(body),
                    },
                    redirects: Vec::new(),
                    text: self.text(start, self.pos),
                    line: self.line_at(start),
                });
            }
            // (( expression )) (bash), unless it is a subshell in a subshell: ((a) | b).
            Some('(')
                if self.op_at(1, |ch| ch == '(') == Some('(')
                    && let Some(expr) = self.try_arith()? =>
            {
                CommandKind::Arith(expr)
            }
            Some('(') => {
                self.pos += 1;
                let program = self.program(Some(')'), &[])?;
                if program.0.is_empty() {
                    return Err(syntax_near(")"));
                }
                self.pos += 1;
                CommandKind::Subshell(program)
            }
            Some(';' | '&' | '|' | ')' | '\n') => return Err(syntax_near(&self.token())),
            Some(_) => return self.simple_command(start, alias_after),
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
                return Err(syntax_near(&self.word_text()?));
            } else {
                break;
            }
        }
        let text = self.text(start, self.pos);
        Ok(Command {
            kind,
            redirects,
            text,
            line: self.line_at(start),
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
            let start = self.pos;
            let Some(end) = self.plain_word_end() else {
                return substituted;
            };
            let name = self.text(start, end);
            // 2>f: the 2 is a redirection's fd, not a word (also 2\<newline>>f).
            let mut after = end;
            while self.chars.get(after) == Some(&'\\') && self.chars.get(after + 1) == Some(&'\n') {
                after += 2;
            }
            if name.bytes().all(|b| b.is_ascii_digit())
                && matches!(self.chars.get(after), Some('<' | '>'))
            {
                return substituted;
            }
            self.pos = end;
            match self.substitute_alias(&name, start) {
                Some(after) => {
                    self.alias_after = after.or(self.alias_after);
                    substituted = true;
                }
                None => {
                    self.pos = start;
                    return substituted;
                }
            }
        }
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
        let end = self.plain_word_end()?;
        let word = self.text(self.pos, end);
        RESERVED.into_iter().find(|reserved| *reserved == word)
    }

    /// Consume the reserved word `word` (after any newlines), or fail.
    fn expect(&mut self, word: &str) -> Result<()> {
        self.skip_linebreaks()?;
        // then, do and the rest are where a command starts, so an alias can stand for them;
        // `in` is not.
        if word != "in" {
            self.command_aliases();
            self.alias_after = None;
        }
        match self.reserved_word() {
            Some(found) if found == word => {
                self.pos += word.len();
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
                        Some("elif") => self.pos += 4,
                        Some("else") => {
                            self.pos += 4;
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
                    body,
                }
            }
            "for" => self.for_loop()?,
            "case" => self.case()?,
            _ => return Err(syntax_near(word)),
        })
    }

    /// `name ( )` here (a function definition): the name and where the `)` ends.  As bash,
    /// any plain word without `=` is a name (`git-clean() { ...; }`).
    fn function_head(&mut self) -> Option<(String, usize)> {
        let end = self.plain_word_end()?;
        let name = self.text(self.pos, end);
        if name.contains('=') {
            return None;
        }
        let mut at = end;
        let mut skip_blanks = |at: &mut usize| loop {
            match self.chars.get(*at) {
                Some(ch) if is_blank(*ch) => *at += 1,
                Some('\\') if self.chars.get(*at + 1) == Some(&'\n') => {
                    *at += 2;
                    // `f ( \<newline>` may go on in more text (see incomplete).
                    self.continued_at_end |= *at == self.chars.len() && !self.moved_to_end;
                }
                _ => break,
            }
        };
        skip_blanks(&mut at);
        (self.chars.get(at) == Some(&'(')).then_some(())?;
        at += 1;
        skip_blanks(&mut at);
        (self.chars.get(at) == Some(&')')).then_some(())?;
        Some((name, at + 1))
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
        let Some(end) = self.plain_word_end() else {
            return match self.peek() {
                None => Err(ParseError::Incomplete),
                _ => Err(syntax_near(&self.token())),
            };
        };
        let name = self.text(self.pos, end);
        if name.contains('=') || RESERVED.contains(&name.as_str()) {
            return Err(syntax_near(&name));
        }
        match self.function_head() {
            Some((_, after)) => self.pos = after,
            None => self.pos = end,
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
            self.pos += 1;
        }
        self.expect("do")?;
        let body = self.body(&["done"])?;
        self.expect("done")?;
        let step = exprs.pop().unwrap_or_default();
        let cond = exprs.pop().unwrap_or_default();
        let init = exprs.pop().unwrap_or_default();
        Ok(CommandKind::ArithFor {
            init,
            cond,
            step,
            body,
        })
    }

    /// `for name [in word...]; do list; done` after the `for`.
    fn for_loop(&mut self) -> Result<CommandKind> {
        self.skip_blanks();
        if self.looking_at_op("((") {
            self.pos += 2;
            return self.arith_for();
        }
        let Some(end) = self.plain_word_end() else {
            return match self.peek() {
                None => Err(ParseError::Incomplete),
                _ => Err(syntax_near(&self.token())),
            };
        };
        let name = self.text(self.pos, end);
        if !name.chars().next().is_some_and(is_name_start) || !name.chars().all(is_name_char) {
            return Err(ParseError::Syntax(format!(
                "`{name}': not a valid identifier"
            )));
        }
        self.pos = end;
        self.skip_blanks();
        let mut words = None;
        if self.peek() == Some(';') {
            self.pos += 1;
        } else {
            self.skip_linebreaks()?;
            if self.reserved_word() == Some("in") {
                self.pos += 2;
                let mut list = Vec::new();
                loop {
                    self.skip_blanks();
                    match self.peek() {
                        None => return Err(ParseError::Incomplete),
                        Some(';') if self.op_at(1, |ch| ch == ';') != Some(';') => {
                            self.pos += 1;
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
        Ok(CommandKind::For { name, words, body })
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
                self.pos += 4;
                break;
            }
            if self.peek() == Some('(') {
                self.pos += 1;
            }
            let mut patterns = Vec::new();
            loop {
                self.skip_blanks();
                match self.peek() {
                    None => return Err(ParseError::Incomplete),
                    Some(ch) if is_word_end(ch) => return Err(syntax_near(&self.token())),
                    _ => patterns.push(self.word(false)?),
                }
                self.skip_blanks();
                match self.peek() {
                    Some('|') => self.pos += 1,
                    Some(')') => {
                        self.pos += 1;
                        break;
                    }
                    None => return Err(ParseError::Incomplete),
                    _ => return Err(syntax_near(&self.token())),
                }
            }
            let body = self.program(None, &["esac", ";;"])?;
            let end = if self.looking_at_op(";;&") {
                self.pos += 3;
                CaseEnd::Continue
            } else if self.looking_at_op(";;") {
                self.pos += 2;
                CaseEnd::Break
            } else if self.looking_at_op(";&") {
                self.pos += 2;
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
    fn case_arm_end(&mut self) -> bool {
        self.looking_at_op(";;") || self.looking_at_op(";&")
    }

    /// The end of the word here if it is plain text (no quotes, $, ` or \\), else None.
    fn plain_word_end(&self) -> Option<usize> {
        let mut end = self.pos;
        while let Some(&ch) = self.chars.get(end) {
            if is_word_end(ch) {
                break;
            }
            if ch == '\\' && self.chars.get(end + 1) == Some(&'\n') {
                // Line continuations after the word (see join) end it if a blank or an
                // operator follows them.
                let mut after = end;
                while self.chars.get(after) == Some(&'\\')
                    && self.chars.get(after + 1) == Some(&'\n')
                {
                    after += 2;
                }
                if self.chars.get(after).is_none_or(|&ch| is_word_end(ch)) {
                    break;
                }
                return None;
            }
            if matches!(ch, '\'' | '"' | '\\' | '$' | '`') {
                return None;
            }
            end += 1;
        }
        (end > self.pos).then_some(end)
    }

    /// The text of the next word (for an error message).
    fn word_text(&mut self) -> Result<String> {
        let start = self.pos;
        self.word(false)?;
        Ok(self.text(start, self.pos))
    }

    /// A simple command from start.  alias_after: the end of an alias's text that ended with a
    /// blank (the word after it is checked for an alias too).
    fn simple_command(&mut self, start: usize, mut alias_after: Option<usize>) -> Result<Command> {
        let mut assigns = Vec::new();
        let mut words: Vec<Word> = Vec::new();
        let mut redirects = Vec::new();
        loop {
            self.skip_blanks();
            if let Some(redirect) = self.redirect()? {
                redirects.push(redirect);
                continue;
            }
            match self.peek() {
                None | Some('\n' | ';' | '&' | '|' | ')') => break,
                Some('(') => return Err(syntax_near("(")),
                _ => {}
            }
            let word_start = self.pos;
            // A tilde after = is expanded in an assignment, and in the arguments of the
            // declaration built-ins (export NAME=~/x).
            // A command's assignments, or the arguments of a declaration utility (also after
            // `command`).
            let assignment_place = words.is_empty()
                || words
                    .iter()
                    .find(|word| word.as_literal() != Some("command"))
                    .is_some_and(|word| {
                        matches!(word.as_literal(), Some("export" | "readonly" | "local"))
                    });
            let word = self.word(assignment_place)?;
            let after_alias = alias_after.is_some_and(|end| word_start >= end);
            if (words.is_empty() || after_alias)
                && let Some(name) = word.as_literal().map(str::to_string)
                && let Some(end) = self.substitute_alias(&name, word_start)
            {
                alias_after = end.or(alias_after);
                continue;
            }
            if after_alias {
                alias_after = None;
            }
            if words.is_empty()
                && let Some(assign) = assignment(&word)
            {
                assigns.push(assign);
                continue;
            }
            words.push(word);
        }
        let text = self.text(start, self.pos).trim_end().to_string();
        Ok(Command {
            kind: CommandKind::Simple { assigns, words },
            redirects,
            text,
            line: self.line_at(start),
        })
    }

    /// If word is an alias name (unquoted, and not inside its own substitution), replace it in
    /// the text with the alias's value.  Returns None if it is not an alias, else Some with the
    /// end of the alias text if it ends with a blank (so the next word is checked too).
    fn substitute_alias(&mut self, name: &str, start: usize) -> Option<Option<usize>> {
        self.active_aliases.retain(|(_, end)| *end > start);
        if self.active_aliases.iter().any(|(active, _)| active == name) {
            return None;
        }
        let value = (self.aliases)(name)?;
        let ends_blank = value.ends_with([' ', '\t']);
        let value: Vec<char> = value.chars().collect();
        let len = value.len();
        let removed = self.pos - start;
        let old_end = self.pos;
        self.chars.splice(start..self.pos, value);
        self.spliced += len as isize - removed as isize;
        self.not_arith.clear();
        let own = self
            .own_chars
            .get_or_insert_with(|| vec![true; self.chars.len() - len + removed]);
        own.splice(start..old_end, std::iter::repeat_n(false, len));
        // Places after the alias moved.
        if self.line_at.get().0 > start {
            self.line_at.set((0, 0));
        }
        for (_, end) in self.active_aliases.iter_mut() {
            // Ends after the replaced word move with the text; one inside it ends here.
            *end = if *end >= old_end {
                *end + len - removed
            } else {
                (*end).min(start)
            };
        }
        self.active_aliases.push((name.to_string(), start + len));
        self.pos = start;
        Some(ends_blank.then_some(start + len))
    }

    /// A redirection at the current position, if there is one.
    fn redirect(&mut self) -> Result<Option<Redirect>> {
        let start = self.pos;
        let mut digits = 0;
        let fd_char = |ch: char| ch.is_ascii_digit() || ch == '<' || ch == '>';
        while self
            .op_at(digits, fd_char)
            .is_some_and(|ch| ch.is_ascii_digit())
        {
            digits += 1;
        }
        let fd = if digits > 0 && matches!(self.op_at(digits, fd_char), Some('<' | '>')) {
            let fd = self.text(start, start + digits).parse::<i32>().ok();
            self.pos += digits;
            if fd.is_none() {
                return Err(ParseError::Syntax("file descriptor out of range".into()));
            }
            fd
        } else {
            None
        };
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
        let Some((text, op)) = ops.into_iter().find(|(text, _)| self.looking_at_op(text)) else {
            return Ok(None);
        };
        self.pos += text.len();
        self.skip_blanks();
        if self.peek().is_none_or(is_word_end) {
            return Err(syntax_near(&self.token()));
        }
        let target = self.word(false)?;
        let target = if matches!(op, RedirOp::HereDoc | RedirOp::HereDocTabs) {
            let id = self.bodies.len();
            self.bodies.push(None);
            self.pending.push(PendingHereDoc {
                id,
                depth: self.depth,
                delimiter: literal_text(&target),
                strip_tabs: op == RedirOp::HereDocTabs,
                quoted: target
                    .0
                    .iter()
                    .any(|part| matches!(part, WordPart::Quoted(_) | WordPart::DQuoted(_))),
            });
            Word(vec![WordPart::Lit(id.to_string())])
        } else {
            target
        };
        Ok(Some(Redirect { fd, op, target }))
    }

    /// Read a word (the caller has checked that one starts here).  assignment_place: a word that
    /// starts with NAME= is an assignment, where a tilde after the first = or a : is expanded.
    fn word(&mut self, assignment_place: bool) -> Result<Word> {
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
                '\\' => match self.peek_at(1) {
                    // At the end of all the text, a backslash is itself (as sh).
                    None if self.whole => {
                        self.pos += 1;
                        WordPart::Quoted("\\".into())
                    }
                    None => return Err(ParseError::Incomplete),
                    Some('\n') => {
                        self.continuation();
                        continue;
                    }
                    Some(ch) => {
                        self.pos += 2;
                        WordPart::Quoted(ch.to_string())
                    }
                },
                '\'' => {
                    self.pos += 1;
                    WordPart::Quoted(self.until('\'')?)
                }
                '"' => {
                    self.pos += 1;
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
                            self.pos += 1;
                            lit.push('~');
                            continue;
                        }
                    }
                }
                _ => {
                    self.pos += 1;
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
            parts.push(WordPart::Lit(lit));
        }
        Ok(Word(parts))
    }

    /// The text up to the closing character (consumed), with nothing special in it ('...').
    fn until(&mut self, close: char) -> Result<String> {
        let start = self.pos;
        while let Some(ch) = self.peek() {
            self.pos += 1;
            if ch == close {
                return Ok(self.text(start, self.pos - 1));
            }
        }
        Err(ParseError::Incomplete)
    }

    /// ~ or ~user at the current position (a ~ followed by a name up to a / or the end of the
    /// word, or the } of ${...} in_braces), or None if it is just a ~.
    fn tilde(&mut self, assign_like: bool, in_braces: bool) -> Option<WordPart> {
        let mut end = self.pos + 1;
        while let Some(&ch) = self.chars.get(end) {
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
            end += 1;
        }
        let user = self.text(self.pos + 1, end);
        self.pos = end;
        Some(WordPart::Tilde(user))
    }

    /// The inside of "..." after the opening quote, up to and including the closing quote; or
    /// (heredoc) a here-document body up to the end of the text.  Inside, $ and ` are special
    /// and a backslash quotes only $ ` " \ and newline.
    fn dquoted(&mut self, heredoc: bool) -> Result<Vec<WordPart>> {
        let mut parts = Vec::new();
        let mut text = String::new();
        loop {
            let Some(ch) = self.peek() else {
                if heredoc {
                    break;
                }
                return Err(ParseError::Incomplete);
            };
            let part = match ch {
                '"' if !heredoc => {
                    self.pos += 1;
                    break;
                }
                '\\' => {
                    match self.peek_at(1) {
                        Some('\n') => self.pos += 2,
                        Some(next @ ('$' | '`' | '\\')) => {
                            text.push(next);
                            self.pos += 2;
                        }
                        Some('"') if !heredoc => {
                            text.push('"');
                            self.pos += 2;
                        }
                        _ => {
                            text.push('\\');
                            self.pos += 1;
                        }
                    }
                    continue;
                }
                '$' => self.dollar(true)?,
                '`' => self.backquote(true)?,
                _ => {
                    text.push(ch);
                    self.pos += 1;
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
        self.pos += 1;
        let param = |name: String| {
            WordPart::Param(Param {
                name,
                op: None,
                length: false,
                braces: false,
            })
        };
        let dollar_char = |ch: char| {
            is_name_char(ch)
                || matches!(
                    ch,
                    '(' | '{' | '\'' | '"' | '?' | '$' | '!' | '#' | '@' | '*' | '-'
                )
        };
        self.join(self.pos, dollar_char);
        Ok(match self.peek() {
            // $((cmd) ...) is a command substitution of a subshell, as in bash.
            Some('(') if self.op_at(1, |ch| ch == '(') == Some('(') => match self.try_arith()? {
                Some(expr) => WordPart::Arith(expr),
                None => self.command_subst()?,
            },
            Some('(') => self.command_subst()?,
            Some('{') => {
                self.pos += 1;
                self.brace_param(dquoted)?
            }
            Some('\'') if !dquoted => {
                self.pos += 1;
                WordPart::Quoted(self.ansi_c()?)
            }
            Some('"') if !dquoted => {
                self.pos += 1;
                WordPart::DQuoted(self.dquoted(false)?)
            }
            Some(ch) if is_name_start(ch) => {
                let start = self.pos;
                while self.join(self.pos, is_name_char).is_some_and(is_name_char) {
                    self.pos += 1;
                }
                param(self.text(start, self.pos))
            }
            Some(ch @ ('0'..='9' | '?' | '$' | '!' | '#' | '@' | '*' | '-')) => {
                self.pos += 1;
                param(ch.to_string())
            }
            _ => WordPart::Lit("$".to_string()),
        })
    }

    /// $( program ) from the (.
    fn command_subst(&mut self) -> Result<WordPart> {
        self.pos += 1;
        self.depth += 1;
        let program = self.program(Some(')'), &[]);
        self.depth -= 1;
        self.pos += 1;
        Ok(WordPart::CmdSubst(program?))
    }

    /// `(( expression ))` at a `((` (of `$((` or the `((` command), if it is one: None, with
    /// nothing consumed, if bash would read it as a subshell (an unmatched `)` before the
    /// `))`).
    fn try_arith(&mut self) -> Result<Option<Word>> {
        let (start, pending, bodies, continued, warnings) = (
            self.pos,
            self.pending.len(),
            self.bodies.len(),
            self.continued_at_end,
            self.warnings.len(),
        );
        let (rotations, moved_to_end) = (self.rotations.len(), self.moved_to_end);
        let squotes = self.arith_squotes;
        if self.not_arith.contains(&start) {
            return Ok(None);
        }
        self.pos += 2;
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
                // Forget here-documents met on the way: they are read again (and one the
                // text ran out in is waited for only if that reading runs out in it too).
                set_heredoc_wait(None);
                self.arith_squotes = squotes;
                self.at_boundary = false;
                self.arith_fell_back |= matches!(err, ParseError::Incomplete)
                    || self.continued_at_end
                    || self.moved_to_end;
                self.pos = start;
                self.pending.truncate(pending);
                self.bodies.truncate(bodies);
                self.continued_at_end = continued;
                self.warnings.truncate(warnings);
                // Put back the line continuations joins moved: read as commands, they may be
                // in quotes or a here-document, where they stay.
                let undo = self.rotations.split_off(rotations);
                if !undo.is_empty() {
                    self.not_arith.clear();
                }
                for (at, end) in undo.into_iter().rev() {
                    if self.line_at.get().0 > at {
                        self.line_at(at);
                    }
                    self.chars[at..=end].rotate_left(1);
                    if let Some(own) = &mut self.own_chars {
                        own[at..=end].rotate_left(1);
                    }
                }
                self.moved_to_end = moved_to_end;
                self.not_arith.insert(start);
                Ok(None)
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
                    self.pos += 1;
                    continue;
                }
                ')' if depth > 0 => {
                    depth -= 1;
                    text.push(ch);
                    self.pos += 1;
                    continue;
                }
                ')' if self.op_at(1, |ch| ch == ')') == Some(')') => {
                    self.pos += 2;
                    break false;
                }
                ')' if self.peek_at(1).is_none() => return Err(ParseError::Incomplete),
                ')' => return Err(syntax_near(")")),
                ';' if semicolon && depth == 0 => {
                    self.pos += 1;
                    break true;
                }
                // Quotes are removed, but what they quote stays quoted (a `)` or `;` in them
                // ends nothing).
                '"' => {
                    self.pos += 1;
                    WordPart::DQuoted(self.dquoted(false)?)
                }
                // As in "...": \$ \` \\ \" are the character; another backslash stays, with the
                // character after it (an escaped paren doesn't nest).  Either is a Quoted part
                // of its own, so Display can write it back.
                '\\' => match self.peek_at(1) {
                    Some('\n') => {
                        self.pos += 2;
                        continue;
                    }
                    Some(next @ ('$' | '`' | '\\' | '"')) => {
                        self.pos += 2;
                        WordPart::Quoted(next.to_string())
                    }
                    Some(next) => {
                        self.pos += 2;
                        WordPart::Quoted(format!("\\{next}"))
                    }
                    None => return Err(ParseError::Incomplete),
                },
                '$' => self.dollar(true)?,
                '`' => self.backquote(true)?,
                _ => {
                    if ch == '\'' {
                        self.arith_squotes += 1;
                    }
                    text.push(ch);
                    self.pos += 1;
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
        let bad = || ParseError::Syntax("bad substitution".to_string());
        // Everything up to the word is joined (see join).
        let any = |_| true;
        self.join(self.pos, any);
        // ${#x} is x's length, but ${#-word} ${#:+word} ${##pattern} ... are $# with an op
        // (${#-} and ${##} are lengths).
        let length = self.peek() == Some('#')
            && match self.op_at(1, any) {
                None | Some('}') => false,
                Some('-' | '=' | '?' | '+' | '#' | '%') => self.op_at(2, any) == Some('}'),
                Some(':') => false,
                Some(_) => true,
            };
        if length {
            self.pos += 1;
        }
        let start = self.pos;
        match self.peek() {
            None => return Err(ParseError::Incomplete),
            Some(ch) if is_name_start(ch) => {
                while self.join(self.pos, is_name_char).is_some_and(is_name_char) {
                    self.pos += 1;
                }
            }
            Some(ch) if ch.is_ascii_digit() => {
                let digit = |ch: char| ch.is_ascii_digit();
                while self.join(self.pos, digit).is_some_and(digit) {
                    self.pos += 1;
                }
            }
            Some('?' | '$' | '!' | '#' | '@' | '*' | '-') => self.pos += 1,
            Some(_) => return Err(bad()),
        }
        let name = self.text(start, self.pos);
        self.join(self.pos, any);
        let op = if self.peek() == Some('}') {
            None
        } else {
            let ops = [
                ":-", ":=", ":?", ":+", "-", "=", "?", "+", "##", "#", "%%", "%",
            ];
            let Some(op) = ops.into_iter().find(|op| self.looking_at_op(op)) else {
                return match self.peek() {
                    None => Err(ParseError::Incomplete),
                    Some(_) => Err(bad()),
                };
            };
            if length {
                return Err(bad());
            }
            self.pos += op.len();
            // In "${x-word}" the word follows "..." rules (in a pattern, quotes still quote).
            let dquoted = dquoted && !op.starts_with(['#', '%']);
            Some((op.to_string(), self.brace_word(dquoted)?))
        };
        if self.peek() != Some('}') {
            return Err(ParseError::Incomplete);
        }
        self.pos += 1;
        Ok(WordPart::Param(Param {
            name,
            op,
            length,
            braces: true,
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
                Some('\\') if self.peek_at(1) == Some('\n') => {
                    self.pos += 2;
                    continue;
                }
                Some('\\') => match self.peek_at(1) {
                    None => return Err(ParseError::Incomplete),
                    Some(ch) if !dquoted || matches!(ch, '$' | '`' | '"' | '\\' | '}') => {
                        self.pos += 2;
                        WordPart::Quoted(ch.to_string())
                    }
                    Some(_) => {
                        self.pos += 1;
                        lit.push('\\');
                        continue;
                    }
                },
                Some('\'') if !dquoted => {
                    self.pos += 1;
                    WordPart::Quoted(self.until('\'')?)
                }
                Some('"') => {
                    self.pos += 1;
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
                            self.pos += 1;
                            lit.push('~');
                            continue;
                        }
                    }
                }
                Some(ch) => {
                    lit.push(ch);
                    self.pos += 1;
                    continue;
                }
            };
            if !lit.is_empty() {
                parts.push(WordPart::Lit(std::mem::take(&mut lit)));
            }
            parts.push(part);
        }
        if !lit.is_empty() {
            parts.push(WordPart::Lit(lit));
        }
        Ok(Word(parts))
    }

    /// $'...' after the opening quote: the text with C escapes replaced.
    fn ansi_c(&mut self) -> Result<String> {
        let mut text = String::new();
        loop {
            let ch = self.peek().ok_or(ParseError::Incomplete)?;
            self.pos += 1;
            match ch {
                '\'' => {
                    // A NUL (\0, \x00) ends the string: what follows it is dropped (as bash; a
                    // C string can't hold it).
                    if let Some(end) = text.find('\0') {
                        text.truncate(end);
                    }
                    return Ok(text);
                }
                '\\' => {
                    let esc = self.peek().ok_or(ParseError::Incomplete)?;
                    self.pos += 1;
                    let digits = |parser: &mut Self, radix: u32, max: usize| {
                        let start = parser.pos;
                        while parser.pos - start < max
                            && parser.peek().is_some_and(|ch| ch.is_digit(radix))
                        {
                            parser.pos += 1;
                        }
                        u32::from_str_radix(&parser.text(start, parser.pos), radix).ok()
                    };
                    let value = match esc {
                        'a' => Some(7),
                        'b' => Some(8),
                        'e' | 'E' => Some(0x1b),
                        'f' => Some(0xc),
                        'n' => Some(10),
                        'r' => Some(13),
                        't' => Some(9),
                        'v' => Some(0xb),
                        '0'..='7' => {
                            self.pos -= 1;
                            digits(self, 8, 3)
                        }
                        'x' => digits(self, 16, 2),
                        'u' => digits(self, 16, 4),
                        'U' => digits(self, 16, 8),
                        // A control character: its low 5 bits (\c? is DEL), as bash and ksh.
                        'c' => {
                            let ch = self.peek().ok_or(ParseError::Incomplete)?;
                            self.pos += 1;
                            // \c\\ is control-backslash (both backslashes), as in bash.
                            if ch == '\\' && self.peek() == Some('\\') {
                                self.pos += 1;
                            }
                            Some(if ch == '?' { 0x7f } else { ch as u32 & 0x1f })
                        }
                        '\\' | '\'' | '"' | '?' => Some(esc as u32),
                        _ => {
                            text.push('\\');
                            Some(esc as u32)
                        }
                    };
                    match value.and_then(char::from_u32) {
                        Some(ch) => text.push(ch),
                        // \x with no digits: keep it as it was.
                        None => {
                            text.push('\\');
                            text.push(esc);
                        }
                    }
                }
                ch => text.push(ch),
            }
        }
    }

    /// `...` at the opening backquote: a backslash quotes only $ ` and \ (and " inside "..."),
    /// then the text is parsed as a program.
    fn backquote(&mut self, dquoted: bool) -> Result<WordPart> {
        let line = self.line_at(self.pos);
        self.pos += 1;
        let mut text = String::new();
        loop {
            match self.peek() {
                None => return Err(ParseError::Incomplete),
                Some('`') => break,
                Some('\\')
                    if matches!(self.peek_at(1), Some('$' | '`' | '\\'))
                        || dquoted && self.peek_at(1) == Some('"') =>
                {
                    text.push(self.peek_at(1).unwrap_or_default());
                    self.pos += 2;
                    continue;
                }
                Some(ch) => text.push(ch),
            }
            self.pos += 1;
        }
        self.pos += 1;
        // Its text is all there (the closing ` was found).
        let (program, _) = parse_lines(&text, self.aliases, line, true, &mut self.warnings);
        let program = program.map_err(|err| match err {
            ParseError::Incomplete => ParseError::Syntax("unexpected end of file in `...`".into()),
            err => err,
        })?;
        Ok(WordPart::CmdSubst(program))
    }

    /// A here-document's body ended at the end of the text (see parse_at): as bash, say so.
    fn heredoc_at_end(&mut self, heredoc: &PendingHereDoc) {
        self.warnings.push(format!(
            "here-document delimited by end-of-file (wanted `{}')",
            heredoc.delimiter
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
        set_heredoc_wait(Some(HereDocWait {
            delimiter: heredoc.delimiter.clone(),
            strip_tabs: heredoc.strip_tabs,
            quoted: heredoc.quoted,
            joined: joined.to_string(),
        }));
        ParseError::Incomplete
    }

    /// Read a here-document body (the lines after the newline, up to the delimiter line).
    fn heredoc_body(&mut self, heredoc: &PendingHereDoc) -> Result<Word> {
        let body_line = self.line_at(self.pos);
        let mut body = String::new();
        loop {
            if self.pos >= self.chars.len() {
                if self.whole {
                    self.heredoc_at_end(heredoc);
                    break;
                }
                return Err(self.wait_for(heredoc, ""));
            }
            let start = self.pos;
            while self.peek().is_some_and(|ch| ch != '\n') {
                self.pos += 1;
            }
            let mut line = self.text(start, self.pos);
            // Where in line its last physical line starts.
            let mut last_start = 0;
            let mut at_end = self.peek().is_none();
            if !at_end {
                self.pos += 1;
            }
            // In a body that is expanded, a backslash-newline joins lines before the delimiter
            // is looked for.
            while !heredoc.quoted
                && !at_end
                && line.chars().rev().take_while(|&ch| ch == '\\').count() % 2 == 1
            {
                line.pop();
                if self.pos >= self.chars.len() && !self.whole {
                    // The line it joins isn't read yet (`E\` is no delimiter by itself).
                    return Err(self.wait_for(heredoc, &line));
                }
                last_start = line.len();
                let start = self.pos;
                while self.peek().is_some_and(|ch| ch != '\n') {
                    self.pos += 1;
                }
                line.push_str(&self.text(start, self.pos));
                at_end = self.peek().is_none();
                if !at_end {
                    self.pos += 1;
                }
            }
            // The lines a partial last line goes on from (taken before the tabs are stripped:
            // last_start is a place in line as read).
            let joined = line[..last_start].to_string();
            if heredoc.strip_tabs {
                line = line.trim_start_matches('\t').to_string();
            }
            if line == heredoc.delimiter {
                break;
            }
            if at_end && !self.whole {
                return Err(self.wait_for(heredoc, &joined));
            }
            body.push_str(&line);
            body.push('\n');
            if at_end {
                self.heredoc_at_end(heredoc);
                break;
            }
        }
        if heredoc.quoted {
            return Ok(Word(vec![WordPart::Quoted(body)]));
        }
        // The body is complete, so an unfinished $( or ` in it is a syntax error.
        let mut parser = Parser::new(&body, self.aliases, body_line);
        let word = parser.dquoted(true).and_then(|parts| {
            let mut word = Word(vec![WordPart::DQuoted(parts)]);
            if !parser.pending.is_empty() {
                return Err(ParseError::Incomplete);
            }
            parser.fill_heredocs_word(&mut word)?;
            Ok(word)
        });
        // The body is all there: nothing in it waits for more.
        set_heredoc_wait(None);
        word.map_err(|err| match err {
            ParseError::Incomplete => {
                ParseError::Syntax("unexpected end of file in a here-document".into())
            }
            err => err,
        })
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
            WordPart::Param(Param {
                op: Some((_, word)),
                ..
            }) => self.fill_heredocs_word(word),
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
        CommandKind::ArithFor {
            init, cond, step, ..
        } => (&mut [], vec![init, cond, step], &mut []),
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
            part => out.push_str(&part.to_string()),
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
        assert!(matches!(error("echo ${a b}"), ParseError::Syntax(_)));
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

    fn line_by_line_with(script: &str, aliases: Aliases) -> usize {
        let mut lines = LineByLine::default();
        let mut text = String::new();
        let mut quick = 0;
        for line in script.split_inclusive('\n') {
            text.push_str(line);
            while !text.is_empty() {
                let more = lines.still_incomplete(&text, aliases);
                let full = parse_first(&text, aliases, 1, false);
                if more {
                    assert!(
                        matches!(full, Err(ParseError::Incomplete)),
                        "{script:?}: LineByLine said {text:?} needs more, the parse: {full:?}"
                    );
                    quick += 1;
                    break;
                }
                lines.parsed(&text, matches!(full, Err(ParseError::Incomplete)));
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
        for _ in 0..150 {
            let mut out = String::new();
            let mut open: Vec<&str> = Vec::new();
            for _ in 0..40 {
                let pick = rand(30);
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
                let script = body.split("\n## ").next().unwrap_or_default();
                quick += line_by_line(&format!("{script}\n"));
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
            _ => None,
        };
        let script = "if true; then\n  echo a\n  nothing\n  two\n  begin\n    echo b\n  end\n  echo c\nend\necho after\nbegin\necho x; end\n";
        assert!(line_by_line_with(script, &aliases) > 3);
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
        assert!(matches!(
            parse_first("(( <<'E' \n", &|_| None, 1, false),
            Err(ParseError::Incomplete)
        ));
        assert_eq!(heredoc_wait(), None);
        assert!(parse_first("(( <<'E' \nx )) ; echo hi\n", &|_| None, 1, false).is_ok());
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
}
