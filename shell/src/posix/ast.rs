//! The parsed form of shell commands (POSIX XCU 2.9 and 2.10).  Display prints a command back as
//! shell text that parses to the same tree (used for job names and the parser tests).

use std::fmt::{self, Display, Formatter, Write};
use std::rc::Rc;

/// Commands separated by `;`, `&` or newlines.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Program(pub Vec<ListItem>);

/// An and-or list, run in the background if it ended with `&`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ListItem {
    pub(crate) and_or: AndOr,
    pub background: bool,
}

/// Pipelines joined by `&&` and `||` (which have equal precedence, left to right).
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct AndOr {
    pub(crate) first: Pipeline,
    pub(crate) rest: Vec<(AndOrOp, Pipeline)>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum AndOrOp {
    And,
    Or,
}

/// Commands joined by `|`, optionally negated with `!`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Pipeline {
    pub(crate) bang: bool,
    pub(crate) commands: Vec<Command>,
}

/// One command with its redirections.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Command {
    pub(crate) kind: CommandKind,
    pub(crate) redirects: Vec<Redirect>,
    /// The line it starts on, counted in its script (see parse::parse_at).
    pub(crate) line: usize,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum CommandKind {
    /// Assignments, then the command name and arguments (either part may be empty).
    Simple {
        assigns: Vec<Assign>,
        words: Vec<Word>,
    },
    /// `( program )`
    Subshell(Program),
    /// `{ program; }`, run in this shell.
    Group(Program),
    /// `if cond; then body; elif cond; then body; else body; fi`: the if and elif branches in
    /// order, then the else body.
    If {
        branches: Vec<(Program, Program)>,
        otherwise: Option<Program>,
    },
    /// `while cond; do body; done`, or with until set `until cond; do body; done`.
    Loop {
        until: bool,
        cond: Program,
        body: Program,
    },
    /// `for name in words; do body; done`; words is None for `for name; do` (the positional
    /// parameters).
    For {
        name: String,
        words: Option<Vec<Word>>,
        body: Program,
    },
    /// `case word in pattern|pattern) body;; ... esac`
    Case { word: Word, arms: Vec<CaseArm> },
    /// `(( expression ))` (bash): status 0 if the expression is not 0.
    Arith(Word),
    /// `name() compound-command`: define a function (its body has the redirections written
    /// after it).
    FuncDef { name: String, body: Rc<Command> },
    /// `for (( init; cond; step )); do body; done` (bash).
    ArithFor {
        init: Word,
        cond: Word,
        step: Word,
        body: Program,
    },
}

/// One `pattern|pattern) body;;` of a case command.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct CaseArm {
    pub(crate) patterns: Vec<Word>,
    pub(crate) body: Program,
    pub(crate) end: CaseEnd,
}

/// What ends a case arm, and so what follows its body.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum CaseEnd {
    /// `;;` (or esac): the case is done.
    Break,
    /// `;&` (POSIX 2024): the next arm's body runs too.
    FallThrough,
    /// `;;&` (bash): the next arms' patterns are tried.
    Continue,
}

impl CommandKind {
    /// The programs a compound command contains, in order.
    pub(crate) fn programs_mut(&mut self) -> Vec<&mut Program> {
        match self {
            CommandKind::Simple { .. } => Vec::new(),
            CommandKind::Subshell(program) | CommandKind::Group(program) => vec![program],
            CommandKind::If {
                branches,
                otherwise,
            } => branches
                .iter_mut()
                .flat_map(|(cond, body)| [cond, body])
                .chain(otherwise.as_mut())
                .collect(),
            CommandKind::Loop { cond, body, .. } => vec![cond, body],
            CommandKind::For { body, .. } | CommandKind::ArithFor { body, .. } => vec![body],
            // A function body is its own command (see parse's fill_heredocs_command).
            CommandKind::Arith(_) | CommandKind::FuncDef { .. } => Vec::new(),
            CommandKind::Case { arms, .. } => arms.iter_mut().map(|arm| &mut arm.body).collect(),
        }
    }
}

/// NAME=value
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Assign {
    pub(crate) name: String,
    pub(crate) value: Word,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Redirect {
    /// The fd to redirect (the IO number), or None for the operator's default.
    pub(crate) fd: Option<i32>,
    pub(crate) op: RedirOp,
    pub(crate) target: Word,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum RedirOp {
    /// `<`
    In,
    /// `>`
    Out,
    /// `>|`
    Clobber,
    /// `>>`
    Append,
    /// `<>`
    InOut,
    /// `<&`
    DupIn,
    /// `>&`
    DupOut,
    /// `&>` (stdout and stderr, a bash extension)
    OutErr,
    /// `&>>`
    AppendOutErr,
    /// `<<<` (a bash extension: the word and a newline)
    HereString,
    /// `<<` here-document; the target is the body.
    HereDoc,
    /// `<<-` here-document with leading tabs removed; the target is the body.
    HereDocTabs,
}

impl RedirOp {
    /// The fd the operator redirects when no IO number is given.
    pub(crate) fn default_fd(self) -> i32 {
        match self {
            RedirOp::In
            | RedirOp::InOut
            | RedirOp::DupIn
            | RedirOp::HereString
            | RedirOp::HereDoc
            | RedirOp::HereDocTabs => 0,
            _ => 1,
        }
    }

    fn text(self) -> &'static str {
        match self {
            RedirOp::In => "<",
            RedirOp::Out => ">",
            RedirOp::Clobber => ">|",
            RedirOp::Append => ">>",
            RedirOp::InOut => "<>",
            RedirOp::DupIn => "<&",
            RedirOp::DupOut => ">&",
            RedirOp::OutErr => "&>",
            RedirOp::AppendOutErr => "&>>",
            RedirOp::HereString => "<<<",
            RedirOp::HereDoc => "<<",
            RedirOp::HereDocTabs => "<<-",
        }
    }
}

/// A word: its parts, which keep how each was quoted.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(crate) struct Word(pub Vec<WordPart>);

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum WordPart {
    /// Unquoted text: subject to field splitting (no) and globbing (yes).
    Lit(String),
    /// Quoted text ('...', $'...', a backslash-escaped character, or text inside "..."): used
    /// as it is.
    Quoted(String),
    /// "...": the parts inside are not split or globbed.
    DQuoted(Vec<WordPart>),
    /// $name, ${name}, ${name<op>word}, $1, $?, ...  (Boxed: it is the largest part, and most
    /// parts are text.)
    Param(Box<Param>),
    /// $(...) or `...`
    CmdSubst(Program),
    /// $((...)): the expression, with its parameter expansions and command substitutions (as in
    /// "...", but a `"` is removed).
    Arith(Word),
    /// ~ or ~user at the start of a word (or after = and : in an assignment).
    Tilde(String),
    /// A ${...} the shell doesn't know (${x//a/b}): its text, a "bad substitution" error when
    /// it is expanded.
    BadSubst(String),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Param {
    pub(crate) name: String,
    /// The operator and word of ${name<op>word}: one of - = ? + (each also with :), # ## % %%.
    pub(crate) op: Option<(String, Word)>,
    /// ${#name}
    pub(crate) length: bool,
    /// Written with braces (only matters for Display).
    pub(crate) braces: bool,
}

impl Word {
    /// The word's text if it is all unquoted literal text.
    pub(crate) fn as_literal(&self) -> Option<&str> {
        match self.0.as_slice() {
            [WordPart::Lit(text)] => Some(text),
            _ => None,
        }
    }
}

fn join<T: Display>(f: &mut Formatter<'_>, items: &[T], sep: &str) -> fmt::Result {
    for (i, item) in items.iter().enumerate() {
        if i > 0 {
            f.write_str(sep)?;
        }
        write!(f, "{item}")?;
    }
    Ok(())
}

impl Display for Program {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        for (i, item) in self.0.iter().enumerate() {
            if i > 0 {
                f.write_str(" ")?;
            }
            write!(f, "{}", item.and_or)?;
            if item.background {
                f.write_str(" &")?;
            } else if i + 1 < self.0.len() {
                f.write_str(";")?;
            }
        }
        Ok(())
    }
}

impl Display for AndOr {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.first)?;
        for (op, pipeline) in &self.rest {
            let op = if *op == AndOrOp::And { "&&" } else { "||" };
            write!(f, " {op} {pipeline}")?;
        }
        Ok(())
    }
}

impl Display for Pipeline {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        if self.bang {
            f.write_str("! ")?;
        }
        join(f, &self.commands, " | ")
    }
}

impl Display for Command {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        // Writing a deep command recurses as deep: an error (see try_text) near the stack's end.
        if crate::stack::low() {
            return Err(fmt::Error);
        }
        let mut sep = "";
        match &self.kind {
            CommandKind::Simple { assigns, words } => {
                for assign in assigns {
                    write!(f, "{sep}{}={}", assign.name, assign.value)?;
                    sep = " ";
                }
                for word in words {
                    write!(f, "{sep}{word}")?;
                    sep = " ";
                }
            }
            CommandKind::Subshell(program) => {
                // ( (a) ) needs the space, or it would be read as ((...)).
                let text = text(program)?;
                let space = if text.starts_with('(') { " " } else { "" };
                write!(f, "({space}{text})")?;
                sep = " ";
            }
            kind => {
                write_compound(f, kind)?;
                sep = " ";
            }
        }
        for redirect in &self.redirects {
            write!(f, "{sep}{redirect}")?;
            sep = " ";
        }
        Ok(())
    }
}

/// A list inside a compound command, with the `;` it needs before a reserved word (none after
/// `&`).
struct List<'a>(&'a Program);

impl Display for List<'_> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)?;
        match self.0.0.last() {
            Some(item) if item.background => Ok(()),
            _ => f.write_str(";"),
        }
    }
}

fn write_compound(f: &mut Formatter<'_>, kind: &CommandKind) -> fmt::Result {
    match kind {
        CommandKind::Group(program) => write!(f, "{{ {} }}", List(program)),
        CommandKind::If {
            branches,
            otherwise,
        } => {
            for (i, (cond, body)) in branches.iter().enumerate() {
                let word = if i == 0 { "if" } else { " elif" };
                write!(f, "{word} {} then {}", List(cond), List(body))?;
            }
            if let Some(body) = otherwise {
                write!(f, " else {}", List(body))?;
            }
            f.write_str(" fi")
        }
        CommandKind::Loop { until, cond, body } => {
            let word = if *until { "until" } else { "while" };
            write!(f, "{word} {} do {} done", List(cond), List(body))
        }
        CommandKind::For { name, words, body } => {
            write!(f, "for {name}")?;
            if let Some(words) = words {
                f.write_str(" in")?;
                for word in words {
                    write!(f, " {word}")?;
                }
            }
            write!(f, "; do {} done", List(body))
        }
        CommandKind::FuncDef { name, body } => write!(f, "{name}() {body}"),
        CommandKind::Arith(expr) => {
            f.write_str("((")?;
            write_arith(f, expr)?;
            f.write_str("))")
        }
        CommandKind::ArithFor {
            init,
            cond,
            step,
            body,
        } => {
            // Each expression keeps its own blanks.
            f.write_str("for ((")?;
            write_arith(f, init)?;
            f.write_str(";")?;
            write_arith(f, cond)?;
            f.write_str(";")?;
            write_arith(f, step)?;
            write!(f, ")); do {} done", List(body))
        }
        CommandKind::Case { word, arms } => {
            write!(f, "case {word} in")?;
            for arm in arms {
                // A bare esac first would end the case: (esac) keeps it a pattern.
                let esac = match arm.patterns.first() {
                    Some(pattern) => text(pattern)? == "esac",
                    None => false,
                };
                f.write_str(if esac { " (" } else { " " })?;
                join(f, &arm.patterns, "|")?;
                f.write_str(")")?;
                if !arm.body.0.is_empty() {
                    write!(f, " {}", arm.body)?;
                }
                f.write_str(match arm.end {
                    CaseEnd::Break => ";;",
                    CaseEnd::FallThrough => ";&",
                    CaseEnd::Continue => ";;&",
                })?;
            }
            f.write_str(" esac")
        }
        CommandKind::Simple { .. } | CommandKind::Subshell(_) => Ok(()),
    }
}

impl Display for Redirect {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        if let Some(fd) = self.fd {
            write!(f, "{fd}")?;
        }
        match self.op {
            // The body is not part of the command line (see function_text).  A body that is
            // all quoted text came from a quoted delimiter.
            RedirOp::HereDoc | RedirOp::HereDocTabs if heredoc_quoted(&self.target) => {
                write!(
                    f,
                    "{}'{}'",
                    self.op.text(),
                    heredoc_delimiter(&self.target)?
                )
            }
            RedirOp::HereDoc | RedirOp::HereDocTabs => {
                write!(f, "{}{}", self.op.text(), heredoc_delimiter(&self.target)?)
            }
            _ => write!(f, "{}{}", self.op.text(), self.target),
        }
    }
}

/// Is a here-document's body literal text (its delimiter was quoted)?
fn heredoc_quoted(body: &Word) -> bool {
    !body.0.is_empty()
        && body
            .0
            .iter()
            .all(|part| matches!(part, WordPart::Quoted(_)))
}

/// A here-document's body as written between its lines: literal text as it is; in an unquoted
/// one, `$`, `` ` `` and `\` that were quoted get their backslash back.
fn heredoc_text(body: &Word) -> Result<String, fmt::Error> {
    let quoted = heredoc_quoted(body);
    // An unquoted body is kept as one "..." part.
    let parts = match body.0.as_slice() {
        [WordPart::DQuoted(parts)] => parts.as_slice(),
        parts => parts,
    };
    let mut text = String::new();
    for part in parts {
        match part {
            WordPart::Lit(lit) => text.push_str(lit),
            WordPart::Quoted(lit) if quoted => text.push_str(lit),
            WordPart::Quoted(lit) => {
                for ch in lit.chars() {
                    if matches!(ch, '$' | '`' | '\\') {
                        text.push('\\');
                    }
                    text.push(ch);
                }
            }
            // Its word is read as in "..." (see write_param).
            WordPart::Param(param) => write!(text, "{}", InDquotes(param))?,
            part => write!(text, "{part}")?,
        }
    }
    Ok(text)
}

/// A parameter expansion as written in "..." or a here-document's body.
struct InDquotes<'a>(&'a Param);

impl Display for InDquotes<'_> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        write_param(f, self.0, true)
    }
}

/// The here-document bodies of a program's commands, in order (see heredoc_bodies).
fn program_heredoc_bodies<'a>(program: &'a Program, out: &mut Vec<&'a Word>) -> fmt::Result {
    for item in &program.0 {
        let pipelines =
            std::iter::once(&item.and_or.first).chain(item.and_or.rest.iter().map(|(_, p)| p));
        for pipeline in pipelines {
            for command in &pipeline.commands {
                heredoc_bodies(command, out)?;
            }
        }
    }
    Ok(())
}

/// A delimiter for a here-document that no line of its body is: EOF, else EOF1, EOF2...
fn heredoc_delimiter(body: &Word) -> Result<String, fmt::Error> {
    let text = heredoc_text(body)?;
    let mut delimiter = "EOF".to_string();
    let mut n = 0;
    while text.lines().any(|line| line == delimiter) {
        n += 1;
        delimiter = format!("EOF{n}");
    }
    Ok(delimiter)
}

/// The lines that follow a command line with these here-documents: each body and its
/// delimiter (each line after a newline).
fn heredoc_lines(bodies: &[&Word]) -> Result<String, fmt::Error> {
    let mut text = String::new();
    for body in bodies {
        text.push('\n');
        text.push_str(&heredoc_text(body)?);
        if !text.ends_with('\n') {
            text.push('\n');
        }
        text.push_str(&heredoc_delimiter(body)?);
    }
    Ok(text)
}

/// The here-document bodies of a command, in the order Display writes their `<<` (inner
/// commands before the command's own redirections).  Those inside `$(...)` are left out.
fn heredoc_bodies<'a>(command: &'a Command, out: &mut Vec<&'a Word>) -> fmt::Result {
    if crate::stack::low() {
        return Err(fmt::Error);
    }
    let program = program_heredoc_bodies;
    match &command.kind {
        CommandKind::Simple { .. } | CommandKind::Arith(_) => {}
        CommandKind::Subshell(body) | CommandKind::Group(body) => program(body, out)?,
        CommandKind::If {
            branches,
            otherwise,
        } => {
            for (cond, body) in branches {
                program(cond, out)?;
                program(body, out)?;
            }
            if let Some(body) = otherwise {
                program(body, out)?;
            }
        }
        CommandKind::Loop { cond, body, .. } => {
            program(cond, out)?;
            program(body, out)?;
        }
        CommandKind::For { body, .. } | CommandKind::ArithFor { body, .. } => program(body, out)?,
        CommandKind::Case { arms, .. } => {
            for arm in arms {
                program(&arm.body, out)?;
            }
        }
        CommandKind::FuncDef { body, .. } => heredoc_bodies(body, out)?,
    }
    for redirect in &command.redirects {
        if matches!(redirect.op, RedirOp::HereDoc | RedirOp::HereDocTabs) {
            out.push(&redirect.target);
        }
    }
    Ok(())
}

/// A function's definition as shell text that reads back (for `type`): the definition, then
/// its here-document bodies on the lines after it.  None if the stack ran low writing it.
pub(crate) fn function_text(name: &str, body: &Command) -> Option<String> {
    let mut bodies = Vec::new();
    heredoc_bodies(body, &mut bodies).ok()?;
    let mut text = format!("{name}() ");
    write!(text, "{body}").ok()?;
    text.push_str(&heredoc_lines(&bodies).ok()?);
    Some(text)
}

/// Display text that can fail: None if the stack ran low writing it (a deeply nested
/// command; to_string() would panic).
pub(crate) fn try_text<T: Display + ?Sized>(value: &T) -> Option<String> {
    text(value).ok()
}

fn text<T: Display + ?Sized>(value: &T) -> Result<String, fmt::Error> {
    let mut text = String::new();
    write!(text, "{value}")?;
    Ok(text)
}

impl Display for Word {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        // ${x:-${x:-...}} nests without commands.
        if crate::stack::low() {
            return Err(fmt::Error);
        }
        // Quoted parts next to each other are written as one ('it'\''s', not 'it''\''''s').
        let mut quoted = String::new();
        for part in &self.0 {
            if let WordPart::Quoted(text) = part {
                quoted.push_str(text);
                continue;
            }
            if !quoted.is_empty() {
                single_quote(f, &std::mem::take(&mut quoted))?;
            }
            write!(f, "{part}")?;
        }
        if !quoted.is_empty() {
            single_quote(f, &quoted)?;
        }
        Ok(())
    }
}

/// Write text in single quotes ('it'\''s').
/// The parts of a "..." word, or of an arithmetic expression, without the quotes.
fn write_dquoted(f: &mut Formatter<'_>, parts: &[WordPart]) -> fmt::Result {
    for part in parts {
        match part {
            WordPart::Quoted(text) => {
                for ch in text.chars() {
                    if matches!(ch, '$' | '`' | '"' | '\\') {
                        f.write_str("\\")?;
                    }
                    write!(f, "{ch}")?;
                }
            }
            WordPart::Param(param) => write_param(f, param, true)?,
            part => write!(f, "{part}")?,
        }
    }
    Ok(())
}

/// A parameter expansion.  in_dquotes: it is in "...", where the word of a `-` `=` `?` `+`
/// operator is read as in "..." too (a `'` there is itself), so its quoted characters are
/// written with backslashes (`}` too, or it would end it), not in single quotes.
fn write_param(f: &mut Formatter<'_>, param: &Param, in_dquotes: bool) -> fmt::Result {
    if !param.braces {
        return write!(f, "${}", param.name);
    }
    let length = if param.length { "#" } else { "" };
    write!(f, "${{{length}{}", param.name)?;
    if let Some((op, word)) = &param.op {
        f.write_str(op)?;
        if in_dquotes && !op.starts_with(['#', '%']) {
            for part in &word.0 {
                match part {
                    WordPart::Quoted(text) => {
                        for ch in text.chars() {
                            if matches!(ch, '$' | '`' | '"' | '\\' | '}') {
                                f.write_str("\\")?;
                            }
                            write!(f, "{ch}")?;
                        }
                    }
                    WordPart::Param(param) => write_param(f, param, true)?,
                    part => write!(f, "{part}")?,
                }
            }
        } else {
            write!(f, "{word}")?;
        }
    }
    f.write_str("}")
}

/// An arithmetic expression, as it was written: its text (Lit) as it is, an escaped character
/// (Quoted: `$`, `` ` ``, `\`, `"` alone, or a backslash and the character) with its backslash.
fn write_arith(f: &mut Formatter<'_>, expr: &Word) -> fmt::Result {
    for part in &expr.0 {
        match part {
            WordPart::Lit(text) => f.write_str(text)?,
            WordPart::Quoted(text) if text.starts_with('\\') && text.chars().count() == 2 => {
                f.write_str(text)?
            }
            WordPart::Quoted(text) => {
                for ch in text.chars() {
                    write!(f, "\\{ch}")?;
                }
            }
            part => write!(f, "{part}")?,
        }
    }
    Ok(())
}

fn single_quote(f: &mut Formatter<'_>, text: &str) -> fmt::Result {
    write!(f, "'{}'", text.replace('\'', r"'\''"))
}

impl Display for WordPart {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        match self {
            WordPart::Lit(text) => f.write_str(text),
            WordPart::Quoted(text) => single_quote(f, text),
            WordPart::DQuoted(parts) => {
                f.write_str("\"")?;
                write_dquoted(f, parts)?;
                f.write_str("\"")
            }
            WordPart::Param(param) => write_param(f, param, false),
            WordPart::CmdSubst(program) => {
                // $( (sub)) needs the space, or it would be read as $((...)).
                let text = text(program)?;
                let space = if text.starts_with('(') { " " } else { "" };
                // Its here-documents' bodies go inside, before the ).
                let mut bodies = Vec::new();
                program_heredoc_bodies(program, &mut bodies)?;
                if bodies.is_empty() {
                    write!(f, "$({space}{text})")
                } else {
                    write!(f, "$({space}{text}{}\n)", heredoc_lines(&bodies)?)
                }
            }
            WordPart::Arith(expr) => {
                f.write_str("$((")?;
                write_arith(f, expr)?;
                f.write_str("))")
            }
            WordPart::Tilde(user) => write!(f, "~{user}"),
            WordPart::BadSubst(text) => f.write_str(text),
        }
    }
}
