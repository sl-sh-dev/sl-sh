//! The parsed form of shell commands (POSIX XCU 2.9 and 2.10).  Display prints a command back as
//! shell text that parses to the same tree (used for job names and the parser tests).

use std::fmt::{self, Display, Formatter};

/// Commands separated by `;`, `&` or newlines.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Program(pub Vec<ListItem>);

/// An and-or list, run in the background if it ended with `&`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ListItem {
    pub and_or: AndOr,
    pub background: bool,
}

/// Pipelines joined by `&&` and `||` (which have equal precedence, left to right).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AndOr {
    pub first: Pipeline,
    pub rest: Vec<(AndOrOp, Pipeline)>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum AndOrOp {
    And,
    Or,
}

/// Commands joined by `|`, optionally negated with `!`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Pipeline {
    pub bang: bool,
    pub commands: Vec<Command>,
}

/// One command with its redirections.  text is the command as typed (for job names).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Command {
    pub kind: CommandKind,
    pub redirects: Vec<Redirect>,
    pub text: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CommandKind {
    /// Assignments, then the command name and arguments (either part may be empty).
    Simple {
        assigns: Vec<Assign>,
        words: Vec<Word>,
    },
    /// `( program )`
    Subshell(Program),
}

/// NAME=value
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Assign {
    pub name: String,
    pub value: Word,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Redirect {
    /// The fd to redirect (the IO number), or None for the operator's default.
    pub fd: Option<i32>,
    pub op: RedirOp,
    pub target: Word,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RedirOp {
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
    pub fn default_fd(self) -> i32 {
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
pub struct Word(pub Vec<WordPart>);

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum WordPart {
    /// Unquoted text: subject to field splitting (no) and globbing (yes).
    Lit(String),
    /// Quoted text ('...', $'...', a backslash-escaped character, or text inside "..."): used
    /// as it is.
    Quoted(String),
    /// "...": the parts inside are not split or globbed.
    DQuoted(Vec<WordPart>),
    /// $name, ${name}, ${name<op>word}, $1, $?, ...
    Param(Param),
    /// $(...) or `...`
    CmdSubst(Program),
    /// $((...)): the expression text.
    Arith(String),
    /// ~ or ~user at the start of a word (or after = and : in an assignment).
    Tilde(String),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Param {
    pub name: String,
    /// The operator and word of ${name<op>word}: one of - = ? + (each also with :), # ## % %%.
    pub op: Option<(String, Word)>,
    /// ${#name}
    pub length: bool,
    /// Written with braces (only matters for Display).
    pub braces: bool,
}

impl Word {
    /// The word's text if it is all unquoted literal text.
    pub fn as_literal(&self) -> Option<&str> {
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
                write!(f, "({program})")?;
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

impl Display for Redirect {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        if let Some(fd) = self.fd {
            write!(f, "{fd}")?;
        }
        match self.op {
            // The body is not part of the command line.
            RedirOp::HereDoc | RedirOp::HereDocTabs => write!(f, "{}EOF", self.op.text()),
            _ => write!(f, "{}{}", self.op.text(), self.target),
        }
    }
}

impl Display for Word {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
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
                        part => write!(f, "{part}")?,
                    }
                }
                f.write_str("\"")
            }
            WordPart::Param(param) => {
                if !param.braces {
                    return write!(f, "${}", param.name);
                }
                let length = if param.length { "#" } else { "" };
                write!(f, "${{{length}{}", param.name)?;
                if let Some((op, word)) = &param.op {
                    write!(f, "{op}{word}")?;
                }
                f.write_str("}")
            }
            WordPart::CmdSubst(program) => {
                // $( (sub)) needs the space, or it would be read as $((...)).
                let text = program.to_string();
                let space = if text.starts_with('(') { " " } else { "" };
                write!(f, "$({space}{text})")
            }
            WordPart::Arith(expr) => write!(f, "$(({expr}))"),
            WordPart::Tilde(user) => write!(f, "~{user}"),
        }
    }
}
