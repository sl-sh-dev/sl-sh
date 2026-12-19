use crate::mode;
use sl_liner::{Buffer, DefaultEditorRules, EditorRules, NewlineRule, WordDivideRule};

// Like the liner default but make '(' and ')' their own words for cleaner completions.
// Words are split on any whitespace (a newline of a multi-line buffer, a tab),
// a backslash escapes a space or paren (not a newline or tab).
fn get_liner_words(buf: &Buffer) -> Vec<(usize, usize)> {
    let mut res = Vec::new();

    let mut word_start = None;
    let mut escaped = false;

    for (i, g) in buf.range_graphemes_all().enumerate() {
        let is_space = !g.is_empty() && g.chars().all(char::is_whitespace);
        let is_paren = (g == "(" || g == ")") && !escaped;
        if (is_space && !(escaped && g == " ")) || is_paren {
            if let Some(start) = word_start.take() {
                res.push((start, i));
            }
            if is_paren {
                res.push((i, i + 1));
            }
        } else if word_start.is_none() {
            word_start = Some(i);
        }
        escaped = g == "\\" && !escaped;
    }

    if let Some(start) = word_start {
        res.push((start, buf.num_graphemes()));
    }

    res
}

pub struct NewlineForBackSlashAndSlShSyntaxRule {}

/// Enter runs the buffer when it is complete (balanced Lisp, or a complete shell command; see
/// mode::input_complete), otherwise it inserts a newline.
impl NewlineRule for NewlineForBackSlashAndSlShSyntaxRule {
    fn evaluate_on_newline(&self, buf: &Buffer) -> bool {
        mode::input_complete(buf.range_graphemes_all().slice())
    }
}

/// POSIX first (see make_posix_editor_rules): Enter runs the buffer when it is a complete shell
/// command, `(` included (a subshell, not Lisp).
pub struct PosixNewlineRule {}

impl NewlineRule for PosixNewlineRule {
    fn evaluate_on_newline(&self, buf: &Buffer) -> bool {
        let text = buf.range_graphemes_all().slice();
        // Trailing blanks matter ("ls \ " is complete).
        text.trim().is_empty()
            || crate::mode::shell_completeness(text.trim_start())
                != shell::posix::Completeness::Incomplete
    }
}

pub struct LinerWordDividerRule {}

impl WordDivideRule for LinerWordDividerRule {
    fn divide_words(&self, buf: &Buffer) -> Vec<(usize, usize)> {
        get_liner_words(buf)
    }
}

pub fn make_editor_rules() -> Box<dyn EditorRules> {
    let editor_rules = DefaultEditorRules::custom(
        LinerWordDividerRule {},
        NewlineForBackSlashAndSlShSyntaxRule {},
    );
    Box::new(editor_rules)
}

/// The editor rules of POSIX-first mode: Enter goes by shell syntax only.
pub fn make_posix_editor_rules() -> Box<dyn EditorRules> {
    Box::new(DefaultEditorRules::custom(
        LinerWordDividerRule {},
        PosixNewlineRule {},
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn words(s: &str) -> Vec<String> {
        let buf = Buffer::from(s);
        get_liner_words(&buf)
            .into_iter()
            .map(|(a, b)| buf.range(a, b).to_string())
            .collect()
    }

    #[test]
    fn liner_words() {
        assert_eq!(words("(ls -l)"), ["(", "ls", "-l", ")"]);
        assert_eq!(words("  a  b "), ["a", "b"]);
        // Any whitespace splits, the lines of a multi-line buffer.
        assert_eq!(words("(if x\n\tfoo)"), ["(", "if", "x", "foo", ")"]);
        assert_eq!(words("a\r\nb"), ["a", "b"]);
        // A backslash escapes a space or paren.
        assert_eq!(words("cd my\\ dir"), ["cd", "my\\ dir"]);
        assert_eq!(words("\\ a"), ["\\ a"]);
        assert_eq!(words("f\\(x"), ["f\\(x"]);
        // But not a newline (line continuation) or a tab.
        assert_eq!(words("ls \\\nfoo"), ["ls", "\\", "foo"]);
        assert_eq!(words("a\\\tb"), ["a\\", "b"]);
        // An escaped backslash does not escape.
        assert_eq!(words("a\\\\ b"), ["a\\\\", "b"]);
        assert!(words("").is_empty());
    }
}
