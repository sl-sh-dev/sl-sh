use sl_liner::{
    Buffer, DefaultEditorRules, EditorRules, NewlineRule, WordDivideRule,
    last_non_ws_char_was_not_backslash,
};

/// ensures all provided delimiters are balanced for a lisp sexp.
fn check_balanced_delimiters_lisp(input: &str) -> bool {
    let mut parens: i32 = 0;
    let mut brackets: i32 = 0;
    let mut braces: i32 = 0;
    let mut double_quote = false;
    let mut escape = false;
    // TODO, should probably handle multiline comments #|...|#, docstrings #!...!# and string literals #"X...X"
    for ch in input.chars() {
        if escape {
            escape = false;
            continue;
        }
        if double_quote && ch == '"' {
            double_quote = false;
            continue;
        }
        if double_quote && ch != '\\' {
            continue;
        }
        match ch {
            '(' => parens += 1,
            ')' => parens -= 1,
            '[' => brackets += 1,
            ']' => brackets -= 1,
            '{' => braces += 1,
            '}' => braces -= 1,
            '"' => double_quote = true,
            '\\' => escape = true,
            _ => {}
        }
    }

    parens <= 0 && brackets <= 0 && braces <= 0 && !double_quote
}

/// ensures all provided delimiters are balanced for a shell line.
fn check_balanced_delimiters_shell(input: &str) -> bool {
    let mut parens: i32 = 0;
    let mut braces: i32 = 0;
    let mut single_quote = false;
    let mut double_quote = false;
    let mut escape = false;
    for ch in input.chars() {
        if escape {
            escape = false;
            continue;
        }
        if double_quote && ch == '"' {
            double_quote = false;
            continue;
        }
        if single_quote && ch == '\'' {
            single_quote = false;
            continue;
        }
        if double_quote || single_quote {
            continue;
        }
        match ch {
            '(' => parens += 1,
            ')' => parens -= 1,
            '{' => braces += 1,
            '}' => braces -= 1,
            '"' => double_quote = true,
            '\'' => single_quote = true,
            '\\' => escape = true,
            _ => {}
        }
    }

    parens <= 0 && braces <= 0 && !single_quote && !double_quote
}

/// If first non-whitespace char is '(' assume this is an sexp.
fn is_sexp(input: &str) -> bool {
    for ch in input.chars() {
        if ch.is_whitespace() {
            continue;
        }
        return ch == '(';
    }
    false
}
/// ensures all provided delimiters are balanced.
fn check_balanced_delimiters(input: &str) -> bool {
    if is_sexp(input) {
        check_balanced_delimiters_lisp(input)
    } else {
        check_balanced_delimiters_shell(input)
    }
}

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

impl NewlineRule for NewlineForBackSlashAndSlShSyntaxRule {
    fn evaluate_on_newline(&self, buf: &Buffer) -> bool {
        last_non_ws_char_was_not_backslash(buf)
            && check_balanced_delimiters(buf.range_graphemes_all().slice())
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
