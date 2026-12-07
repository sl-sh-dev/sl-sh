//! A quick scan of shell text that says whether it is a complete command, without parsing or
//! running anything.  The editor uses it to decide whether Enter runs the line, and slosh uses
//! it to decide where a command read from a pipe ends.
//!
//! This is a stand-in until the POSIX parser exists (it will report `Incomplete` itself).  It
//! knows quoting (`'...'`, `"..."`, `$'...'`, backslash), command substitution (`$(...)`,
//! backquotes), `${...}`, subshells, comments, and lines that end with `|`, `&&` or `||`.

/// Whether shell text is a complete command.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Completeness {
    /// The text can run as it is.
    Complete,
    /// More text is needed: an open quote or parenthesis, a line continuation, or a trailing
    /// `|`, `&&` or `||`.
    Incomplete,
    /// The text can never be completed (an unmatched `)`, for instance).  The message is what
    /// sh would report.
    Error(String),
}

/// What an open construct is waiting for.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Open {
    /// `(` or `$(`: waits for `)`.
    Paren,
    /// `${`: waits for `}`.
    Brace,
    /// A backquote: waits for another backquote.
    Backquote,
    /// `"`: waits for another `"`.
    DoubleQuote,
}

/// The kind of the last token seen outside quotes, to catch a trailing operator.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Last {
    /// Nothing yet, or `;`, `&` or a newline: a new command can start.
    Start,
    /// A word or a closing `)`.
    Word,
    /// `|`, `&&` or `||`: a command must follow.
    Operator,
    /// An opening `(`: a command must follow.
    OpenParen,
}

/// Scan shell text and report whether it is a complete command.
pub fn completeness(text: &str) -> Completeness {
    let chars: Vec<char> = text.chars().collect();
    let mut stack: Vec<Open> = Vec::new();
    let mut last = Last::Start;
    let mut i = 0;
    // True at the start of a word (where # starts a comment).
    let mut word_start = true;
    while i < chars.len() {
        let ch = chars[i];
        let in_dquote = stack.last() == Some(&Open::DoubleQuote);
        if in_dquote {
            match ch {
                '\\' => i += 1,
                '"' => {
                    stack.pop();
                }
                '`' => stack.push(Open::Backquote),
                '$' if chars.get(i + 1) == Some(&'(') => {
                    stack.push(Open::Paren);
                    i += 1;
                }
                '$' if chars.get(i + 1) == Some(&'{') => {
                    stack.push(Open::Brace);
                    i += 1;
                }
                _ => {}
            }
            i += 1;
            continue;
        }
        if stack.last() == Some(&Open::Brace) {
            // Inside ${...}: quotes and nested substitutions still count.
            match ch {
                '}' => {
                    stack.pop();
                }
                '\\' => i += 1,
                '\'' => match skip_single_quote(&chars, i + 1) {
                    Some(end) => i = end,
                    None => return Completeness::Incomplete,
                },
                '"' => stack.push(Open::DoubleQuote),
                '`' => stack.push(Open::Backquote),
                '$' if chars.get(i + 1) == Some(&'(') => {
                    stack.push(Open::Paren);
                    i += 1;
                }
                '$' if chars.get(i + 1) == Some(&'{') => {
                    stack.push(Open::Brace);
                    i += 1;
                }
                _ => {}
            }
            i += 1;
            continue;
        }
        match ch {
            '\\' => {
                let next = chars.get(i + 1);
                if next.is_none() || (next == Some(&'\n') && i + 2 >= chars.len()) {
                    // A backslash at the very end (or before the final newline) continues the
                    // line.
                    return Completeness::Incomplete;
                }
                if chars[i + 1] != '\n' {
                    last = Last::Word;
                    word_start = false;
                }
                i += 2;
                continue;
            }
            '\'' => {
                match skip_single_quote(&chars, i + 1) {
                    Some(end) => i = end,
                    None => return Completeness::Incomplete,
                }
                last = Last::Word;
                word_start = false;
            }
            '"' => {
                stack.push(Open::DoubleQuote);
                last = Last::Word;
                word_start = false;
            }
            '`' => {
                if stack.last() == Some(&Open::Backquote) {
                    stack.pop();
                } else {
                    stack.push(Open::Backquote);
                }
                last = Last::Word;
                word_start = false;
            }
            '$' => {
                match chars.get(i + 1) {
                    Some('(') => {
                        stack.push(Open::Paren);
                        last = Last::OpenParen;
                        i += 1;
                    }
                    Some('{') => {
                        stack.push(Open::Brace);
                        last = Last::Word;
                        i += 1;
                    }
                    Some('\'') => {
                        // $'...': backslash escapes inside.
                        match skip_ansi_c_quote(&chars, i + 2) {
                            Some(end) => i = end,
                            None => return Completeness::Incomplete,
                        }
                        last = Last::Word;
                    }
                    _ => last = Last::Word,
                }
                word_start = false;
            }
            '#' if word_start => {
                // A comment runs to the end of the line.
                while i < chars.len() && chars[i] != '\n' {
                    i += 1;
                }
                continue;
            }
            '(' => {
                stack.push(Open::Paren);
                last = Last::OpenParen;
                word_start = true;
            }
            ')' => {
                if stack.last() == Some(&Open::Paren) {
                    if matches!(last, Last::Operator) {
                        return Completeness::Error(
                            "syntax error near unexpected token `)'".to_string(),
                        );
                    }
                    stack.pop();
                    last = Last::Word;
                    word_start = true;
                } else {
                    return Completeness::Error(
                        "syntax error near unexpected token `)'".to_string(),
                    );
                }
            }
            '|' | '&' => {
                let double = chars.get(i + 1) == Some(&ch);
                let op = if double {
                    format!("{ch}{ch}")
                } else {
                    ch.to_string()
                };
                if ch == '&' && !double {
                    // `&` ends a command (and `>&`/`&>` are redirects, part of a word).
                    let prev = if i > 0 { chars[i - 1] } else { ' ' };
                    let next = chars.get(i + 1).copied().unwrap_or(' ');
                    if prev == '>' || prev == '<' || next == '>' {
                        last = Last::Word;
                    } else if matches!(last, Last::Operator | Last::OpenParen)
                        || (last == Last::Start && stack.is_empty())
                    {
                        return Completeness::Error(format!(
                            "syntax error near unexpected token `{op}'"
                        ));
                    } else {
                        last = Last::Start;
                    }
                } else if ch == '|' && !double && i > 0 && chars[i - 1] == '>' {
                    // >| is a redirect.
                    last = Last::Word;
                } else {
                    if matches!(last, Last::Operator | Last::OpenParen | Last::Start) {
                        return Completeness::Error(format!(
                            "syntax error near unexpected token `{op}'"
                        ));
                    }
                    last = Last::Operator;
                }
                if double {
                    i += 1;
                }
                word_start = true;
            }
            ';' => {
                // `;` must follow a command (`ls; ;` and `; ls` are errors in sh).
                if last != Last::Word {
                    return Completeness::Error(
                        "syntax error near unexpected token `;'".to_string(),
                    );
                }
                last = Last::Start;
                word_start = true;
            }
            '\n' => {
                // A newline after an operator continues the command.
                if last != Last::Operator && last != Last::OpenParen {
                    last = Last::Start;
                }
                word_start = true;
            }
            ' ' | '\t' => word_start = true,
            '<' | '>' => {
                last = Last::Word;
                word_start = false;
            }
            _ => {
                last = Last::Word;
                word_start = false;
            }
        }
        i += 1;
    }
    if !stack.is_empty() || last == Last::Operator {
        Completeness::Incomplete
    } else {
        Completeness::Complete
    }
}

/// Skip a single quoted string starting after its opening quote.  Returns the index of the
/// closing quote, or None if it is not closed.
fn skip_single_quote(chars: &[char], start: usize) -> Option<usize> {
    (start..chars.len()).find(|i| chars[*i] == '\'')
}

/// Skip a $'...' string starting after its opening quote (backslash escapes the next
/// character).  Returns the index of the closing quote, or None if it is not closed.
fn skip_ansi_c_quote(chars: &[char], start: usize) -> Option<usize> {
    let mut i = start;
    while i < chars.len() {
        match chars[i] {
            '\\' => i += 2,
            '\'' => return Some(i),
            _ => i += 1,
        }
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;

    fn complete(text: &str) -> bool {
        completeness(text) == Completeness::Complete
    }

    fn incomplete(text: &str) -> bool {
        completeness(text) == Completeness::Incomplete
    }

    fn error(text: &str) -> bool {
        matches!(completeness(text), Completeness::Error(_))
    }

    #[test]
    fn simple() {
        assert!(complete(""));
        assert!(complete("echo hi"));
        assert!(complete("echo a; echo b &"));
        assert!(complete("a && b || c | d"));
        assert!(complete("echo a\necho b\n"));
        assert!(complete("ls 2>&1 >/dev/null &> f >| g"));
    }

    #[test]
    fn quotes() {
        assert!(incomplete("echo 'abc"));
        assert!(complete("echo 'a\"b'"));
        assert!(incomplete("echo \"abc"));
        assert!(complete("echo \"it's\""));
        assert!(complete("echo it\\'s"));
        assert!(incomplete("echo $'a\\'b"));
        assert!(complete("echo $'a\\'b'"));
        assert!(complete("echo \"a\\\"b\""));
    }

    #[test]
    fn substitutions() {
        assert!(incomplete("echo $(ls"));
        assert!(complete("echo $(ls \")\")"));
        assert!(complete("echo \"$(echo \"a)\")\""));
        assert!(incomplete("echo `ls"));
        assert!(complete("echo `ls`"));
        assert!(incomplete("echo ${HOME"));
        assert!(complete("echo ${HOME:-'}'}"));
        assert!(complete("(cd /tmp && pwd)"));
        assert!(incomplete("(cd /tmp &&"));
    }

    #[test]
    fn continuation() {
        assert!(incomplete("echo a \\"));
        assert!(incomplete("echo a \\\n"));
        assert!(complete("echo a \\\nb"));
        assert!(incomplete("ls |"));
        assert!(incomplete("ls &&"));
        assert!(incomplete("ls ||\n"));
        assert!(complete("ls |\n wc"));
        assert!(complete("echo a # it's a comment"));
        // # starts a comment only at the start of a word.
        assert!(complete("echo a#b"));
        assert!(incomplete("echo a#b'"));
        assert!(complete("echo a #b'"));
    }

    #[test]
    fn errors() {
        assert!(error("echo )"));
        assert!(error("| ls"));
        assert!(error("ls && && ls"));
        assert!(error("ls; ;"));
        assert!(error("& ls"));
        assert!(error("(ls |)"));
    }
}
