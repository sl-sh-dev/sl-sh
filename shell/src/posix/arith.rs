//! Arithmetic expansion, `$((...))` (POSIX 2.6.4), and bash's `((...))` command.
//!
//! The expression has already had its parameter expansions, command substitutions and quotes
//! done; this evaluates what is left.  Integers are signed 64-bit and wrap on overflow, as in
//! bash.  The operators are C's, as POSIX lists them, plus bash's `**`, `++`, `--` and `,`.
//! A variable's value that is not a number is evaluated as an expression, as bash does
//! (x='y + 1'), and an unset or empty variable is 0.  Errors are worded as bash's.

use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

/// Where variables are read and set.
pub(crate) trait Vars {
    fn get(&self, name: &str) -> Option<String>;
    fn set(&mut self, name: &str, value: i64) -> Result<(), String>;
    /// set -u: reading an unset variable is an error.
    fn nounset(&self) -> bool {
        false
    }
}

/// Evaluate an expression.  An empty expression is 0.
pub(crate) fn eval(text: &str, vars: &mut dyn Vars) -> Result<i64, String> {
    eval_depth(text, vars, 0)
}

/// True if text is a valid expression (checked without evaluating it).
pub(crate) fn check(text: &str) -> bool {
    struct NoVars;
    impl Vars for NoVars {
        fn get(&self, _: &str) -> Option<String> {
            None
        }
        fn set(&mut self, _: &str, _: i64) -> Result<(), String> {
            Ok(())
        }
    }
    let Ok(tokens) = tokens(text) else {
        return false;
    };
    let mut vars = NoVars;
    Parser::new(text, tokens, &mut vars, 0).whole(false).is_ok()
}

/// How deep expressions can nest (parentheses, unary operators, and variables whose values are
/// expressions, together), so x=y, y=x or a very deep expression is an error and not a stack
/// overflow.  bash allows 1024; each level here takes several stack frames (256 fits a 2 MB
/// thread in a debug build, 512 doesn't).  Running low on stack (crate::stack) is the same
/// error, whatever the depth.
const MAX_DEPTH: usize = 256;

fn eval_depth(text: &str, vars: &mut dyn Vars, depth: usize) -> Result<i64, String> {
    let tokens = tokens(text)?;
    let mut parser = Parser::new(text, tokens, vars, depth);
    parser.whole(true)
}

/// The tokens of an expression's text, each with the char offset it starts at.
type Tokens = Rc<[(Token, usize)]>;

/// How many expression texts keep their tokens (see tokens).
const CACHED: usize = 256;

thread_local! {
    /// The tokens of the expression texts seen last (a loop's `$((i + 1))` is read once), all
    /// forgotten when there are CACHED of them.
    static TOKENS: RefCell<HashMap<Box<str>, Tokens>> = RefCell::new(HashMap::new());
}

/// tokenize, read once for each text (see TOKENS).
fn tokens(text: &str) -> Result<Tokens, String> {
    if let Some(tokens) = TOKENS.with(|cache| cache.borrow().get(text).cloned()) {
        return Ok(tokens);
    }
    let tokens: Tokens = tokenize(text)?.into();
    TOKENS.with(|cache| {
        let mut cache = cache.borrow_mut();
        if cache.len() >= CACHED {
            cache.clear();
        }
        cache.insert(text.into(), tokens.clone());
    });
    Ok(tokens)
}

#[derive(Clone, Debug, PartialEq)]
enum Token {
    Num(i64),
    Name(Rc<str>),
    Op(&'static str),
    /// A character that is no part of an expression: an error where the parser meets it.
    Bad,
}

/// Longest first, so `<<=` is not read as `<<` then `=`.
const OPS: &[&str] = &[
    "<<=", ">>=", "**", "++", "--", "<<", ">>", "<=", ">=", "==", "!=", "&&", "||", "*=", "/=",
    "%=", "+=", "-=", "&=", "^=", "|=", "+", "-", "*", "/", "%", "<", ">", "&", "^", "|", "!", "~",
    "?", ":", "=", "(", ")", ",",
];

/// An error about the expression text, with the text from offset on as bash's error token
/// (bash drops leading blanks of the expression, not trailing ones).
fn error_at(text: &str, what: &str, offset: usize) -> String {
    let token: String = text.chars().skip(offset).collect();
    format!("{}: {what} (error token is \"{token}\")", text.trim_start())
}

/// The tokens of text, each with the char offset it starts at.
fn tokenize(text: &str) -> Result<Vec<(Token, usize)>, String> {
    let chars: Vec<char> = text.chars().collect();
    let mut tokens: Vec<(Token, usize)> = Vec::new();
    let mut i = 0;
    while i < chars.len() {
        let ch = chars[i];
        let start = i;
        if ch.is_whitespace() {
            i += 1;
            continue;
        }
        if ch.is_ascii_digit() {
            while i < chars.len()
                && (chars[i].is_ascii_alphanumeric() || matches!(chars[i], '#' | '_' | '@'))
            {
                i += 1;
            }
            let word: String = chars[start..i].iter().collect();
            let value = number(&word).map_err(|what| error_at(text, what, start))?;
            tokens.push((Token::Num(value), start));
        } else if ch.is_ascii_alphabetic() || ch == '_' {
            while i < chars.len() && (chars[i].is_ascii_alphanumeric() || chars[i] == '_') {
                i += 1;
            }
            let name: String = chars[start..i].iter().collect();
            tokens.push((Token::Name(name.into()), start));
        } else {
            let rest: String = chars[i..chars.len().min(i + 3)].iter().collect();
            let Some(&op) = OPS.iter().find(|op| rest.starts_with(**op)) else {
                // The rest can't be read; the parser says what was expected here.
                tokens.push((Token::Bad, start));
                break;
            };
            i += op.chars().count();
            // bash's rule for ++ and --: after a name they are postfix; before something that
            // starts a name, prefix; otherwise two signs (1--1 is 1 - -1).
            if matches!(op, "++" | "--") {
                let after_name = matches!(tokens.last(), Some((Token::Name(_), _)));
                let before_name = chars[i..]
                    .iter()
                    .find(|ch| !ch.is_whitespace())
                    .is_some_and(|ch| ch.is_ascii_alphabetic() || *ch == '_');
                if !after_name && !before_name {
                    // One sign; the next is read again (---a is - --a).
                    let sign = if op == "++" { "+" } else { "-" };
                    tokens.push((Token::Op(sign), start));
                    i = start + 1;
                    continue;
                }
            }
            tokens.push((Token::Op(op), start));
        }
    }
    Ok(tokens)
}

/// An integer constant: decimal, octal (leading 0), hex (0x), or bash's base#digits.  The
/// error is the message without the expression.
fn number(word: &str) -> Result<i64, &'static str> {
    let (base, digits) = if let Some((base, digits)) = word.split_once('#') {
        if base.len() > 1 && base.starts_with('0') {
            return Err("invalid number");
        }
        let base: u32 = base.parse().map_err(|_| "invalid number")?;
        if !(2..=64).contains(&base) {
            return Err("invalid arithmetic base");
        }
        if digits.is_empty() {
            return Err("invalid integer constant");
        }
        (base, digits)
    } else if let Some(hex) = word.strip_prefix("0x").or_else(|| word.strip_prefix("0X")) {
        // bash reads 0x alone as 0.
        (16, hex)
    } else if word.len() > 1 && word.starts_with('0') {
        (8, &word[1..])
    } else {
        (10, word)
    };
    let mut value: i64 = 0;
    for ch in digits.chars() {
        // bash's digits for bases over 10: 0-9, a-z, A-Z, @, _ (and a-z = A-Z up to base 36).
        let digit = match ch {
            '0'..='9' => ch as u32 - '0' as u32,
            'a'..='z' => ch as u32 - 'a' as u32 + 10,
            'A'..='Z' if base <= 36 => ch as u32 - 'A' as u32 + 10,
            'A'..='Z' => ch as u32 - 'A' as u32 + 36,
            '@' => 62,
            '_' => 63,
            _ => return Err("value too great for base"),
        };
        if digit >= base {
            return Err("value too great for base");
        }
        value = value.wrapping_mul(base as i64).wrapping_add(digit as i64);
    }
    Ok(value)
}

/// a ** b for b >= 0, wrapping, by squaring.
fn power(mut base: i64, mut exponent: u64) -> i64 {
    let mut result: i64 = 1;
    while exponent > 0 {
        if exponent & 1 == 1 {
            result = result.wrapping_mul(base);
        }
        base = base.wrapping_mul(base);
        exponent >>= 1;
    }
    result
}

/// A value, and the variable it came from (for assignment and ++/--).
struct Value {
    value: i64,
    name: Option<Rc<str>>,
}

impl Value {
    fn num(value: i64) -> Self {
        Self { value, name: None }
    }
}

struct Parser<'a> {
    text: &'a str,
    tokens: Tokens,
    pos: usize,
    vars: &'a mut dyn Vars,
    /// Nesting so far (see MAX_DEPTH).
    depth: usize,
}

/// Binary operators by precedence, lowest first (after `,`, assignment and `?:`).
const LEVELS: [&[&str]; 10] = [
    &["||"],
    &["&&"],
    &["|"],
    &["^"],
    &["&"],
    &["==", "!="],
    &["<", "<=", ">", ">="],
    &["<<", ">>"],
    &["+", "-"],
    &["*", "/", "%"],
];

fn is_assignment(op: &str) -> bool {
    op.ends_with('=') && !matches!(op, "==" | "!=" | "<=" | ">=")
}

impl<'a> Parser<'a> {
    fn new(text: &'a str, tokens: Tokens, vars: &'a mut dyn Vars, depth: usize) -> Self {
        Self {
            text,
            tokens,
            pos: 0,
            vars,
            depth,
        }
    }

    /// The whole expression.  run: evaluate it (else only check it).
    fn whole(&mut self, run: bool) -> Result<i64, String> {
        if self.depth > MAX_DEPTH {
            return Err(self.error("expression recursion level exceeded"));
        }
        if self.tokens.is_empty() {
            return Ok(0);
        }
        let value = self.comma(run)?;
        match self.tokens.get(self.pos) {
            None => Ok(value.value),
            _ => Err(self.error_after_operand("arithmetic syntax error in expression")),
        }
    }

    /// The char offset of token i (the end of the text past the last one).
    fn offset(&self, i: usize) -> usize {
        self.tokens
            .get(i)
            .map_or(self.text.chars().count(), |(_, offset)| *offset)
    }

    /// An error at the current token (the last one at the end of the expression).
    fn error(&self, what: &str) -> String {
        let i = self.pos.min(self.tokens.len().saturating_sub(1));
        error_at(self.text, what, self.offset(i))
    }

    /// An error where an operator should follow a complete operand.  As in bash, a bad
    /// character there is an invalid operator, and an assignment operator means the operand
    /// before it was no variable.
    fn error_after_operand(&self, what: &str) -> String {
        match self.tokens.get(self.pos) {
            Some((Token::Bad, _)) => {
                self.error("arithmetic syntax error: invalid arithmetic operator")
            }
            Some((Token::Op(op), _)) if is_assignment(op) => {
                self.error("attempted assignment to non-variable")
            }
            _ => self.error(what),
        }
    }

    fn peek_op(&self) -> Option<&'static str> {
        match self.tokens.get(self.pos) {
            Some((Token::Op(op), _)) => Some(op),
            _ => None,
        }
    }

    fn eat(&mut self, op: &str) -> bool {
        if self.peek_op() == Some(op) {
            self.pos += 1;
            true
        } else {
            false
        }
    }

    /// Go one level deeper (see MAX_DEPTH); the caller goes back up with depth -= 1.
    fn deeper(&mut self) -> Result<(), String> {
        self.depth += 1;
        if crate::stack::low() {
            return Err(crate::stack::TOO_DEEP.into());
        }
        if self.depth > MAX_DEPTH {
            return Err(self.error("expression recursion level exceeded"));
        }
        Ok(())
    }

    /// The value of a variable (0 if unset or empty).  run: evaluate it (an expression in a
    /// variable is only evaluated where it is used).
    fn var(&mut self, name: &str, run: bool) -> Result<i64, String> {
        if !run {
            return Ok(0);
        }
        let text = match self.vars.get(name) {
            Some(text) => text,
            None if self.vars.nounset() => return Err(format!("{name}: unbound variable")),
            None => String::new(),
        };
        let value = text.trim();
        // A constant, with at most one sign; anything else is an expression (--3 is 3).
        let (negative, digits) = match value.strip_prefix('-') {
            Some(rest) => (true, rest),
            None => (false, value.strip_prefix('+').unwrap_or(value)),
        };
        if digits.starts_with(|ch: char| ch.is_ascii_digit())
            && digits
                .chars()
                .all(|ch| ch.is_ascii_alphanumeric() || matches!(ch, '#' | '@' | '_'))
        {
            let n = number(digits).map_err(|what| {
                let at = value.chars().count() - digits.chars().count();
                error_at(value, what, at)
            })?;
            return Ok(if negative { n.wrapping_neg() } else { n });
        }
        // Untrimmed, for bash's error token; whole() -> assignment() counts the level.
        eval_depth(&text, self.vars, self.depth)
    }

    fn assign(&mut self, name: &str, value: i64, run: bool) -> Result<(), String> {
        if run {
            self.vars.set(name, value)?;
        }
        Ok(())
    }

    /// expr , expr (bash): the value of the last.
    fn comma(&mut self, run: bool) -> Result<Value, String> {
        let mut value = self.assignment(run)?;
        while self.eat(",") {
            value = self.assignment(run)?;
        }
        Ok(value)
    }

    /// Every sub-expression starts here, so this counts the nesting (see MAX_DEPTH).
    fn assignment(&mut self, run: bool) -> Result<Value, String> {
        self.deeper()?;
        let value = self.assignment_inner(run);
        self.depth -= 1;
        value
    }

    fn assignment_inner(&mut self, run: bool) -> Result<Value, String> {
        if let Some((Token::Name(name), _)) = self.tokens.get(self.pos).cloned()
            && let Some((Token::Op(op), _)) = self.tokens.get(self.pos + 1)
            && is_assignment(op)
        {
            let op = *op;
            self.pos += 2;
            // The variable is read before the right side runs (a += (a = 5)).
            let current = if op == "=" { 0 } else { self.var(&name, run)? };
            let rhs_at = self.pos;
            let rhs = self.assignment(run)?.value;
            let value = if op == "=" {
                rhs
            } else {
                self.binary(&op[..op.len() - 1], current, rhs, rhs_at, run)?
            };
            self.assign(&name, value, run)?;
            return Ok(Value::num(value));
        }
        self.conditional(run)
    }

    /// a ? b : c, evaluating only the branch taken.
    fn conditional(&mut self, run: bool) -> Result<Value, String> {
        let cond = self.binary_level(0, run)?;
        if !self.eat("?") {
            return Ok(cond);
        }
        if self.peek_op() == Some(":") {
            return Err(self.error("expression expected"));
        }
        let yes = cond.value != 0;
        let a = self.comma(run && yes)?;
        if !self.eat(":") {
            return Err(self.error_after_operand("`:' expected for conditional expression"));
        }
        if self.pos >= self.tokens.len() {
            return Err(self.error("expression expected"));
        }
        self.deeper()?;
        let b = self.conditional(run && !yes)?;
        self.depth -= 1;
        Ok(Value::num(if yes { a.value } else { b.value }))
    }

    /// Binary operators from LEVELS\[min_level\] up (precedence climbing: one call per
    /// operator, not per level, to keep the stack small for deep nesting).  Left to right.
    fn binary_level(&mut self, min_level: usize, run: bool) -> Result<Value, String> {
        let mut left = self.power(run)?;
        while let Some((op, level)) = self.peek_op().and_then(|op| {
            LEVELS
                .iter()
                .position(|ops| ops.contains(&op))
                .filter(|level| *level >= min_level)
                .map(|level| (op, level))
        }) {
            self.pos += 1;
            // && and || don't evaluate the right side when the left decides.
            let right_run = match op {
                "&&" => run && left.value != 0,
                "||" => run && left.value == 0,
                _ => run,
            };
            let right_at = self.pos;
            let right = self.binary_level(level + 1, right_run)?;
            left = Value::num(self.binary(op, left.value, right.value, right_at, right_run)?);
        }
        Ok(left)
    }

    /// a op b.  right_at: the token b starts at (for errors).  run: false if this isn't
    /// evaluated (no errors then).
    fn binary(&self, op: &str, a: i64, b: i64, right_at: usize, run: bool) -> Result<i64, String> {
        let fail = |what: &str| {
            if run {
                Err(error_at(self.text, what, self.offset(right_at)))
            } else {
                Ok(0)
            }
        };
        Ok(match op {
            "||" => (a != 0 || b != 0) as i64,
            "&&" => (a != 0 && b != 0) as i64,
            "|" => a | b,
            "^" => a ^ b,
            "&" => a & b,
            "==" => (a == b) as i64,
            "!=" => (a != b) as i64,
            "<" => (a < b) as i64,
            "<=" => (a <= b) as i64,
            ">" => (a > b) as i64,
            ">=" => (a >= b) as i64,
            "<<" => a.wrapping_shl(b as u32),
            ">>" => a.wrapping_shr(b as u32),
            "+" => a.wrapping_add(b),
            "-" => a.wrapping_sub(b),
            "*" => a.wrapping_mul(b),
            "/" | "%" if b == 0 => return fail("division by 0"),
            "/" => a.wrapping_div(b),
            "%" => a.wrapping_rem(b),
            "**" if b < 0 => return fail("exponent less than 0"),
            "**" => power(a, b as u64),
            _ => unreachable!("not a binary operator: {op}"),
        })
    }

    /// a ** b (right to left), above the multiplicative operators and below unary ones.
    fn power(&mut self, run: bool) -> Result<Value, String> {
        let base = self.unary(run)?;
        if self.eat("**") {
            let right_at = self.pos;
            self.deeper()?;
            let exponent = self.power(run)?;
            self.depth -= 1;
            let value = self.binary("**", base.value, exponent.value, right_at, run)?;
            return Ok(Value::num(value));
        }
        Ok(base)
    }

    fn unary(&mut self, run: bool) -> Result<Value, String> {
        let Some(op @ ("+" | "-" | "!" | "~" | "++" | "--")) = self.peek_op() else {
            return self.postfix(run);
        };
        self.pos += 1;
        self.deeper()?;
        let operand = self.unary(run)?;
        self.depth -= 1;
        let value = operand.value;
        Ok(Value::num(match op {
            "+" => value,
            "-" => value.wrapping_neg(),
            "!" => (value == 0) as i64,
            "~" => !value,
            _ => {
                // The tokenizer only makes ++ or -- a prefix before a name.
                let Some(name) = operand.name else {
                    return Err(self.error("arithmetic syntax error: operand expected"));
                };
                let new = if op == "++" {
                    value.wrapping_add(1)
                } else {
                    value.wrapping_sub(1)
                };
                self.assign(&name, new, run)?;
                new
            }
        }))
    }

    fn postfix(&mut self, run: bool) -> Result<Value, String> {
        let value = self.primary(run)?;
        if let Some(name) = &value.name
            && let Some(op @ ("++" | "--")) = self.peek_op()
        {
            self.pos += 1;
            let new = if op == "++" {
                value.value.wrapping_add(1)
            } else {
                value.value.wrapping_sub(1)
            };
            let name = name.clone();
            self.assign(&name, new, run)?;
            return Ok(Value::num(value.value));
        }
        Ok(value)
    }

    fn primary(&mut self, run: bool) -> Result<Value, String> {
        match self.tokens.get(self.pos).map(|(token, _)| token.clone()) {
            Some(Token::Num(n)) => {
                self.pos += 1;
                Ok(Value::num(n))
            }
            Some(Token::Name(name)) => {
                self.pos += 1;
                let value = self.var(&name, run)?;
                Ok(Value {
                    value,
                    name: Some(name),
                })
            }
            Some(Token::Op("(")) => {
                self.pos += 1;
                let value = self.comma(run)?;
                if !self.eat(")") {
                    return Err(self.error_after_operand("missing `)'"));
                }
                Ok(Value::num(value.value))
            }
            _ => Err(self.error("arithmetic syntax error: operand expected")),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    impl Vars for HashMap<String, String> {
        fn get(&self, name: &str) -> Option<String> {
            HashMap::get(self, name).cloned()
        }
        fn set(&mut self, name: &str, value: i64) -> Result<(), String> {
            self.insert(name.to_string(), value.to_string());
            Ok(())
        }
    }

    fn calc(text: &str) -> i64 {
        let mut vars = HashMap::new();
        eval(text, &mut vars).unwrap_or_else(|err| panic!("{text}: {err}"))
    }

    #[test]
    fn operators() {
        for (text, value) in [
            ("", 0),
            ("  ", 0),
            ("1 + 2 * 3", 7),
            ("(1 + 2) * 3", 9),
            ("7 / 2", 3),
            ("-7 / 2", -3),
            ("7 % 3", 1),
            ("-7 % 3", -1),
            ("-5 + 2", -3),
            ("- -5", 5),
            ("!0 + !5", 1),
            ("~0", -1),
            ("1 << 4 >> 2", 4),
            ("3 > 2", 1),
            ("3 < 2", 0),
            ("2 <= 2 && 2 >= 3", 0),
            ("2 == 2", 1),
            ("2 != 2", 0),
            ("6 & 3 | 8 ^ 1", 11),
            ("1 && 0", 0),
            ("0 || 7", 1),
            ("1 ? 2 : 3", 2),
            ("0 ? 2 : 0 ? 3 : 4", 4),
            ("2 ** 10", 1024),
            ("2 ** 3 ** 2", 512),
            ("-2 ** 2", 4),
            ("3 ** 9223372036854775807", -6148914691236517205),
            ("010 + 0x10 + 2#101", 29),
            ("16#ff", 255),
            ("64#@ + 64#_", 125),
            ("0x", 0),
            ("1, 2, 3", 3),
            ("9223372036854775807 + 1", i64::MIN),
            ("-9223372036854775807 - 1", i64::MIN),
            ("(-9223372036854775807 - 1) / -1", i64::MIN),
            ("(-9223372036854775807 - 1) % -1", 0),
            // ++ and -- are signs unless next to a name.
            ("1--1", 2),
            ("--5", 5),
            ("++5", 5),
            ("1---1", 0),
            ("++-1", -1),
            ("1 - - - 1", 0),
        ] {
            assert_eq!(calc(text), value, "{text}");
        }
    }

    #[test]
    fn variables() {
        let mut vars: HashMap<String, String> = HashMap::new();
        vars.insert("x".into(), "4".into());
        vars.insert("e".into(), "x + 1".into());
        vars.insert("neg".into(), "-3".into());
        vars.insert("negneg".into(), "--3".into());
        vars.insert("plusneg".into(), "+-3".into());
        vars.insert("empty".into(), "".into());
        let mut run = |text: &str| eval(text, &mut vars);
        assert_eq!(run("x * 5"), Ok(20));
        assert_eq!(run("e * 2"), Ok(10));
        assert_eq!(run("neg + unset + empty"), Ok(-3));
        assert_eq!(run("negneg"), Ok(3));
        assert_eq!(run("plusneg"), Ok(-3));
        assert_eq!(run("y = x + 1"), Ok(5));
        assert_eq!(run("y += 2, y"), Ok(7));
        assert_eq!(run("y++"), Ok(7));
        assert_eq!(run("y"), Ok(8));
        assert_eq!(run("--y"), Ok(7));
        assert_eq!(run("a = b = 3"), Ok(3));
        // bash reads ---a as - --a and +++a as + ++a.
        assert_eq!(run("d = 5, ---d"), Ok(-4));
        assert_eq!(run("d"), Ok(4));
        assert_eq!(run("+++d"), Ok(5));
        assert_eq!(run("1---d"), Ok(-3));
        assert_eq!(run("a <<= 2"), Ok(12));
        // The variable is read before the right side changes it.
        assert_eq!(run("c = 1, c += (c = 5)"), Ok(6));
        // Only the branch taken runs.
        assert_eq!(run("0 && (z = 1)"), Ok(0));
        assert_eq!(run("1 || (z = 1)"), Ok(1));
        assert_eq!(run("1 ? 5 : (z = 1)"), Ok(5));
        assert_eq!(run("0 && 1 / 0"), Ok(0));
        assert_eq!(vars.get("z"), None);
        assert_eq!(vars.get("y").map(String::as_str), Some("7"));
        assert_eq!(vars.get("a").map(String::as_str), Some("12"));
        assert_eq!(vars.get("b").map(String::as_str), Some("3"));
    }

    #[test]
    fn errors() {
        let mut vars: HashMap<String, String> = HashMap::new();
        vars.insert("loop".into(), "loop".into());
        vars.insert("bad".into(), "08".into());
        for text in [
            "1 +",
            "1 / 0",
            "5 % 0",
            "(1",
            "1 2",
            "08",
            "2 ** -1",
            "3 = 4",
            "(a) = 4",
            "0 ? 1 : a = 5",
            "1 ? 2",
            "1 ? : 2",
            "$",
            "loop",
            "bad",
            "2#3",
            "10#",
            "010#1",
            "1 @ 2",
            "\\( 1",
        ] {
            assert!(eval(text, &mut vars).is_err(), "{text}");
        }
        let mut message = |text: &str| eval(text, &mut vars).unwrap_err();
        assert_eq!(
            message("1/0 + 5"),
            "1/0 + 5: division by 0 (error token is \"0 + 5\")"
        );
        assert_eq!(
            message("1 +"),
            "1 +: arithmetic syntax error: operand expected (error token is \"+\")"
        );
        assert_eq!(
            message(" 1 + "),
            "1 + : arithmetic syntax error: operand expected (error token is \"+ \")"
        );
        assert_eq!(
            message("é"),
            "é: arithmetic syntax error: operand expected (error token is \"é\")"
        );
        assert_eq!(
            message("1 + 2 é"),
            "1 + 2 é: arithmetic syntax error: invalid arithmetic operator (error token is \"é\")"
        );
        assert_eq!(
            message("1 ? !b>>=1 : 16"),
            "1 ? !b>>=1 : 16: attempted assignment to non-variable (error token is \">>=1 : 16\")"
        );
        assert_eq!(
            message("0x10 0x20"),
            "0x10 0x20: arithmetic syntax error in expression (error token is \"0x20\")"
        );
        assert_eq!(
            message("3 = 4"),
            "3 = 4: attempted assignment to non-variable (error token is \"= 4\")"
        );
        assert_eq!(
            message("y=08"),
            "y=08: value too great for base (error token is \"08\")"
        );
        assert_eq!(
            message("1 ? : 4"),
            "1 ? : 4: expression expected (error token is \": 4\")"
        );
        // An assignment operator where an operand should be is a missing operand; after a
        // complete one it is an assignment to a non-variable.
        for text in [
            "a === b",
            "1 + = 2",
            "= 2",
            "*= 2",
            "! = 3",
            "1 , = 3",
            "1 ? = : 2",
        ] {
            assert!(message(text).contains("operand expected"), "{text:?}");
        }
        for text in ["1 = 2", "(1 = 2)", "a + b = 2", "a++ = 2", "1 ? 2 : 3 = 4"] {
            assert!(
                message(text).contains("assignment to non-variable"),
                "{text:?}"
            );
        }
        // A bad character after an operand is an invalid operator, wherever it is.
        for text in ["( 1 @ )", "1 ? 2 @ : 3", "1 @ 2"] {
            assert!(
                message(text).contains("invalid arithmetic operator"),
                "{text:?}"
            );
        }
        assert!(message("1 + @").contains("operand expected"));
        assert_eq!(
            message("1 ? 2 :"),
            "1 ? 2 :: expression expected (error token is \":\")"
        );
        // A variable's expression keeps its trailing blanks in the message.
        let mut vars: HashMap<String, String> = [("x".into(), "1 + ".into())].into();
        assert_eq!(
            eval("x", &mut vars).unwrap_err(),
            "1 + : arithmetic syntax error: operand expected (error token is \"+ \")"
        );
        // Too deep: an error, not a stack overflow (the depth limit, or on this 2 MB test
        // thread perhaps the stack check first).
        let mut too_deep = |text: &str| {
            let msg = message(text);
            msg.contains("recursion level exceeded") || msg.contains(crate::stack::TOO_DEEP)
        };
        let deep = format!("{}1{}", "(".repeat(2000), ")".repeat(2000));
        assert!(too_deep(&deep));
        let deep = format!("{}1", "! ".repeat(20000));
        assert!(too_deep(&deep));
        let deep = format!("{}1{}", "1 ? ".repeat(5000), " : 0".repeat(5000));
        assert!(too_deep(&deep));
        let deep = format!("{}1", "0 ? 0 : ".repeat(5000));
        assert!(too_deep(&deep));
        let deep = format!("{}1", "1 ** ".repeat(5000));
        assert!(too_deep(&deep));
        let deep = format!("{}1", "a = ".repeat(5000));
        assert!(too_deep(&deep));
        // A long flat expression is fine.
        assert_eq!(calc(&format!("1{}", " + 1".repeat(10000))), 10001);
        assert!(too_deep("loop"));
    }

    /// Nesting up to the limit works for each way to nest, on the 8 MB stack the shell's main
    /// thread has (the stack check stops it sooner with a test thread's 2 MB).  The top level
    /// counts one.
    #[test]
    fn deep_but_allowed() {
        std::thread::Builder::new()
            .stack_size(8 << 20)
            .spawn(deep_but_allowed_on_8mb)
            .unwrap()
            .join()
            .unwrap();
    }

    fn deep_but_allowed_on_8mb() {
        let n = MAX_DEPTH - 1;
        assert_eq!(calc(&format!("{}1{}", "(".repeat(n), ")".repeat(n))), 1);
        assert_eq!(
            calc(&format!(
                "{}1{}",
                "1 ? (".repeat(n / 2),
                "):0".repeat(n / 2)
            )),
            1
        );
        assert_eq!(
            calc(&format!("{}1{}", "-(-(".repeat(n / 4), "))".repeat(n / 4))),
            1
        );
        assert_eq!(calc(&format!("{}1", "0 ? 0 : ".repeat(n))), 1);
        assert_eq!(calc(&format!("{}1", "1 ** ".repeat(n))), 1);
        assert_eq!(calc(&format!("{}1", "! ".repeat((n - 1) & !1))), 1);
        // A chain of variables, each naming the next: one level each.
        let mut vars: HashMap<String, String> = (1..n)
            .map(|i| (format!("v{i}"), format!("v{}", i - 1)))
            .collect();
        vars.insert("v0".into(), "1".into());
        assert_eq!(eval(&format!("v{}", n - 1), &mut vars), Ok(1));
        vars.insert("v0".into(), "v0".into());
        assert!(eval("v0", &mut vars).is_err());
    }

    #[test]
    fn checks() {
        assert!(check("5 > 3"));
        assert!(check(" n "));
        assert!(check("i++"));
        assert!(check("1 / 0"));
        assert!(!check("fn () (prn \"hi\")"));
        assert!(!check("1 +"));
    }
}
