//! Arithmetic expansion, `$((...))` (POSIX 2.6.4), and bash's `((...))` command.
//!
//! The expression has already had its parameter expansions, command substitutions and quotes
//! done; this evaluates what is left.  Integers are signed 64-bit and wrap on overflow, as in
//! bash.  The operators are C's, as POSIX lists them, plus bash's `**`, `++`, `--` and `,`.
//! A variable's value that is not a number is evaluated as an expression, as bash does
//! (x='y + 1'), and an unset or empty variable is 0.

/// Where variables are read and set.
pub trait Vars {
    fn get(&self, name: &str) -> Option<String>;
    fn set(&mut self, name: &str, value: i64) -> Result<(), String>;
}

/// Evaluate an expression.  An empty expression is 0.
pub fn eval(text: &str, vars: &mut dyn Vars) -> Result<i64, String> {
    eval_depth(text, vars, 0)
}

/// How deeply variables can refer to expressions (x=y, y=x would never end).
const MAX_DEPTH: usize = 64;

fn eval_depth(text: &str, vars: &mut dyn Vars, depth: usize) -> Result<i64, String> {
    if depth > MAX_DEPTH {
        return Err(format!(
            "{}: expression recursion level exceeded",
            text.trim()
        ));
    }
    let tokens = tokenize(text)?;
    let mut parser = Parser {
        text,
        tokens,
        pos: 0,
        vars,
        depth,
    };
    if parser.tokens.is_empty() {
        return Ok(0);
    }
    let value = parser.comma(true)?;
    match parser.tokens.get(parser.pos) {
        None => Ok(value.value),
        Some(_) => Err(parser.error("arithmetic syntax error in expression")),
    }
}

#[derive(Clone, Debug, PartialEq)]
enum Token {
    Num(i64),
    Name(String),
    Op(&'static str),
}

/// Longest first, so `<<=` is not read as `<<` then `=`.
const OPS: &[&str] = &[
    "<<=", ">>=", "**", "++", "--", "<<", ">>", "<=", ">=", "==", "!=", "&&", "||", "*=", "/=",
    "%=", "+=", "-=", "&=", "^=", "|=", "+", "-", "*", "/", "%", "<", ">", "&", "^", "|", "!", "~",
    "?", ":", "=", "(", ")", ",",
];

fn tokenize(text: &str) -> Result<Vec<Token>, String> {
    let chars: Vec<char> = text.chars().collect();
    let mut tokens = Vec::new();
    let mut i = 0;
    while i < chars.len() {
        let ch = chars[i];
        if ch.is_whitespace() {
            i += 1;
        } else if ch.is_ascii_digit() {
            let start = i;
            while i < chars.len()
                && (chars[i].is_ascii_alphanumeric()
                    || chars[i] == '#'
                    || chars[i] == '_'
                    || chars[i] == '@')
            {
                i += 1;
            }
            let word: String = chars[start..i].iter().collect();
            tokens.push(Token::Num(number(&word)?));
        } else if ch.is_ascii_alphabetic() || ch == '_' {
            let start = i;
            while i < chars.len() && (chars[i].is_ascii_alphanumeric() || chars[i] == '_') {
                i += 1;
            }
            tokens.push(Token::Name(chars[start..i].iter().collect()));
        } else {
            let rest: String = chars[i..chars.len().min(i + 3)].iter().collect();
            let Some(op) = OPS.iter().find(|op| rest.starts_with(**op)) else {
                let rest: String = chars[i..].iter().collect();
                return Err(format!(
                    "{}: arithmetic syntax error: invalid arithmetic operator (error token is \"{}\")",
                    text.trim(),
                    rest.trim_end()
                ));
            };
            i += op.chars().count();
            tokens.push(Token::Op(op));
        }
    }
    Ok(tokens)
}

/// An integer constant: decimal, octal (leading 0), hex (0x), or bash's base#digits.
fn number(word: &str) -> Result<i64, String> {
    let bad = || format!("{word}: value too great for base (error token is \"{word}\")");
    let (base, digits) = if let Some((base, digits)) = word.split_once('#') {
        let base: u32 = base.parse().map_err(|_| bad())?;
        if !(2..=64).contains(&base) {
            return Err(format!(
                "{word}: invalid arithmetic base (error token is \"{word}\")"
            ));
        }
        (base, digits)
    } else if let Some(hex) = word.strip_prefix("0x").or_else(|| word.strip_prefix("0X")) {
        (16, hex)
    } else if word.len() > 1 && word.starts_with('0') {
        (8, &word[1..])
    } else {
        (10, word)
    };
    if digits.is_empty() {
        return Err(bad());
    }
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
            _ => return Err(bad()),
        };
        if digit >= base {
            return Err(bad());
        }
        value = value.wrapping_mul(base as i64).wrapping_add(digit as i64);
    }
    Ok(value)
}

/// A value, and the variable it came from (for assignment and ++/--).
struct Value {
    value: i64,
    name: Option<String>,
}

impl Value {
    fn num(value: i64) -> Self {
        Self { value, name: None }
    }
}

struct Parser<'a> {
    text: &'a str,
    tokens: Vec<Token>,
    pos: usize,
    vars: &'a mut dyn Vars,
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

impl Parser<'_> {
    /// An error at the current token, worded as bash's: the text from the token that failed
    /// (the last one at the end of the expression).
    fn error(&self, what: &str) -> String {
        let from = self.pos.min(self.tokens.len().saturating_sub(1));
        let shown = self.token_text_from(from);
        format!("{}: {what} (error token is \"{shown}\")", self.text.trim())
    }

    /// The tokens from i on, written back as text.
    fn token_text_from(&self, i: usize) -> String {
        self.tokens[i..]
            .iter()
            .map(|token| match token {
                Token::Num(n) => n.to_string(),
                Token::Name(name) => name.clone(),
                Token::Op(op) => op.to_string(),
            })
            .collect::<Vec<_>>()
            .join(" ")
    }

    fn peek_op(&self) -> Option<&'static str> {
        match self.tokens.get(self.pos) {
            Some(Token::Op(op)) => Some(op),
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

    /// The value of a variable (0 if unset or empty).  run: evaluate it (an expression in a
    /// variable is only evaluated where it is used).
    fn var(&mut self, name: &str, run: bool) -> Result<i64, String> {
        if !run {
            return Ok(0);
        }
        let value = self.vars.get(name).unwrap_or_default();
        let value = value.trim();
        if value.is_empty() {
            return Ok(0);
        }
        let negative = value.starts_with('-');
        let digits = value.trim_start_matches(['-', '+']);
        if digits.starts_with(|ch: char| ch.is_ascii_digit())
            && digits
                .chars()
                .all(|ch| ch.is_ascii_alphanumeric() || ch == '#' || ch == '@' || ch == '_')
        {
            let n = number(digits)?;
            return Ok(if negative { n.wrapping_neg() } else { n });
        }
        eval_depth(value, self.vars, self.depth + 1)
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

    fn assignment(&mut self, run: bool) -> Result<Value, String> {
        let start = self.pos;
        if let Some(Token::Name(name)) = self.tokens.get(self.pos).cloned()
            && let Some(op) = self.tokens.get(self.pos + 1).and_then(|token| match token {
                Token::Op(op) if op.ends_with('=') && !matches!(*op, "==" | "!=" | "<=" | ">=") => {
                    Some(*op)
                }
                _ => None,
            })
        {
            self.pos += 2;
            let rhs = self.assignment(run)?.value;
            let value = if op == "=" {
                rhs
            } else {
                let current = self.var(&name, run)?;
                self.binary(&op[..op.len() - 1], current, rhs, run)?
            };
            self.assign(&name, value, run)?;
            return Ok(Value::num(value));
        }
        self.pos = start;
        self.conditional(run)
    }

    /// a ? b : c, evaluating only the branch taken.
    fn conditional(&mut self, run: bool) -> Result<Value, String> {
        let cond = self.binary_level(0, run)?;
        if !self.eat("?") {
            return Ok(cond);
        }
        let yes = cond.value != 0;
        let a = self.comma(run && yes)?;
        if !self.eat(":") {
            return Err(self.error("`:' expected for conditional expression"));
        }
        // bash allows an assignment after the `:`.
        let b = self.assignment(run && !yes)?;
        Ok(Value::num(if yes { a.value } else { b.value }))
    }

    fn binary_level(&mut self, level: usize, run: bool) -> Result<Value, String> {
        if level == LEVELS.len() {
            return self.power(run);
        }
        let mut left = self.binary_level(level + 1, run)?;
        while let Some(op) = self.peek_op().filter(|op| LEVELS[level].contains(op)) {
            self.pos += 1;
            // && and || don't evaluate the right side when the left decides.
            let right_run = match op {
                "&&" => run && left.value != 0,
                "||" => run && left.value == 0,
                _ => run,
            };
            let right = self.binary_level(level + 1, right_run)?;
            left = Value::num(self.binary(op, left.value, right.value, run)?);
        }
        Ok(left)
    }

    fn binary(&self, op: &str, a: i64, b: i64, run: bool) -> Result<i64, String> {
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
            "/" | "%" if b == 0 => {
                if !run {
                    return Ok(0);
                }
                return Err(format!(
                    "{}: division by 0 (error token is \"{}\")",
                    self.text.trim(),
                    b
                ));
            }
            "/" => a.wrapping_div(b),
            "%" => a.wrapping_rem(b),
            "**" => {
                if b < 0 {
                    if !run {
                        return Ok(0);
                    }
                    return Err(format!("{}: exponent less than 0", self.text.trim()));
                }
                a.wrapping_pow(b.min(u32::MAX as i64) as u32)
            }
            _ => unreachable!("not a binary operator: {op}"),
        })
    }

    /// a ** b (right to left), above the multiplicative operators and below unary ones.
    fn power(&mut self, run: bool) -> Result<Value, String> {
        let base = self.unary(run)?;
        if self.eat("**") {
            let exponent = self.power(run)?;
            return Ok(Value::num(self.binary(
                "**",
                base.value,
                exponent.value,
                run,
            )?));
        }
        Ok(base)
    }

    fn unary(&mut self, run: bool) -> Result<Value, String> {
        let Some(op) = self.peek_op() else {
            return self.postfix(run);
        };
        match op {
            "+" | "-" | "!" | "~" => {
                self.pos += 1;
                let value = self.unary(run)?.value;
                Ok(Value::num(match op {
                    "+" => value,
                    "-" => value.wrapping_neg(),
                    "!" => (value == 0) as i64,
                    _ => !value,
                }))
            }
            "++" | "--" => {
                self.pos += 1;
                let operand = self.unary(run)?;
                let Some(name) = operand.name else {
                    return Err(self.error("arithmetic syntax error: operand expected"));
                };
                let value = if op == "++" {
                    operand.value.wrapping_add(1)
                } else {
                    operand.value.wrapping_sub(1)
                };
                self.assign(&name, value, run)?;
                Ok(Value::num(value))
            }
            _ => self.postfix(run),
        }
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
        match self.tokens.get(self.pos).cloned() {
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
                    return Err(self.error("missing `)'"));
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
    use std::collections::HashMap;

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
            ("010 + 0x10 + 2#101", 29),
            ("16#ff", 255),
            ("1, 2, 3", 3),
            ("9223372036854775807 + 1", i64::MIN),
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
        vars.insert("empty".into(), "".into());
        let mut run = |text: &str| eval(text, &mut vars);
        assert_eq!(run("x * 5"), Ok(20));
        assert_eq!(run("e * 2"), Ok(10));
        assert_eq!(run("neg + unset + empty"), Ok(-3));
        assert_eq!(run("y = x + 1"), Ok(5));
        assert_eq!(run("y += 2, y"), Ok(7));
        assert_eq!(run("y++"), Ok(7));
        assert_eq!(run("y"), Ok(8));
        assert_eq!(run("--y"), Ok(7));
        assert_eq!(run("a = b = 3"), Ok(3));
        assert_eq!(run("a <<= 2"), Ok(12));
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
        for text in [
            "1 +", "1 / 0", "5 % 0", "(1", "1 2", "08", "2 ** -1", "3 = 4", "++5", "1 ? 2", "$",
            "loop", "2#3", "1 @ 2",
        ] {
            assert!(eval(text, &mut vars).is_err(), "{text}");
        }
        assert_eq!(
            eval("1 / 0", &mut vars),
            Err("1 / 0: division by 0 (error token is \"0\")".to_string())
        );
    }
}
