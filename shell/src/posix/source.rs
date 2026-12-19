//! What the parser reads: the script's text, with the text of each alias being substituted
//! stacked on it (as bash reads aliases), and here-document bodies read where they are.
//!
//! The text is never changed.  Line continuations (backslash-newlines) are skipped as
//! characters are read, except where they are text: in single quotes, `$'...'`, comments and
//! quoted here-documents, which the parser reads with `bump_raw`.  A backslash that quotes the
//! next character (`\\` then a newline) is not a continuation: the source keeps track of that.
//! Positions are byte offsets.

use std::cell::Cell;
use std::rc::Rc;

/// A frame's text: the script's own (borrowed), or an alias's.
#[derive(Clone, Debug)]
enum Text<'a> {
    Script(&'a str),
    Alias(Rc<str>),
}

impl Text<'_> {
    fn as_str(&self) -> &str {
        match self {
            Text::Script(text) => text,
            Text::Alias(text) => text,
        }
    }
}

#[derive(Clone, Debug)]
struct Frame<'a> {
    text: Text<'a>,
    pos: usize,
    end: usize,
    /// Tells frames apart (see Source::here).
    id: u32,
    /// None if positions in the frame are the script's; else the script position of the word
    /// the alias the text comes from was substituted for.
    origin: Option<usize>,
    /// The alias this is the text of, and whether that text ends with a blank.
    alias: Option<(Rc<str>, bool)>,
    /// A here-document body read in place: its text ends at end.  Only the parser removes it.
    body: bool,
}

/// Where the next character comes from, to tell later if reading stayed in one frame.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct Spot {
    pub(super) frames: usize,
    pub(super) pos: usize,
}

/// What push_body saves.
pub(super) struct Saved {
    frames: usize,
    escaped: bool,
    last: Option<(char, bool)>,
}

/// The input of a parse.  Cloning it marks a place to go back to (see Parser::try_arith).
#[derive(Clone, Debug)]
pub(super) struct Source<'a> {
    /// The script first; an alias's text above the place it was substituted.
    frames: Vec<Frame<'a>>,
    /// The last character read was a backslash that quotes the next one.
    escaped: bool,
    /// The last character read, and whether it was the script's own (not an alias's).
    last: Option<(char, bool)>,
    /// The text of an alias that ended with a blank was used up: the next word is checked for
    /// an alias too.
    after_blank_alias: bool,
    /// A line continuation at the end of the script was skipped (by reading or looking ahead):
    /// the token there may go on in more text.
    continued_at_end: Cell<bool>,
    /// How many line continuations reading skipped.
    continuations: usize,
}

impl<'a> Source<'a> {
    pub(super) fn new(text: &'a str) -> Self {
        let mut source = Self {
            frames: vec![Frame {
                text: Text::Script(text),
                pos: 0,
                end: text.len(),
                id: 0,
                origin: None,
                alias: None,
                body: false,
            }],
            escaped: false,
            last: None,
            after_blank_alias: false,
            continued_at_end: Cell::new(false),
            continuations: 0,
        };
        source.normalize();
        source
    }

    /// The frame the next character comes from: the top one, or one under it if it is used up
    /// (but not past a here-document body's end).
    fn current(&self) -> Option<usize> {
        let mut i = self.frames.len() - 1;
        loop {
            let frame = &self.frames[i];
            if frame.pos < frame.end {
                return Some(i);
            }
            if frame.body || i == 0 {
                return None;
            }
            i -= 1;
        }
    }

    #[inline]
    pub(super) fn peek(&self) -> Option<char> {
        let top = &self.frames[self.frames.len() - 1];
        if top.pos < top.end {
            let byte = top.text.as_str().as_bytes()[top.pos];
            if byte.is_ascii() {
                return Some(byte as char);
            }
        }
        let frame = &self.frames[self.current()?];
        let text = frame.text.as_str();
        match text.as_bytes()[frame.pos] {
            byte if byte.is_ascii() => Some(byte as char),
            _ => text[frame.pos..frame.end].chars().next(),
        }
    }

    /// The characters from the next one on, line continuations skipped.
    pub(super) fn ahead(&self) -> Ahead<'_, 'a> {
        let top = self.frames.len() - 1;
        Ahead {
            source: self,
            frame: top,
            pos: self.frames[top].pos,
            escaped: self.escaped,
        }
    }

    /// The text from the next character to the end of the frame it is in, as written (line
    /// continuations not skipped); empty after a quoting backslash.  For text that is read
    /// whole when it ends in the frame (see skip_text).
    pub(super) fn rest_of_frame(&self) -> &str {
        match self.current() {
            Some(i) if !self.escaped => {
                let frame = &self.frames[i];
                &frame.text.as_str()[frame.pos..frame.end]
            }
            _ => "",
        }
    }

    /// Read the next n bytes of rest_of_frame at once, as bump would: text with no backslash,
    /// followed in the frame by a character that isn't one.
    pub(super) fn skip_text(&mut self, n: usize) {
        self.settle();
        let top = self.frames.len() - 1;
        let frame = &mut self.frames[top];
        debug_assert!(frame.pos + n < frame.end);
        let text = &frame.text.as_str()[frame.pos..frame.pos + n];
        debug_assert!(
            !text.contains('\\') && frame.text.as_str().as_bytes()[frame.pos + n] != b'\\'
        );
        if let Some(ch) = text.chars().next_back() {
            self.last = Some((ch, frame.origin.is_none()));
            self.escaped = false;
        }
        frame.pos += n;
    }

    pub(super) fn peek_at(&self, offset: usize) -> Option<char> {
        self.ahead().nth(offset)
    }

    pub(super) fn looking_at(&self, text: &str) -> bool {
        let mut ahead = self.ahead();
        text.chars().all(|ch| ahead.next() == Some(ch))
    }

    /// Take the used-up alias texts off the top.  They are kept until then: an alias isn't
    /// substituted in its own text, up to the end of the word that ends it.
    pub(super) fn settle(&mut self) {
        while self.frames.len() > 1 {
            let frame = &self.frames[self.frames.len() - 1];
            if frame.pos < frame.end || frame.body {
                break;
            }
            if let Some((_, true)) = frame.alias {
                self.after_blank_alias = true;
            }
            self.frames.pop();
        }
    }

    /// Read a character (outside quotes: then line continuations after it are skipped).
    #[inline]
    pub(super) fn bump(&mut self) {
        self.read(true);
    }

    /// Read a character where line continuations are text (in '...', a comment, ...).
    #[inline]
    pub(super) fn bump_raw(&mut self) {
        self.read(false);
    }

    pub(super) fn bump_n(&mut self, n: usize) {
        for _ in 0..n {
            self.read(true);
        }
    }

    #[inline]
    fn read(&mut self, cooked: bool) {
        // Most often: an ASCII character of the top frame's, not a backslash, and no line
        // continuation after it.
        let top = self.frames.len() - 1;
        let frame = &mut self.frames[top];
        if frame.pos < frame.end {
            let bytes = frame.text.as_str().as_bytes();
            let byte = bytes[frame.pos];
            // (Not the frame's last: a continuation can start in the text under it.)
            if byte.is_ascii()
                && byte != b'\\'
                && frame.pos + 1 < frame.end
                && bytes[frame.pos + 1] != b'\\'
            {
                frame.pos += 1;
                self.last = Some((byte as char, frame.origin.is_none()));
                self.escaped = false;
                return;
            }
        }
        self.settle();
        let Some(i) = self.current() else {
            return;
        };
        let frame = &mut self.frames[i];
        let Some(ch) = frame.text.as_str()[frame.pos..frame.end].chars().next() else {
            return;
        };
        frame.pos += ch.len_utf8();
        self.last = Some((ch, frame.origin.is_none()));
        if cooked && ch == '\\' && !self.escaped {
            self.escaped = true;
        } else {
            self.escaped = false;
            if cooked {
                self.normalize();
            }
        }
    }

    /// Skip the line continuations at the next character.  One can start at the end of an
    /// alias's text (`alias c='echo \\'`) and end in the text under it, as in bash and dash.
    pub(super) fn normalize(&mut self) {
        while let Some(i) = self.current() {
            let frame = &self.frames[i];
            let bytes = frame.text.as_str().as_bytes();
            if frame.pos >= frame.end || bytes[frame.pos] != b'\\' {
                return;
            }
            if frame.pos + 1 < frame.end {
                if bytes[frame.pos + 1] != b'\n' {
                    return;
                }
                self.frames[i].pos += 2;
            } else {
                match self.after(i) {
                    Some((j, pos)) if self.frames[j].text.as_str().as_bytes()[pos] == b'\n' => {
                        self.frames[i].pos = self.frames[i].end;
                        self.frames[j].pos = pos + 1;
                    }
                    _ => return,
                }
            }
            self.continuations += 1;
            if self.current().is_none_or(|i| i == 0) && self.frames[0].pos == self.frames[0].end {
                self.continued_at_end.set(true);
            }
        }
    }

    /// Where the text goes on after frame i's: the frame under it with text left, and its
    /// position (not past a here-document body's end).
    fn after(&self, mut i: usize) -> Option<(usize, usize)> {
        loop {
            if self.frames[i].body || i == 0 {
                return None;
            }
            i -= 1;
            let frame = &self.frames[i];
            if frame.pos < frame.end {
                return Some((i, frame.pos));
            }
        }
    }

    /// Read an alias's text next, in place of the word at origin (a script position).
    pub(super) fn push_alias(&mut self, name: &str, value: String, origin: usize, id: u32) {
        let blank = value.ends_with([' ', '\t']);
        let end = value.len();
        self.frames.push(Frame {
            text: Text::Alias(value.into()),
            pos: 0,
            end,
            id,
            origin: Some(origin),
            alias: Some((name.into(), blank)),
            body: false,
        });
        self.escaped = false;
        self.normalize();
    }

    /// Is name's alias being substituted (its text is on the stack)?
    pub(super) fn alias_active(&self, name: &str) -> bool {
        self.frames.iter().any(|frame| {
            frame
                .alias
                .as_ref()
                .is_some_and(|(alias, _)| &**alias == name)
        })
    }

    /// Read the top frame's text from start up to end (a here-document body) as if it were all
    /// there is.  Then pop_body goes on from where the top frame is now.
    pub(super) fn push_body(&mut self, start: usize, end: usize, id: u32) -> Saved {
        let saved = Saved {
            frames: self.frames.len(),
            escaped: self.escaped,
            last: self.last,
        };
        let top = self.frames.last().expect("the script's frame");
        let frame = Frame {
            text: top.text.clone(),
            pos: start,
            end,
            id,
            origin: top.origin,
            alias: None,
            body: true,
        };
        self.frames.push(frame);
        self.escaped = false;
        saved
    }

    pub(super) fn pop_body(&mut self, saved: Saved) {
        self.frames.truncate(saved.frames);
        self.escaped = saved.escaped;
        self.last = saved.last;
    }

    pub(super) fn spot(&self) -> Spot {
        Spot {
            frames: self.frames.len(),
            pos: self.frames[self.frames.len() - 1].pos,
        }
    }

    /// The text read since spot, if it is all in one frame's text.
    pub(super) fn text_since(&self, spot: Spot) -> Option<&str> {
        let top = &self.frames[self.frames.len() - 1];
        (self.frames.len() == spot.frames && spot.pos <= top.pos)
            .then(|| &top.text.as_str()[spot.pos..top.pos])
    }

    /// The next character's place, to tell it from other places (see Parser::not_arith).
    pub(super) fn here(&self) -> (u32, usize) {
        let frame = &self.frames[self.current().unwrap_or(self.frames.len() - 1)];
        (frame.id, frame.pos)
    }

    /// The script position of the next character (for an alias's text, of the alias's word).
    pub(super) fn script_pos(&self) -> usize {
        let frame = &self.frames[self.current().unwrap_or(self.frames.len() - 1)];
        frame.origin.unwrap_or(frame.pos)
    }

    /// How much of the script was read.
    pub(super) fn script_read(&self) -> usize {
        self.frames[0].pos
    }

    pub(super) fn script(&self) -> &'a str {
        match self.frames[0].text {
            Text::Script(text) => text,
            Text::Alias(_) => unreachable!("the first frame is the script's"),
        }
    }

    /// Is the next character the script's own (not an alias's)?
    pub(super) fn in_script(&self) -> bool {
        self.current()
            .is_none_or(|i| self.frames[i].origin.is_none())
    }

    /// Was the last character read a newline of the script's own?
    pub(super) fn after_script_newline(&self) -> bool {
        self.last == Some(('\n', true))
    }

    /// Has anything been read?
    pub(super) fn started(&self) -> bool {
        self.last.is_some()
    }

    /// Is all the text read (not just a here-document body's)?
    pub(super) fn at_script_end(&self) -> bool {
        self.frames
            .iter()
            .all(|frame| frame.pos >= frame.end && !frame.body)
    }

    pub(super) fn continued_at_end(&self) -> bool {
        self.continued_at_end.get()
    }

    pub(super) fn continuations(&self) -> usize {
        self.continuations
    }

    pub(super) fn take_after_blank_alias(&mut self) -> bool {
        std::mem::take(&mut self.after_blank_alias)
    }
}

/// See Source::ahead.
pub(super) struct Ahead<'s, 'a> {
    source: &'s Source<'a>,
    frame: usize,
    pos: usize,
    escaped: bool,
}

impl Ahead<'_, '_> {
    /// Where the text goes on after the current frame's (see Source::after).
    fn after_frame(&self) -> Option<(usize, usize)> {
        let mut i = self.frame;
        loop {
            if self.source.frames[i].body || i == 0 {
                return None;
            }
            i -= 1;
            let frame = &self.source.frames[i];
            if frame.pos < frame.end {
                return Some((i, frame.pos));
            }
        }
    }
}

impl Iterator for Ahead<'_, '_> {
    type Item = char;

    #[inline]
    fn next(&mut self) -> Option<char> {
        loop {
            let frame = &self.source.frames[self.frame];
            if self.pos >= frame.end {
                if frame.body || self.frame == 0 {
                    return None;
                }
                self.frame -= 1;
                self.pos = self.source.frames[self.frame].pos;
                continue;
            }
            let bytes = frame.text.as_str().as_bytes();
            let byte = bytes[self.pos];
            if byte == b'\\' && !self.escaped {
                // A line continuation, in this frame's text or (at its end) into the text under
                // it (see Source::normalize).
                let next = if self.pos + 1 < frame.end {
                    Some((self.frame, self.pos + 1))
                } else {
                    self.after_frame()
                };
                if let Some((i, pos)) = next
                    && self.source.frames[i].text.as_str().as_bytes()[pos] == b'\n'
                {
                    self.frame = i;
                    self.pos = pos + 1;
                    if self.frame == 0 && self.pos == self.source.frames[0].end {
                        self.source.continued_at_end.set(true);
                    }
                    continue;
                }
            }
            if byte.is_ascii() {
                self.pos += 1;
                self.escaped = byte == b'\\' && !self.escaped;
                return Some(byte as char);
            }
            let ch = frame.text.as_str()[self.pos..frame.end].chars().next()?;
            self.pos += ch.len_utf8();
            self.escaped = ch == '\\' && !self.escaped;
            return Some(ch);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn read_all(source: &mut Source) -> String {
        let mut text = String::new();
        while let Some(ch) = source.peek() {
            text.push(ch);
            source.bump();
        }
        text
    }

    #[test]
    fn continuations() {
        let mut source = Source::new("\\\na\\\nb\\\\\nc\\\n");
        assert_eq!(source.ahead().collect::<String>(), "ab\\\\\nc");
        assert_eq!(read_all(&mut source), "ab\\\\\nc");
        assert!(source.continued_at_end());
        assert_eq!(source.continuations(), 3);
        // Raw: kept.
        let mut source = Source::new("'a\\\nb'");
        source.bump_raw();
        let mut text = String::new();
        while let Some(ch) = source.peek() {
            text.push(ch);
            source.bump_raw();
        }
        assert_eq!(text, "a\\\nb'");
    }

    #[test]
    fn aliases() {
        let mut source = Source::new("x;y");
        source.bump();
        source.push_alias("x", "ab ".into(), 0, 1);
        assert!(source.alias_active("x"));
        assert_eq!(source.ahead().collect::<String>(), "ab ;y");
        assert!(!source.in_script());
        source.bump_n(3);
        // Used up, but kept until settled.
        assert!(source.alias_active("x"));
        assert_eq!(source.peek(), Some(';'));
        source.settle();
        assert!(!source.alias_active("x"));
        assert!(source.take_after_blank_alias());
        assert_eq!(read_all(&mut source), ";y");
        assert_eq!(source.script_read(), 3);
        // A line continuation from the end of an alias's text into the script's.
        for (value, read) in [("a\\", "ab"), ("a\\\\", "a\\\\\nb")] {
            let mut source = Source::new("x\nb");
            source.bump();
            source.push_alias("x", value.into(), 0, 1);
            assert_eq!(source.ahead().collect::<String>(), read, "{value:?}");
            assert_eq!(read_all(&mut source), read, "{value:?}");
        }
        let mut source = Source::new("x\n");
        source.bump();
        source.push_alias("x", "\\".into(), 0, 1);
        assert_eq!(source.peek(), None);
        assert!(source.continued_at_end());
    }

    #[test]
    fn bodies() {
        let mut source = Source::new("ab\ncd\nE\nx");
        source.bump_n(8);
        let saved = source.push_body(3, 6, 1);
        assert_eq!(read_all(&mut source), "cd\n");
        assert_eq!(source.peek(), None);
        assert!(!source.at_script_end());
        source.pop_body(saved);
        assert_eq!(source.peek(), Some('x'));
    }
}
