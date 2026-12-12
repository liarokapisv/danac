//! Parser infrastructure, in the style of rust-analyzer.
//!
//! The grammar functions never build a tree directly. They push a flat list
//! of events (start node, consume token, finish node, error), and the sink
//! turns those events plus the full token list (trivia included) into a
//! rowan green tree. That keeps the grammar free of trivia handling, makes
//! `precede` (wrapping an already-parsed node, as the Pratt parser needs)
//! cheap, and makes the tree lossless by construction.

use super::kind::SyntaxKind::{self, *};
use super::lexer::Token;
use rowan::{GreenNode, GreenNodeBuilder, TextRange, TextSize};
use std::cell::Cell;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SyntaxError {
    pub range: TextRange,
    pub message: String,
}

/// A non-trivia token as the parser sees it, with the layout facts the
/// off-side rule needs.
#[derive(Debug, Clone, Copy)]
pub struct InputToken {
    pub kind: SyntaxKind,
    pub range: TextRange,
    /// The token is the first non-trivia token on its line.
    pub line_start: bool,
    /// Zero-based column of the token's first character (tabs stop every 8).
    pub col: u32,
}

pub fn input_tokens(text: &str, tokens: &[Token]) -> Vec<InputToken> {
    let mut out = Vec::new();
    let mut col: u32 = 0;
    let mut line_start = true;
    for token in tokens {
        let token_text = &text[token.range];
        if !token.kind.is_trivia() {
            out.push(InputToken {
                kind: token.kind,
                range: token.range,
                line_start,
                col,
            });
            line_start = false;
        }
        for ch in token_text.chars() {
            match ch {
                '\n' => {
                    col = 0;
                    line_start = true;
                }
                '\t' => col = (col / 8 + 1) * 8,
                _ => col += 1,
            }
        }
    }
    out
}

#[derive(Debug)]
pub(crate) enum Event {
    Start {
        kind: SyntaxKind,
        forward_parent: Option<u32>,
    },
    Finish,
    Token,
    Error {
        range: TextRange,
        message: String,
    },
    /// A started node that was abandoned, or that a later node took over.
    Tombstone,
}

pub struct Parser<'t> {
    tokens: &'t [InputToken],
    eof_offset: TextSize,
    pos: usize,
    events: Vec<Event>,
    fuel: Cell<u32>,
    /// Column of the statement being parsed. A token that starts a line at
    /// or left of it cannot continue that statement.
    stmt_start: Option<(usize, u32)>,
}

const FUEL: u32 = 256;

impl<'t> Parser<'t> {
    pub fn new(tokens: &'t [InputToken], text_len: TextSize) -> Self {
        Parser {
            tokens,
            eof_offset: text_len,
            pos: 0,
            events: Vec::new(),
            fuel: Cell::new(FUEL),
            stmt_start: None,
        }
    }

    pub(crate) fn finish(self) -> Vec<Event> {
        self.events
    }

    // ---- looking at tokens ----

    pub fn nth(&self, n: usize) -> SyntaxKind {
        // A grammar bug that loops without consuming input would hang the
        // compiler; this turns it into a panic instead.
        let fuel = self.fuel.get();
        assert!(fuel > 0, "parser is stuck at token {}", self.pos);
        self.fuel.set(fuel - 1);
        self.tokens.get(self.pos + n).map_or(EOF, |t| t.kind)
    }

    pub fn current(&self) -> SyntaxKind {
        self.nth(0)
    }

    pub fn at(&self, kind: SyntaxKind) -> bool {
        self.current() == kind
    }

    pub fn at_any(&self, kinds: &[SyntaxKind]) -> bool {
        kinds.contains(&self.current())
    }

    pub fn at_eof(&self) -> bool {
        self.at(EOF)
    }

    /// Whether the current token is the first on its line (EOF counts as
    /// starting a line, so that every layout block closes at the end).
    pub fn at_line_start(&self) -> bool {
        self.tokens.get(self.pos).is_none_or(|t| t.line_start)
    }

    /// Column of the current token.
    pub fn col(&self) -> u32 {
        self.tokens.get(self.pos).map_or(0, |t| t.col)
    }

    /// The off-side rule: does the current token close a layout block whose
    /// guide keyword sits at `guide` column?
    pub fn at_offside(&self, guide: u32) -> bool {
        self.at_eof() || (self.at_line_start() && self.col() <= guide)
    }

    /// Run `f` as one statement starting at the current token.
    pub fn statement<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        let saved = self.stmt_start.replace((self.pos, self.col()));
        let r = f(self);
        self.stmt_start = saved;
        r
    }

    /// The current token is on a new line that does not continue the
    /// current statement (it is not indented past the statement's start).
    pub fn at_stmt_boundary(&self) -> bool {
        self.at_eof()
            || (self.at_line_start()
                && self
                    .stmt_start
                    .is_some_and(|(pos, col)| self.pos > pos && self.col() <= col))
    }

    // ---- consuming tokens ----

    pub fn bump(&mut self) {
        assert!(!self.at_eof(), "bump at end of file");
        self.fuel.set(FUEL);
        self.pos += 1;
        self.events.push(Event::Token);
    }

    pub fn eat(&mut self, kind: SyntaxKind) -> bool {
        if self.at(kind) {
            self.bump();
            true
        } else {
            false
        }
    }

    /// Consume `kind`, or report it as missing without consuming anything.
    pub fn expect(&mut self, kind: SyntaxKind) -> bool {
        if self.eat(kind) {
            return true;
        }
        self.error(format!("expected {}", kind.describe()));
        false
    }

    // ---- errors ----

    /// Where to point an "expected ..." error. When the offending token is
    /// on a later line, the user almost always forgot something at the end
    /// of the previous one, so point there instead.
    fn error_range(&self) -> TextRange {
        if self.at_line_start() && self.pos > 0 {
            let end = self.tokens[self.pos - 1].range.end();
            return TextRange::empty(end);
        }
        self.tokens
            .get(self.pos)
            .map_or(TextRange::empty(self.eof_offset), |t| t.range)
    }

    pub fn error(&mut self, message: impl Into<String>) {
        let range = self.error_range();
        self.events.push(Event::Error {
            range,
            message: message.into(),
        });
    }

    pub fn error_at(&mut self, range: TextRange, message: impl Into<String>) {
        self.events.push(Event::Error {
            range,
            message: message.into(),
        });
    }

    /// Report an error and wrap the current token in an ERROR node, so the
    /// parser makes progress and the token stays in the tree.
    pub fn err_and_bump(&mut self, message: impl Into<String>) {
        let range = self.tokens[self.pos].range;
        self.error_at(range, message);
        let m = self.start();
        self.bump();
        m.complete(self, ERROR);
    }

    pub fn current_range(&self) -> TextRange {
        self.error_range()
    }

    // ---- nodes ----

    pub fn start(&mut self) -> Marker {
        let pos = self.events.len() as u32;
        self.events.push(Event::Start {
            kind: SyntaxKind::__LAST,
            forward_parent: None,
        });
        Marker {
            pos,
            completed: false,
        }
    }
}

#[must_use]
pub struct Marker {
    pos: u32,
    completed: bool,
}

impl Marker {
    pub fn complete(mut self, p: &mut Parser, kind: SyntaxKind) -> CompletedMarker {
        self.completed = true;
        match &mut p.events[self.pos as usize] {
            Event::Start { kind: k, .. } => *k = kind,
            _ => unreachable!(),
        }
        p.events.push(Event::Finish);
        CompletedMarker {
            pos: self.pos,
            kind,
        }
    }

    pub fn abandon(mut self, p: &mut Parser) {
        self.completed = true;
        if self.pos as usize == p.events.len() - 1 {
            p.events.pop();
        } else {
            p.events[self.pos as usize] = Event::Tombstone;
        }
    }
}

impl Drop for Marker {
    fn drop(&mut self) {
        if !self.completed && !std::thread::panicking() {
            panic!("marker dropped without being completed or abandoned");
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct CompletedMarker {
    pos: u32,
    kind: SyntaxKind,
}

impl CompletedMarker {
    pub fn kind(&self) -> SyntaxKind {
        self.kind
    }

    /// Start a new node that will become the parent of this one.
    pub fn precede(self, p: &mut Parser) -> Marker {
        let new = p.start();
        match &mut p.events[self.pos as usize] {
            Event::Start { forward_parent, .. } => *forward_parent = Some(new.pos - self.pos),
            _ => unreachable!(),
        }
        new
    }
}

/// Build the green tree. `tokens` is the full lexer output, trivia included.
pub(crate) fn build_tree(
    text: &str,
    tokens: &[Token],
    mut events: Vec<Event>,
) -> (GreenNode, Vec<SyntaxError>) {
    let mut builder = GreenNodeBuilder::new();
    let mut errors = Vec::new();
    let mut tok = 0usize;
    let mut depth = 0usize;

    let flush_trivia = |builder: &mut GreenNodeBuilder, tok: &mut usize| {
        while let Some(t) = tokens.get(*tok) {
            if !t.kind.is_trivia() {
                break;
            }
            builder.token(t.kind.into(), &text[t.range]);
            *tok += 1;
        }
    };

    let mut forward_kinds = Vec::new();
    for i in 0..events.len() {
        match std::mem::replace(&mut events[i], Event::Tombstone) {
            Event::Start {
                kind,
                forward_parent,
            } => {
                // Follow the chain of `precede`d parents; the outermost one
                // has to be opened first.
                forward_kinds.push(kind);
                let mut idx = i;
                let mut fp = forward_parent;
                while let Some(delta) = fp {
                    idx += delta as usize;
                    fp = match std::mem::replace(&mut events[idx], Event::Tombstone) {
                        Event::Start {
                            kind,
                            forward_parent,
                        } => {
                            forward_kinds.push(kind);
                            forward_parent
                        }
                        _ => unreachable!(),
                    };
                }
                for kind in forward_kinds.drain(..).rev() {
                    if depth > 0 {
                        flush_trivia(&mut builder, &mut tok);
                    }
                    builder.start_node(kind.into());
                    depth += 1;
                }
            }
            Event::Finish => {
                depth -= 1;
                if depth == 0 {
                    flush_trivia(&mut builder, &mut tok);
                }
                builder.finish_node();
            }
            Event::Token => {
                flush_trivia(&mut builder, &mut tok);
                let t = tokens[tok];
                builder.token(t.kind.into(), &text[t.range]);
                tok += 1;
            }
            Event::Error { range, message } => errors.push(SyntaxError { range, message }),
            Event::Tombstone => {}
        }
    }
    (builder.finish(), errors)
}
