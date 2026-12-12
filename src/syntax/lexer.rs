//! A lossless lexer: every byte of the input ends up in exactly one token,
//! including whitespace, comments and characters it does not understand.
//! Malformed literals are still tokens; the lexer reports them separately.

use super::kind::SyntaxKind::{self, *};
use rowan::{TextRange, TextSize};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Token {
    pub kind: SyntaxKind,
    pub range: TextRange,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LexError {
    pub range: TextRange,
    pub message: String,
}

pub fn lex(text: &str) -> (Vec<Token>, Vec<LexError>) {
    let mut lexer = Lexer {
        text,
        bytes: text.as_bytes(),
        pos: 0,
        tokens: Vec::new(),
        errors: Vec::new(),
    };
    lexer.run();
    (lexer.tokens, lexer.errors)
}

struct Lexer<'a> {
    text: &'a str,
    bytes: &'a [u8],
    pos: usize,
    tokens: Vec<Token>,
    errors: Vec<LexError>,
}

impl Lexer<'_> {
    fn peek(&self, n: usize) -> Option<u8> {
        self.bytes.get(self.pos + n).copied()
    }

    fn range(start: usize, end: usize) -> TextRange {
        TextRange::new(TextSize::from(start as u32), TextSize::from(end as u32))
    }

    fn error(&mut self, start: usize, end: usize, message: impl Into<String>) {
        self.errors.push(LexError {
            range: Self::range(start, end),
            message: message.into(),
        });
    }

    fn run(&mut self) {
        while self.pos < self.bytes.len() {
            let start = self.pos;
            let kind = self.token();
            debug_assert!(self.pos > start, "lexer made no progress");
            self.tokens.push(Token {
                kind,
                range: Self::range(start, self.pos),
            });
        }
    }

    fn token(&mut self) -> SyntaxKind {
        let start = self.pos;
        let c = self.bytes[self.pos];
        match c {
            b' ' | b'\t' | b'\n' | b'\r' | b'\x0c' => {
                while matches!(self.peek(0), Some(b' ' | b'\t' | b'\n' | b'\r' | b'\x0c')) {
                    self.pos += 1;
                }
                WHITESPACE
            }
            b'#' => {
                while !matches!(self.peek(0), None | Some(b'\n')) {
                    self.pos += 1;
                }
                LINE_COMMENT
            }
            b'(' if self.peek(1) == Some(b'*') => self.block_comment(),
            b'a'..=b'z' | b'A'..=b'Z' => {
                while matches!(
                    self.peek(0),
                    Some(b'a'..=b'z' | b'A'..=b'Z' | b'0'..=b'9' | b'_')
                ) {
                    self.pos += 1;
                }
                SyntaxKind::from_keyword(&self.text[start..self.pos]).unwrap_or(IDENT)
            }
            b'0'..=b'9' => {
                while matches!(self.peek(0), Some(b'0'..=b'9')) {
                    self.pos += 1;
                }
                INT_NUMBER
            }
            b'\'' => self.quoted(b'\'', CHAR, "character literal"),
            b'"' => self.quoted(b'"', STRING, "string literal"),
            _ => {
                self.pos += 1;
                let two = |s: &mut Self, k| {
                    s.pos += 1;
                    k
                };
                match (c, self.peek(0)) {
                    (b'<', Some(b'>')) => two(self, NEQ),
                    (b'<', Some(b'=')) => two(self, LTEQ),
                    (b'>', Some(b'=')) => two(self, GTEQ),
                    (b':', Some(b'=')) => two(self, COLON_EQ),
                    (b'+', _) => PLUS,
                    (b'-', _) => MINUS,
                    (b'*', _) => STAR,
                    (b'/', _) => SLASH,
                    (b'%', _) => PERCENT,
                    (b'!', _) => BANG,
                    (b'&', _) => AMP,
                    (b'|', _) => PIPE,
                    (b'=', _) => EQ,
                    (b'<', _) => LT,
                    (b'>', _) => GT,
                    (b'(', _) => L_PAREN,
                    (b')', _) => R_PAREN,
                    (b'[', _) => L_BRACK,
                    (b']', _) => R_BRACK,
                    (b',', _) => COMMA,
                    (b':', _) => COLON,
                    _ => {
                        // Swallow a whole UTF-8 character so ranges stay on char boundaries.
                        while self.pos < self.bytes.len() && !self.text.is_char_boundary(self.pos) {
                            self.pos += 1;
                        }
                        let ch = &self.text[start..self.pos];
                        self.error(
                            start,
                            self.pos,
                            format!("unexpected character `{}`", ch.escape_debug()),
                        );
                        ERROR_TOKEN
                    }
                }
            }
        }
    }

    /// `(* ... *)`, which nests.
    fn block_comment(&mut self) -> SyntaxKind {
        let start = self.pos;
        self.pos += 2;
        let mut depth = 1;
        while depth > 0 {
            match (self.peek(0), self.peek(1)) {
                (None, _) => {
                    self.error(start, start + 2, "unterminated block comment");
                    break;
                }
                (Some(b'('), Some(b'*')) => {
                    depth += 1;
                    self.pos += 2;
                }
                (Some(b'*'), Some(b')')) => {
                    depth -= 1;
                    self.pos += 2;
                }
                _ => self.pos += 1,
            }
        }
        BLOCK_COMMENT
    }

    /// A character or string literal. Escapes are only skipped over here;
    /// they are decoded (and checked) when the literal's value is needed.
    fn quoted(&mut self, quote: u8, kind: SyntaxKind, what: &str) -> SyntaxKind {
        let start = self.pos;
        self.pos += 1;
        loop {
            match self.peek(0) {
                None | Some(b'\n') => {
                    self.error(start, self.pos, format!("unterminated {what}"));
                    break;
                }
                Some(b'\\') if self.peek(1).is_some_and(|c| c != b'\n') => self.pos += 2,
                Some(c) if c == quote => {
                    self.pos += 1;
                    break;
                }
                Some(_) => self.pos += 1,
            }
        }
        while self.pos < self.bytes.len() && !self.text.is_char_boundary(self.pos) {
            self.pos += 1;
        }
        kind
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn kinds(text: &str) -> Vec<(SyntaxKind, &str)> {
        let (tokens, errors) = lex(text);
        assert!(errors.is_empty(), "{errors:?}");
        tokens.iter().map(|t| (t.kind, &text[t.range])).collect()
    }

    #[test]
    fn lossless() {
        let text =
            "def main # hi\n  (* a (* nested *) comment *) x := 'a' + \"s\\\"t\" <> 1 <= 2\n";
        let (tokens, _) = lex(text);
        let rebuilt: String = tokens.iter().map(|t| &text[t.range]).collect();
        assert_eq!(rebuilt, text);
    }

    #[test]
    fn operators() {
        let ks: Vec<_> = kinds("<><=>=:=:<>").into_iter().map(|(k, _)| k).collect();
        assert_eq!(ks, vec![NEQ, LTEQ, GTEQ, COLON_EQ, COLON, NEQ]);
    }

    #[test]
    fn errors_are_tokens() {
        let (tokens, errors) = lex("x @ 'a");
        assert_eq!(
            tokens.iter().map(|t| t.kind).collect::<Vec<_>>(),
            vec![IDENT, WHITESPACE, ERROR_TOKEN, WHITESPACE, CHAR]
        );
        assert_eq!(errors.len(), 2);
    }
}
