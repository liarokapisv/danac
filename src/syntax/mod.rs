//! Lossless concrete syntax: lexer, resilient parser, rowan tree, typed AST.

pub mod ast;
mod grammar;
pub mod kind;
pub mod lexer;
mod parser;

pub use kind::{SyntaxKind, SyntaxNode, SyntaxToken};
pub use parser::SyntaxError;

use ast::AstNode;
use rowan::{GreenNode, TextSize};

#[derive(Debug, Clone)]
pub struct Parse {
    green: GreenNode,
    pub errors: Vec<SyntaxError>,
}

impl Parse {
    pub fn syntax(&self) -> SyntaxNode {
        SyntaxNode::new_root(self.green.clone())
    }

    pub fn tree(&self) -> ast::SourceFile {
        ast::SourceFile::cast(self.syntax()).expect("root is always SOURCE_FILE")
    }

    /// The tree in an indented, one-element-per-line form (for tests and
    /// `--emit cst`).
    pub fn debug_tree(&self) -> String {
        let mut out = String::new();
        for event in self.syntax().preorder_with_tokens() {
            match event {
                rowan::WalkEvent::Enter(element) => {
                    let depth =
                        element.ancestors().count() - usize::from(element.as_node().is_some());
                    let indent = "  ".repeat(depth);
                    match element {
                        rowan::NodeOrToken::Node(n) => {
                            out += &format!("{indent}{:?}@{:?}\n", n.kind(), n.text_range());
                        }
                        rowan::NodeOrToken::Token(t) => {
                            out += &format!(
                                "{indent}{:?}@{:?} {:?}\n",
                                t.kind(),
                                t.text_range(),
                                t.text()
                            );
                        }
                    }
                }
                rowan::WalkEvent::Leave(_) => {}
            }
        }
        for e in &self.errors {
            out += &format!("error@{:?}: {}\n", e.range, e.message);
        }
        out
    }
}

pub fn parse(text: &str) -> Parse {
    let (tokens, lex_errors) = lexer::lex(text);
    let input = parser::input_tokens(text, &tokens);
    let mut p = parser::Parser::new(&input, TextSize::of(text));
    grammar::source_file(&mut p);
    let (green, mut errors) = parser::build_tree(text, &tokens, p.finish());
    let mut all: Vec<SyntaxError> = lex_errors
        .into_iter()
        .map(|e| SyntaxError {
            range: e.range,
            message: e.message,
        })
        .collect();
    // A bad character is already reported by the lexer; the parser
    // complaining about the same token adds nothing.
    errors.retain(|e| !all.iter().any(|l| l.range == e.range));
    all.append(&mut errors);
    all.sort_by_key(|e| e.range.start());
    // After one thing goes missing, "expected X" for everything else that
    // should have followed at the same spot is noise.
    all.dedup_by(|later, first| later.range == first.range && later.range.is_empty());
    Parse { green, errors: all }
}

#[cfg(test)]
mod tests;
