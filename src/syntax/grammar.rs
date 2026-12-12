//! The Dana grammar as a hand-written recursive-descent parser.
//!
//! Two design choices worth knowing about:
//!
//! * **Layout is decided here, from token columns.** A block without
//!   `begin`/`end` ends at the first token that starts a line at or left of
//!   the column of its guide keyword (`def`, `if`, `elif`, `else`, `loop`).
//!   No virtual tokens are inserted, so the tree stays lossless.
//! * **Conditions and expressions share one Pratt parser.** The grammar
//!   overlaps (`(cond)` vs `(expr)`), so the parser accepts both everywhere
//!   and the type checker decides which is which. Errors like "a comparison
//!   can't be used as a value" come out much better that way.
//!
//! Every function makes progress or reports an error, never both silently;
//! unknown tokens end up in `ERROR` nodes and parsing carries on.

use super::kind::SyntaxKind::{self, *};
use super::parser::{CompletedMarker, Parser};

pub fn source_file(p: &mut Parser) {
    let m = p.start();
    if !p.at(DEF_KW) {
        p.error("expected the program's main function (`def ...`)");
    }
    while !p.at_eof() {
        match p.current() {
            DEF_KW => func_def(p),
            DECL_KW => func_decl(p),
            VAR_KW => var_def(p),
            _ => p.err_and_bump("expected a function definition"),
        }
    }
    m.complete(p, SOURCE_FILE);
}

// ---------------------------------------------------------------------------
// Definitions
// ---------------------------------------------------------------------------

fn func_def(p: &mut Parser) {
    let guide = p.col();
    let m = p.start();
    p.bump(); // def
    header(p);
    local_defs(p);
    block(p, guide);
    m.complete(p, FUNC_DEF);
}

fn local_defs(p: &mut Parser) {
    loop {
        match p.current() {
            DEF_KW => func_def(p),
            DECL_KW => func_decl(p),
            VAR_KW => var_def(p),
            _ => break,
        }
    }
}

fn func_decl(p: &mut Parser) {
    let m = p.start();
    p.bump(); // decl
    header(p);
    m.complete(p, FUNC_DECL);
}

fn header(p: &mut Parser) {
    let m = p.start();
    name(p, "expected a function name");
    if p.at(IS_KW) {
        let r = p.start();
        p.bump();
        ty(p);
        r.complete(p, RET_TYPE);
    }
    if p.at(COLON) {
        let l = p.start();
        p.bump();
        param_group(p);
        while p.eat(COMMA) {
            param_group(p);
        }
        l.complete(p, PARAM_LIST);
    }
    m.complete(p, HEADER);
}

fn param_group(p: &mut Parser) {
    let m = p.start();
    if !p.at(IDENT) {
        p.error("expected a parameter name");
    }
    while p.at(IDENT) {
        name(p, "");
    }
    if p.expect(AS_KW) {
        ty(p);
    }
    m.complete(p, PARAM_GROUP);
}

fn var_def(p: &mut Parser) {
    let m = p.start();
    p.bump(); // var
    if !p.at(IDENT) {
        p.error("expected a variable name");
    }
    while p.at(IDENT) {
        name(p, "");
    }
    if p.expect(IS_KW) {
        ty(p);
    }
    m.complete(p, VAR_DEF);
}

/// `[ref] (int | byte) ([n] | [])*`. Which combinations are allowed where is
/// checked later, so a misplaced `ref` or `[]` gets a precise message.
fn ty(p: &mut Parser) {
    let m = p.start();
    p.eat(REF_KW);
    if !p.eat(INT_KW) && !p.eat(BYTE_KW) {
        p.error("expected a type (`int` or `byte`)");
    }
    while p.at(L_BRACK) {
        let d = p.start();
        p.bump();
        p.eat(INT_NUMBER);
        p.expect(R_BRACK);
        d.complete(p, DIM);
    }
    m.complete(p, TYPE);
}

fn name(p: &mut Parser, missing: &str) {
    if p.at(IDENT) {
        let m = p.start();
        p.bump();
        m.complete(p, NAME);
    } else {
        p.error(missing.to_owned());
    }
}

fn name_ref(p: &mut Parser) {
    let m = p.start();
    p.bump();
    m.complete(p, NAME_REF);
}

// ---------------------------------------------------------------------------
// Blocks and statements
// ---------------------------------------------------------------------------

const STMT_START: &[SyntaxKind] = &[
    SKIP_KW,
    EXIT_KW,
    RETURN_KW,
    BREAK_KW,
    CONTINUE_KW,
    IF_KW,
    LOOP_KW,
    IDENT,
    STRING,
];
const DEF_START: &[SyntaxKind] = &[DEF_KW, DECL_KW, VAR_KW];

fn block(p: &mut Parser, guide: u32) {
    let m = p.start();
    if p.at(BEGIN_KW) {
        p.bump();
        let mut n = 0;
        while !p.at(END_KW) && !p.at_eof() {
            if block_item(p) {
                n += 1;
            }
        }
        if n == 0 {
            p.error("expected a statement");
        }
        p.expect(END_KW);
    } else {
        let mut n = 0;
        while !p.at_offside(guide) && !p.at_any(&[ELIF_KW, ELSE_KW, END_KW]) {
            if block_item(p) {
                n += 1;
            }
        }
        if n == 0 {
            p.error("expected an indented block of statements, or `begin`");
        }
    }
    m.complete(p, BLOCK);
}

/// One statement, or recovery from something that isn't one.
/// Returns whether a statement was parsed.
fn block_item(p: &mut Parser) -> bool {
    if p.at_any(STMT_START) {
        p.statement(stmt);
        true
    } else if p.at_any(DEF_START) {
        // A definition after the first statement. Parse it whole, so the
        // rest of the function still makes sense, but flag it.
        let range = p.current_range();
        p.error_at(
            range,
            "definitions must come before the function's statements",
        );
        let m = p.start();
        match p.current() {
            DEF_KW => func_def(p),
            DECL_KW => func_decl(p),
            _ => var_def(p),
        }
        m.complete(p, ERROR);
        false
    } else {
        p.err_and_bump("expected a statement");
        false
    }
}

fn stmt(p: &mut Parser) {
    match p.current() {
        SKIP_KW => simple(p, SKIP_STMT),
        EXIT_KW => simple(p, EXIT_STMT),
        RETURN_KW => {
            let m = p.start();
            p.bump();
            p.expect(COLON);
            expr(p);
            m.complete(p, RETURN_STMT);
        }
        BREAK_KW | CONTINUE_KW => {
            let kind = if p.at(BREAK_KW) {
                BREAK_STMT
            } else {
                CONTINUE_STMT
            };
            let m = p.start();
            p.bump();
            if p.eat(COLON) {
                if p.at(IDENT) {
                    name_ref(p);
                } else {
                    p.error("expected a loop label");
                }
            }
            m.complete(p, kind);
        }
        IF_KW => if_stmt(p),
        LOOP_KW => {
            let guide = p.col();
            let m = p.start();
            p.bump();
            if p.at(IDENT) {
                name(p, "");
            }
            p.expect(COLON);
            block(p, guide);
            m.complete(p, LOOP_STMT);
        }
        IDENT if p.nth(1) == COLON => {
            let m = p.start();
            name_ref(p);
            p.bump(); // :
            let args = p.start();
            expr(p);
            while p.eat(COMMA) {
                expr(p);
            }
            args.complete(p, ARG_LIST);
            m.complete(p, CALL_STMT);
        }
        _ => {
            // Assignment, or a call without arguments.
            let m = p.start();
            let lhs = postfix_expr(p);
            if p.eat(COLON_EQ) {
                expr(p);
                m.complete(p, ASSIGN_STMT);
            } else if lhs.is_some_and(|l| l.kind() == NAME_REF) {
                m.complete(p, CALL_STMT);
            } else {
                p.error("expected `:=`");
                m.complete(p, ASSIGN_STMT);
            }
        }
    }
}

fn simple(p: &mut Parser, kind: SyntaxKind) {
    let m = p.start();
    p.bump();
    m.complete(p, kind);
}

fn if_stmt(p: &mut Parser) {
    let if_col = p.col();
    let m = p.start();
    clause(p, IF_CLAUSE);
    // An `elif`/`else` that starts a line left of our `if` belongs to an
    // enclosing `if`, not this one.
    let ours = |p: &Parser| !p.at_line_start() || p.col() >= if_col;
    while p.at(ELIF_KW) && ours(p) {
        clause(p, ELIF_CLAUSE);
    }
    if p.at(ELSE_KW) && ours(p) {
        let guide = p.col();
        let c = p.start();
        p.bump();
        p.expect(COLON);
        block(p, guide);
        c.complete(p, ELSE_CLAUSE);
    }
    m.complete(p, IF_STMT);
}

fn clause(p: &mut Parser, kind: SyntaxKind) {
    let guide = p.col();
    let m = p.start();
    p.bump(); // if / elif
    expr(p);
    p.expect(COLON);
    block(p, guide);
    m.complete(p, kind);
}

// ---------------------------------------------------------------------------
// Expressions and conditions
// ---------------------------------------------------------------------------

/// Binding powers, loosest first:
/// `or` < `and` < `not` < comparisons < `+ - |` < `* / % &` < unary `+ - !`.
fn infix_bp(kind: SyntaxKind) -> Option<(u8, u8)> {
    Some(match kind {
        OR_KW => (1, 2),
        AND_KW => (3, 4),
        EQ | NEQ | LT | GT | LTEQ | GTEQ => (7, 8),
        PLUS | MINUS | PIPE => (9, 10),
        STAR | SLASH | PERCENT | AMP => (11, 12),
        _ => return None,
    })
}

const NOT_BP: u8 = 5;
const UNARY_BP: u8 = 13;

fn is_comparison(kind: SyntaxKind) -> bool {
    matches!(kind, EQ | NEQ | LT | GT | LTEQ | GTEQ)
}

pub fn expr(p: &mut Parser) -> Option<CompletedMarker> {
    expr_bp(p, 0)
}

fn expr_bp(p: &mut Parser, min_bp: u8) -> Option<CompletedMarker> {
    let mut lhs = prefix_expr(p)?;
    // Operator of `lhs`, if this loop built it (comparisons don't chain).
    let mut lhs_op = None;
    loop {
        let op = p.current();
        let Some((l_bp, r_bp)) = infix_bp(op) else {
            break;
        };
        if l_bp < min_bp || p.at_stmt_boundary() {
            break;
        }
        if is_comparison(op) && lhs_op.is_some_and(is_comparison) {
            let range = p.current_range();
            p.error_at(range, "comparisons cannot be chained; use `and`");
        }
        let m = lhs.precede(p);
        p.bump();
        // A missing right operand has already been reported; keep the node.
        expr_bp(p, r_bp);
        lhs = m.complete(p, BIN_EXPR);
        lhs_op = Some(op);
    }
    Some(lhs)
}

fn prefix_expr(p: &mut Parser) -> Option<CompletedMarker> {
    match p.current() {
        NOT_KW => {
            let m = p.start();
            p.bump();
            expr_bp(p, NOT_BP);
            Some(m.complete(p, PREFIX_EXPR))
        }
        PLUS | MINUS | BANG => {
            let m = p.start();
            p.bump();
            expr_bp(p, UNARY_BP);
            Some(m.complete(p, PREFIX_EXPR))
        }
        _ => postfix_expr(p),
    }
}

/// An atom followed by any number of `[index]`s.
fn postfix_expr(p: &mut Parser) -> Option<CompletedMarker> {
    let mut lhs = atom(p)?;
    while p.at(L_BRACK) && !p.at_stmt_boundary() {
        let m = lhs.precede(p);
        p.bump();
        expr(p);
        p.expect(R_BRACK);
        lhs = m.complete(p, INDEX_EXPR);
    }
    Some(lhs)
}

/// Tokens an expression never starts with and that some enclosing rule
/// is waiting for, so "expected an expression" must not swallow them.
const EXPR_RECOVERY: &[SyntaxKind] = &[
    COLON,
    COLON_EQ,
    COMMA,
    R_PAREN,
    R_BRACK,
    EOF,
    AND_KW,
    OR_KW,
    BEGIN_KW,
    END_KW,
    IF_KW,
    ELIF_KW,
    ELSE_KW,
    LOOP_KW,
    DEF_KW,
    DECL_KW,
    VAR_KW,
    SKIP_KW,
    EXIT_KW,
    RETURN_KW,
    BREAK_KW,
    CONTINUE_KW,
];

fn atom(p: &mut Parser) -> Option<CompletedMarker> {
    if p.at_stmt_boundary() {
        p.error("expected an expression");
        return None;
    }
    let m = p.start();
    match p.current() {
        INT_NUMBER | CHAR | STRING | TRUE_KW | FALSE_KW => {
            p.bump();
            Some(m.complete(p, LITERAL))
        }
        IDENT if p.nth(1) == L_PAREN => {
            name_ref(p);
            let args = p.start();
            p.bump(); // (
            if !p.at(R_PAREN) {
                expr(p);
                while p.eat(COMMA) {
                    expr(p);
                }
            }
            p.expect(R_PAREN);
            args.complete(p, ARG_LIST);
            Some(m.complete(p, CALL_EXPR))
        }
        IDENT => {
            p.bump();
            Some(m.complete(p, NAME_REF))
        }
        L_PAREN => {
            p.bump();
            expr(p);
            p.expect(R_PAREN);
            Some(m.complete(p, PAREN_EXPR))
        }
        _ => {
            m.abandon(p);
            if p.at_line_start() || p.at_any(EXPR_RECOVERY) {
                p.error("expected an expression");
            } else {
                p.err_and_bump("expected an expression");
            }
            None
        }
    }
}
