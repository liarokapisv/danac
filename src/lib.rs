//! danac: a compiler for the Dana teaching language.
//!
//! Pipeline:
//!
//! ```text
//! text ─lex─► tokens ─parse─► lossless CST (rowan) ─lower+resolve─► HIR
//!      ─check─► types side table ─captures─► lambda-lifting plan ─codegen─► LLVM IR
//! ```
//!
//! The CST keeps every byte of the input; the HIR is a flat arena IR with
//! resolved names and a source map back into the CST; analyses produce
//! dense side tables keyed by HIR ids.

pub mod arena;
pub mod check;
pub mod diagnostics;
pub mod hir;
pub mod syntax;

use diagnostics::Diagnostic;

/// Everything the front-end knows about one source file.
pub struct Analysis {
    pub parse: syntax::Parse,
    pub program: hir::Program,
    pub types: check::TypeckResults,
    pub diagnostics: Vec<Diagnostic>,
}

impl Analysis {
    pub fn has_errors(&self) -> bool {
        self.diagnostics.iter().any(Diagnostic::is_error)
    }
}

/// Parse, lower and type-check `text`. Always runs every phase, so one
/// compile reports syntax, scoping and type errors together.
pub fn analyze(text: &str) -> Analysis {
    let parse = syntax::parse(text);
    let mut diagnostics: Vec<Diagnostic> = parse
        .errors
        .iter()
        .map(|e| Diagnostic::error("syntax-error", e.range, e.message.clone()))
        .collect();
    let (program, lower_diags) = hir::lower(&parse.tree());
    diagnostics.extend(lower_diags);
    let (types, check_diags) = check::check(&program);
    diagnostics.extend(check_diags);
    diagnostics.sort_by_key(|d| (d.range.start(), d.range.end()));
    Analysis {
        parse,
        program,
        types,
        diagnostics,
    }
}

pub mod captures;
pub mod codegen;

/// Generate LLVM IR for an analysis without errors.
pub fn compile_to_llvm(analysis: &Analysis, source_name: &str) -> String {
    assert!(
        !analysis.has_errors(),
        "compile_to_llvm needs an error-free program"
    );
    let captures = captures::captures(&analysis.program);
    codegen::emit(&analysis.program, &analysis.types, &captures, source_name)
}
