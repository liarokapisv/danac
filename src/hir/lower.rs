//! Lowering from the concrete syntax tree to HIR, resolving names on the way.
//!
//! Scoping is sequential, as in Pascal: a name is visible from its
//! definition to the end of the enclosing function, so a function can call
//! itself and anything defined before it, and mutual recursion goes through
//! a `decl` forward declaration. Variables and functions live in separate
//! namespaces (a call is always syntactically a call). The run-time library
//! sits in an outermost scope, so user definitions may shadow it.

use super::*;
use crate::diagnostics::Diagnostic;
use crate::syntax::SyntaxKind::*;
use crate::syntax::ast::{self, AstNode};
use rowan::TextRange;
use std::collections::HashMap;

pub fn lower(file: &ast::SourceFile) -> (Program, Vec<Diagnostic>) {
    let mut cx = Lowerer::default();
    cx.add_builtins();
    cx.scopes.push(Scope::default()); // program scope

    let mut main = None;
    for item in file.items() {
        match item {
            ast::Item::FuncDef(def) if main.is_none() => {
                let id = cx.func_def(&def, None);
                main = Some(id);
                cx.check_main(id);
            }
            other => cx.diags.push(
                Diagnostic::error(
                    "extra-top-level-item",
                    first_line_range(other.syntax()),
                    "a program consists of exactly one top-level function",
                )
                .with_note("nest further functions and variables inside the main function"),
            ),
        }
    }
    cx.prog.main = main;
    (cx.prog, cx.diags)
}

#[derive(Default)]
struct Scope {
    vars: HashMap<String, VarId>,
    funcs: HashMap<String, FuncId>,
}

#[derive(Default)]
struct Lowerer {
    prog: Program,
    diags: Vec<Diagnostic>,
    scopes: Vec<Scope>,
    /// Loops enclosing the current statement, innermost last. Reset for
    /// every function: `break` cannot leave a function.
    loops: Vec<LoopId>,
    /// Functions declared with `decl` that have not been defined yet,
    /// with the range of the declaration.
    pending_decls: HashMap<FuncId, TextRange>,
}

/// A parameter or return-type description from a header, before any `Var`
/// is created for it.
#[derive(Clone, PartialEq)]
struct ParamSig {
    name: String,
    range: TextRange,
    ty: VarType,
    mode: ParamMode,
}

struct HeaderSig {
    name: String,
    name_range: TextRange,
    ret: Option<DataType>,
    params: Vec<ParamSig>,
}

impl HeaderSig {
    fn same_signature(&self, other: &HeaderSig) -> bool {
        self.ret == other.ret
            && self.params.len() == other.params.len()
            && self
                .params
                .iter()
                .zip(&other.params)
                .all(|(a, b)| a.ty == b.ty && a.mode == b.mode)
    }
}

fn first_line_range(node: &crate::syntax::SyntaxNode) -> TextRange {
    let range = node.text_range();
    let text = node.text().to_string();
    let len = text.find('\n').unwrap_or(text.len());
    TextRange::at(range.start(), (len as u32).into())
}

impl Lowerer {
    // ------------------------------------------------------------------
    // Scopes
    // ------------------------------------------------------------------

    fn lookup_var(&self, name: &str) -> Option<VarId> {
        self.scopes
            .iter()
            .rev()
            .find_map(|s| s.vars.get(name).copied())
    }

    fn lookup_func(&self, name: &str) -> Option<FuncId> {
        self.scopes
            .iter()
            .rev()
            .find_map(|s| s.funcs.get(name).copied())
    }

    fn declare_var(&mut self, var: VarId) {
        let name = self.prog.vars[var].name.clone();
        let scope = self.scopes.last_mut().unwrap();
        if let Some(&prev) = scope.vars.get(&name) {
            let range = self.prog.vars[var].range;
            let prev_range = self.prog.vars[prev].range;
            self.diags.push(
                Diagnostic::error(
                    "duplicate-variable",
                    range,
                    format!("`{name}` is defined more than once"),
                )
                .with_label("redefined here")
                .with_secondary(prev_range, "first defined here"),
            );
        } else {
            scope.vars.insert(name, var);
        }
    }

    // ------------------------------------------------------------------
    // Run-time library
    // ------------------------------------------------------------------

    fn add_builtins(&mut self) {
        use DataType::*;
        use ParamMode::*;
        let byte_array = || VarType {
            base: Byte,
            dims: vec![None],
        };
        let int = || VarType::scalar(Int);
        let byte = || VarType::scalar(Byte);
        type Builtin = (
            &'static str,
            &'static str,
            Option<DataType>,
            Vec<(VarType, ParamMode)>,
        );
        #[rustfmt::skip]
        let table: Vec<Builtin> = vec![
            ("writeInteger", "__writeInteger", None, vec![(int(), Value)]),
            ("writeByte", "__writeByte", None, vec![(byte(), Value)]),
            ("writeChar", "__writeChar", None, vec![(byte(), Value)]),
            ("writeString", "__writeString", None, vec![(byte_array(), Array)]),
            ("readInteger", "__readInteger", Some(Int), vec![]),
            ("readByte", "__readByte", Some(Byte), vec![]),
            ("readChar", "__readChar", Some(Byte), vec![]),
            ("readString", "__readString", None, vec![(int(), Value), (byte_array(), Array)]),
            ("extend", "__extend", Some(Int), vec![(byte(), Value)]),
            ("shrink", "__shrink", Some(Byte), vec![(int(), Value)]),
            ("strlen", "__strlen", Some(Int), vec![(byte_array(), Array)]),
            ("strcmp", "__strcmp", Some(Int), vec![(byte_array(), Array), (byte_array(), Array)]),
            ("strcpy", "__strcpy", None, vec![(byte_array(), Array), (byte_array(), Array)]),
            ("strcat", "__strcat", None, vec![(byte_array(), Array), (byte_array(), Array)]),
        ];
        let mut scope = Scope::default();
        for (name, symbol, ret, params) in table {
            let id = self.prog.funcs.alloc(Func {
                name: name.to_owned(),
                kind: FuncKind::Builtin { symbol },
                parent: None,
                params: Vec::new(),
                ret,
                locals: Vec::new(),
                nested: Vec::new(),
                body: None,
                name_range: TextRange::default(),
            });
            let params = params
                .into_iter()
                .enumerate()
                .map(|(i, (ty, mode))| {
                    self.prog.vars.alloc(Var {
                        name: format!("arg{i}"),
                        ty,
                        kind: VarKind::Param(mode),
                        owner: id,
                        range: TextRange::default(),
                    })
                })
                .collect();
            self.prog.funcs[id].params = params;
            scope.funcs.insert(name.to_owned(), id);
        }
        self.scopes.push(scope);
    }

    fn check_main(&mut self, main: FuncId) {
        let f = &self.prog.funcs[main];
        if !f.params.is_empty() || f.ret.is_some() {
            let name = f.name.clone();
            self.diags.push(
                Diagnostic::error(
                    "invalid-main-signature",
                    f.name_range,
                    format!("the main function `{name}` cannot take parameters or return a value"),
                )
                .with_note("the program's top-level function is a procedure without parameters"),
            );
        }
    }

    // ------------------------------------------------------------------
    // Headers and types
    // ------------------------------------------------------------------

    fn header(&mut self, header: Option<ast::Header>, fallback: TextRange) -> HeaderSig {
        let Some(header) = header else {
            return HeaderSig {
                name: String::new(),
                name_range: fallback,
                ret: None,
                params: Vec::new(),
            };
        };
        let (name, name_range) = match header.name() {
            Some(n) => (n.text(), n.syntax().text_range()),
            None => (String::new(), fallback),
        };
        let ret = header
            .ret_type()
            .and_then(|r| r.ty())
            .and_then(|t| self.ret_type(&t));
        let mut params = Vec::new();
        for group in header.params() {
            let Some(ty_node) = group.ty() else { continue };
            let (ty, mode) = self.param_type(&ty_node);
            for n in group.names() {
                params.push(ParamSig {
                    name: n.text(),
                    range: n.syntax().text_range(),
                    ty: ty.clone(),
                    mode,
                });
            }
        }
        HeaderSig {
            name,
            name_range,
            ret,
            params,
        }
    }

    fn base_type(&mut self, ty: &ast::Type) -> DataType {
        match ty.base_token().map(|t| t.kind()) {
            Some(BYTE_KW) => DataType::Byte,
            _ => DataType::Int,
        }
    }

    fn ret_type(&mut self, ty: &ast::Type) -> Option<DataType> {
        let range = ty.syntax().text_range();
        if let Some(r) = ty.ref_token() {
            self.diags.push(Diagnostic::error(
                "invalid-type",
                r.text_range(),
                "`ref` is only allowed on parameters, not on return types",
            ));
        }
        if ty.dims().next().is_some() {
            self.diags.push(
                Diagnostic::error("invalid-type", range, "functions cannot return arrays")
                    .with_note("return types must be `int` or `byte`"),
            );
        }
        Some(self.base_type(ty))
    }

    /// Array dimensions; `allow_unsized_first` for parameters.
    fn dims(&mut self, ty: &ast::Type, allow_unsized_first: bool) -> Vec<Option<u32>> {
        let mut dims = Vec::new();
        for (i, dim) in ty.dims().enumerate() {
            let range = dim.syntax().text_range();
            match dim.size_token() {
                None if i == 0 && allow_unsized_first => dims.push(None),
                None => {
                    let msg = if allow_unsized_first {
                        "only the first dimension of an array parameter can be left out"
                    } else {
                        "array variables need a size, e.g. `int[10]`"
                    };
                    self.diags
                        .push(Diagnostic::error("invalid-type", range, msg));
                    dims.push(Some(1));
                }
                Some(tok) => match tok.text().parse::<u32>() {
                    Ok(0) => {
                        self.diags.push(Diagnostic::error(
                            "invalid-type",
                            range,
                            "array sizes must be positive",
                        ));
                        dims.push(Some(1));
                    }
                    Ok(n) => dims.push(Some(n)),
                    Err(_) => {
                        self.diags.push(Diagnostic::error(
                            "invalid-type",
                            range,
                            "array size is too large",
                        ));
                        dims.push(Some(1));
                    }
                },
            }
        }
        dims
    }

    fn param_type(&mut self, ty: &ast::Type) -> (VarType, ParamMode) {
        let base = self.base_type(ty);
        let dims = self.dims(ty, true);
        let is_ref = ty.ref_token();
        let mode = match (&is_ref, dims.is_empty()) {
            (_, false) => {
                if let Some(r) = &is_ref {
                    self.diags.push(
                        Diagnostic::error(
                            "invalid-type",
                            r.text_range(),
                            "`ref` cannot be used with arrays",
                        )
                        .with_note("arrays are always passed by reference"),
                    );
                }
                ParamMode::Array
            }
            (Some(_), true) => ParamMode::Ref,
            (None, true) => ParamMode::Value,
        };
        (VarType { base, dims }, mode)
    }

    fn var_type(&mut self, ty: &ast::Type) -> VarType {
        if let Some(r) = ty.ref_token() {
            self.diags.push(Diagnostic::error(
                "invalid-type",
                r.text_range(),
                "`ref` is only allowed on parameters",
            ));
        }
        VarType {
            base: self.base_type(ty),
            dims: self.dims(ty, false),
        }
    }

    fn alloc_params(&mut self, owner: FuncId, sig: &HeaderSig) -> Vec<VarId> {
        sig.params
            .iter()
            .map(|p| {
                self.prog.vars.alloc(Var {
                    name: p.name.clone(),
                    ty: p.ty.clone(),
                    kind: VarKind::Param(p.mode),
                    owner,
                    range: p.range,
                })
            })
            .collect()
    }

    // ------------------------------------------------------------------
    // Functions
    // ------------------------------------------------------------------

    /// Bind a function name in the current scope. Returns the id to use:
    /// the forward declaration's id if this definition completes one.
    fn bind_func(&mut self, sig: &HeaderSig, parent: Option<FuncId>, is_def: bool) -> FuncId {
        let existing = self.scopes.last().unwrap().funcs.get(&sig.name).copied();
        if let Some(prev) = existing {
            if is_def && self.pending_decls.contains_key(&prev) {
                let prev_sig = self.sig_of(prev);
                if prev_sig.same_signature(sig) {
                    self.pending_decls.remove(&prev);
                    return prev;
                }
                let decl_range = self.pending_decls.remove(&prev).unwrap();
                self.diags.push(
                    Diagnostic::error(
                        "declaration-mismatch",
                        sig.name_range,
                        format!(
                            "definition of `{}` does not match its declaration",
                            sig.name
                        ),
                    )
                    .with_secondary(decl_range, "declared here"),
                );
            } else if !sig.name.is_empty() {
                let what = if self.pending_decls.contains_key(&prev) {
                    "declared"
                } else {
                    "defined"
                };
                self.diags.push(
                    Diagnostic::error(
                        "duplicate-function",
                        sig.name_range,
                        format!(
                            "function `{}` is defined more than once in this scope",
                            sig.name
                        ),
                    )
                    .with_label("redefined here")
                    .with_secondary(
                        self.prog.funcs[prev].name_range,
                        format!("first {what} here"),
                    ),
                );
                // Keep checking the duplicate, but leave the first binding.
                return self.alloc_func(sig, parent);
            }
        }
        let id = self.alloc_func(sig, parent);
        if !sig.name.is_empty() {
            self.scopes
                .last_mut()
                .unwrap()
                .funcs
                .insert(sig.name.clone(), id);
        }
        id
    }

    fn alloc_func(&mut self, sig: &HeaderSig, parent: Option<FuncId>) -> FuncId {
        let id = self.prog.funcs.alloc(Func {
            name: sig.name.clone(),
            kind: FuncKind::User,
            parent,
            params: Vec::new(),
            ret: sig.ret,
            locals: Vec::new(),
            nested: Vec::new(),
            body: None,
            name_range: sig.name_range,
        });
        if let Some(p) = parent {
            self.prog.funcs[p].nested.push(id);
        }
        id
    }

    fn sig_of(&self, f: FuncId) -> HeaderSig {
        let func = &self.prog.funcs[f];
        HeaderSig {
            name: func.name.clone(),
            name_range: func.name_range,
            ret: func.ret,
            params: func
                .params
                .iter()
                .map(|&v| {
                    let var = &self.prog.vars[v];
                    let VarKind::Param(mode) = var.kind else {
                        unreachable!()
                    };
                    ParamSig {
                        name: var.name.clone(),
                        range: var.range,
                        ty: var.ty.clone(),
                        mode,
                    }
                })
                .collect(),
        }
    }

    fn func_decl(&mut self, decl: &ast::FuncDecl, parent: FuncId) {
        let fallback = first_line_range(decl.syntax());
        let sig = self.header(decl.header(), fallback);
        let existing = self.scopes.last().unwrap().funcs.get(&sig.name).copied();
        if let Some(prev) = existing.filter(|_| !sig.name.is_empty()) {
            self.diags.push(
                Diagnostic::error(
                    "duplicate-function",
                    sig.name_range,
                    format!(
                        "function `{}` is declared more than once in this scope",
                        sig.name
                    ),
                )
                .with_secondary(self.prog.funcs[prev].name_range, "first declared here"),
            );
            return;
        }
        let id = self.bind_func(&sig, Some(parent), false);
        let params = self.alloc_params(id, &sig);
        self.prog.funcs[id].params = params;
        self.pending_decls.insert(id, sig.name_range);
    }

    fn func_def(&mut self, def: &ast::FuncDef, parent: Option<FuncId>) -> FuncId {
        let fallback = first_line_range(def.syntax());
        let sig = self.header(def.header(), fallback);
        let id = self.bind_func(&sig, parent, true);
        let params = self.alloc_params(id, &sig);
        {
            let f = &mut self.prog.funcs[id];
            f.params = params.clone();
            f.name_range = sig.name_range;
        }

        self.scopes.push(Scope::default());
        let outer_loops = std::mem::take(&mut self.loops);
        for p in params {
            self.declare_var(p);
        }
        for item in def.local_defs() {
            match item {
                ast::Item::VarDef(v) => self.var_def(&v, id),
                ast::Item::FuncDecl(d) => self.func_decl(&d, id),
                ast::Item::FuncDef(d) => {
                    self.func_def(&d, Some(id));
                }
            }
        }
        let body = def.body().map(|b| self.block(&b, id)).unwrap_or_default();
        self.prog.funcs[id].body = Some(body);
        self.report_undefined_decls();
        self.loops = outer_loops;
        self.scopes.pop();
        id
    }

    /// `decl`s in the scope being closed that never got a definition.
    fn report_undefined_decls(&mut self) {
        let scope = self.scopes.last().unwrap();
        let mut missing: Vec<(FuncId, TextRange)> = scope
            .funcs
            .values()
            .filter_map(|f| self.pending_decls.get(f).map(|r| (*f, *r)))
            .collect();
        missing.sort_by_key(|(_, r)| r.start());
        for (f, range) in missing {
            self.pending_decls.remove(&f);
            let name = self.prog.funcs[f].name.clone();
            self.diags.push(
                Diagnostic::error(
                    "undefined-declaration",
                    range,
                    format!("function `{name}` is declared but never defined"),
                )
                .with_note("define it later in the same function with `def`"),
            );
        }
    }

    fn var_def(&mut self, def: &ast::VarDef, owner: FuncId) {
        let Some(ty_node) = def.ty() else { return };
        let ty = self.var_type(&ty_node);
        for n in def.names() {
            let var = self.prog.vars.alloc(Var {
                name: n.text(),
                ty: ty.clone(),
                kind: VarKind::Local,
                owner,
                range: n.syntax().text_range(),
            });
            self.prog.funcs[owner].locals.push(var);
            self.declare_var(var);
        }
    }

    // ------------------------------------------------------------------
    // Statements
    // ------------------------------------------------------------------

    fn block(&mut self, block: &ast::Block, func: FuncId) -> Block {
        block.stmts().filter_map(|s| self.stmt(&s, func)).collect()
    }

    fn opt_block(&mut self, block: Option<ast::Block>, func: FuncId) -> Block {
        block.map(|b| self.block(&b, func)).unwrap_or_default()
    }

    fn stmt(&mut self, stmt: &ast::Stmt, func: FuncId) -> Option<Stmt> {
        let range = stmt.syntax().text_range();
        let kind = match stmt {
            ast::Stmt::Skip(_) => StmtKind::Skip,
            ast::Stmt::Exit(_) => StmtKind::Exit,
            ast::Stmt::Return(r) => StmtKind::Return(self.opt_expr(r.expr(), range)),
            ast::Stmt::Assign(a) => {
                let lhs = self.opt_expr(a.lhs(), range);
                let rhs = self.opt_expr(a.rhs(), range);
                StmtKind::Assign { lhs, rhs }
            }
            ast::Stmt::Call(c) => {
                let callee = c.callee()?;
                let callee_range = callee.syntax().text_range();
                let func = self.resolve_func(&callee);
                let args = c.args().iter().map(|e| self.expr(e)).collect();
                StmtKind::Call {
                    func,
                    args,
                    callee_range,
                }
            }
            ast::Stmt::If(i) => {
                let arms = i
                    .clauses()
                    .map(|c| {
                        let cond =
                            self.opt_expr(c.cond(), c.keyword().map_or(range, |k| k.text_range()));
                        (cond, self.opt_block(c.block(), func))
                    })
                    .collect();
                let otherwise = i.else_clause().map(|e| self.opt_block(e.block(), func));
                StmtKind::If { arms, otherwise }
            }
            ast::Stmt::Loop(l) => self.loop_stmt(l, func, range),
            ast::Stmt::Break(b) => StmtKind::Break(self.loop_target(b.label(), "break", range)),
            ast::Stmt::Continue(c) => {
                StmtKind::Continue(self.loop_target(c.label(), "continue", range))
            }
        };
        Some(Stmt { kind, range })
    }

    fn loop_stmt(&mut self, l: &ast::LoopStmt, func: FuncId, range: TextRange) -> StmtKind {
        let label = l.label();
        let label_text = label.as_ref().map(|n| n.text());
        let label_range = label.as_ref().map(|n| n.syntax().text_range());
        if let (Some(text), Some(r)) = (&label_text, label_range) {
            let clash = self
                .loops
                .iter()
                .find(|&&id| self.prog.loops[id].label.as_deref() == Some(text));
            if let Some(&outer) = clash {
                self.diags.push(
                    Diagnostic::error(
                        "duplicate-label",
                        r,
                        format!("label `{text}` is already used by an enclosing loop"),
                    )
                    .with_secondary(self.prog.loops[outer].range, "enclosing loop labelled here"),
                );
            }
        }
        let keyword_range = l.keyword().map_or(range, |k| k.text_range());
        let id = self.prog.loops.alloc(Loop {
            label: label_text,
            range: label_range.unwrap_or(keyword_range),
        });
        self.loops.push(id);
        let body = self.opt_block(l.block(), func);
        self.loops.pop();
        StmtKind::Loop { id, body }
    }

    fn loop_target(
        &mut self,
        label: Option<ast::NameRef>,
        what: &str,
        range: TextRange,
    ) -> Option<LoopId> {
        match label {
            None => {
                let target = self.loops.last().copied();
                if target.is_none() {
                    let code = if what == "break" {
                        "break-outside-loop"
                    } else {
                        "continue-outside-loop"
                    };
                    self.diags.push(Diagnostic::error(
                        code,
                        range,
                        format!("`{what}` outside of a loop"),
                    ));
                }
                target
            }
            Some(name) => {
                let text = name.text();
                let target = self
                    .loops
                    .iter()
                    .rev()
                    .find(|&&id| self.prog.loops[id].label.as_deref() == Some(text.as_str()))
                    .copied();
                if target.is_none() {
                    self.diags.push(Diagnostic::error(
                        "undefined-label",
                        name.syntax().text_range(),
                        format!("no enclosing loop is labelled `{text}`"),
                    ));
                }
                target
            }
        }
    }

    // ------------------------------------------------------------------
    // Expressions
    // ------------------------------------------------------------------

    fn alloc_expr(&mut self, kind: ExprKind, range: TextRange) -> ExprId {
        self.prog.exprs.alloc(Expr { kind, range })
    }

    /// An expression that may be missing after a syntax error; `range` is
    /// where to point if something needs to be said about it.
    fn opt_expr(&mut self, expr: Option<ast::Expr>, range: TextRange) -> ExprId {
        match expr {
            Some(e) => self.expr(&e),
            None => self.alloc_expr(ExprKind::Missing, range),
        }
    }

    fn resolve_func(&mut self, name: &ast::NameRef) -> Option<FuncId> {
        let text = name.text();
        let found = self.lookup_func(&text);
        if found.is_none() {
            let range = name.syntax().text_range();
            let mut d = Diagnostic::error(
                "undefined-function",
                range,
                format!("cannot find function `{text}`"),
            );
            if self.lookup_var(&text).is_some() {
                d = d.with_note(format!("`{text}` is a variable, not a function"));
            }
            self.diags.push(d);
        }
        found
    }

    fn expr(&mut self, expr: &ast::Expr) -> ExprId {
        let range = expr.syntax().text_range();
        let kind = match expr {
            ast::Expr::Literal(lit) => self.literal(lit),
            ast::Expr::Paren(p) => return self.opt_expr(p.inner(), range),
            ast::Expr::Name(n) => {
                let text = n.text();
                match self.lookup_var(&text) {
                    Some(v) => ExprKind::Var(v),
                    None => {
                        let mut d = Diagnostic::error(
                            "undefined-variable",
                            range,
                            format!("cannot find variable `{text}`"),
                        );
                        if self.lookup_func(&text).is_some() {
                            d = d.with_note(format!(
                                "`{text}` is a function; call it with `{text}(...)`"
                            ));
                        }
                        self.diags.push(d);
                        ExprKind::Missing
                    }
                }
            }
            ast::Expr::Call(c) => {
                let Some(callee) = c.callee() else {
                    return self.alloc_expr(ExprKind::Missing, range);
                };
                let callee_range = callee.syntax().text_range();
                let func = self.resolve_func(&callee);
                let args = c.args().iter().map(|e| self.expr(e)).collect();
                ExprKind::Call {
                    func,
                    args,
                    callee_range,
                }
            }
            ast::Expr::Index(i) => {
                let base = self.opt_expr(i.base(), range);
                let index = self.opt_expr(i.index(), range);
                ExprKind::Index { base, index }
            }
            ast::Expr::Prefix(p) => {
                let op = match p.op().map(|t| t.kind()) {
                    Some(PLUS) => UnOp::Plus,
                    Some(MINUS) => UnOp::Neg,
                    Some(BANG) => UnOp::ByteNot,
                    _ => UnOp::Not,
                };
                let operand = self.opt_expr(p.operand(), range);
                ExprKind::Unary { op, operand }
            }
            ast::Expr::Bin(b) => {
                let op = match b.op().map(|t| t.kind()) {
                    Some(PLUS) => BinOp::Add,
                    Some(MINUS) => BinOp::Sub,
                    Some(STAR) => BinOp::Mul,
                    Some(SLASH) => BinOp::Div,
                    Some(PERCENT) => BinOp::Mod,
                    Some(AMP) => BinOp::ByteAnd,
                    Some(PIPE) => BinOp::ByteOr,
                    Some(EQ) => BinOp::Eq,
                    Some(NEQ) => BinOp::Ne,
                    Some(LT) => BinOp::Lt,
                    Some(GT) => BinOp::Gt,
                    Some(LTEQ) => BinOp::Le,
                    Some(GTEQ) => BinOp::Ge,
                    Some(AND_KW) => BinOp::And,
                    _ => BinOp::Or,
                };
                let lhs = self.opt_expr(b.lhs(), range);
                let rhs = self.opt_expr(b.rhs(), TextRange::empty(range.end()));
                ExprKind::Binary { op, lhs, rhs }
            }
        };
        self.alloc_expr(kind, range)
    }

    fn literal(&mut self, lit: &ast::Literal) -> ExprKind {
        let Some(tok) = lit.token() else {
            return ExprKind::Missing;
        };
        let range = tok.text_range();
        let text = tok.text();
        match tok.kind() {
            TRUE_KW => ExprKind::Bool(true),
            FALSE_KW => ExprKind::Bool(false),
            INT_NUMBER => match text.parse::<i64>() {
                Ok(n) if n <= i32::MAX as i64 => ExprKind::Int(n),
                _ => {
                    self.diags.push(
                        Diagnostic::error(
                            "literal-out-of-range",
                            range,
                            "integer literal is too large",
                        )
                        .with_note(format!("`int` values range up to {}", i32::MAX)),
                    );
                    ExprKind::Missing
                }
            },
            CHAR => {
                let bytes = self.unescape(text, range, b'\'');
                match bytes.as_slice() {
                    [b] => ExprKind::Char(*b),
                    [] => {
                        self.diags.push(Diagnostic::error(
                            "invalid-literal",
                            range,
                            "empty character literal",
                        ));
                        ExprKind::Missing
                    }
                    _ => {
                        self.diags.push(
                            Diagnostic::error(
                                "invalid-literal",
                                range,
                                "character literal holds more than one byte",
                            )
                            .with_note("use double quotes for strings"),
                        );
                        ExprKind::Missing
                    }
                }
            }
            STRING => ExprKind::Str(self.unescape(text, range, b'"')),
            _ => ExprKind::Missing,
        }
    }

    /// Decode a quoted literal's escapes. `text` includes the quotes (the
    /// closing one may be missing if the literal is unterminated, which the
    /// lexer has already reported).
    fn unescape(&mut self, text: &str, range: TextRange, quote: u8) -> Vec<u8> {
        let bytes = text.as_bytes();
        let end = if bytes.len() >= 2 && bytes[bytes.len() - 1] == quote {
            bytes.len() - 1
        } else {
            bytes.len()
        };
        let mut out = Vec::new();
        let mut i = 1;
        while i < end {
            let c = bytes[i];
            if c != b'\\' {
                out.push(c);
                i += 1;
                continue;
            }
            let esc_start = i;
            i += 1;
            let decoded = match bytes.get(i) {
                Some(b'n') => Some(b'\n'),
                Some(b't') => Some(b'\t'),
                Some(b'r') => Some(b'\r'),
                Some(b'0') => Some(0),
                Some(b'\\') => Some(b'\\'),
                Some(b'\'') => Some(b'\''),
                Some(b'"') => Some(b'"'),
                Some(b'x') => {
                    let hex = |b: Option<&u8>| b.and_then(|b| (*b as char).to_digit(16));
                    match (hex(bytes.get(i + 1)), hex(bytes.get(i + 2))) {
                        (Some(h), Some(l)) => {
                            i += 2;
                            Some((h * 16 + l) as u8)
                        }
                        _ => None,
                    }
                }
                _ => None,
            };
            i += 1;
            match decoded {
                Some(b) => out.push(b),
                None => {
                    let start = range.start() + rowan::TextSize::from(esc_start as u32);
                    let len = (i.min(end) - esc_start) as u32;
                    self.diags.push(
                        Diagnostic::error(
                            "invalid-escape",
                            TextRange::at(start, len.into()),
                            "unknown escape sequence",
                        )
                        .with_note(r#"valid escapes: \n \t \r \0 \\ \' \" \xNN"#),
                    );
                }
            }
        }
        out
    }
}
