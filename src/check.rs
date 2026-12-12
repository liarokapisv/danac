//! Type checking. Produces a dense side table with the type of every HIR
//! expression, plus diagnostics.
//!
//! Errors never cascade: an expression that fails to check gets type
//! `Ty::Error`, which is compatible with everything, so one mistake yields
//! one diagnostic.

use crate::arena::ArenaMap;
use crate::diagnostics::Diagnostic;
use crate::hir::*;
use std::collections::HashSet;
use std::fmt;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Ty {
    Scalar(DataType),
    /// An array l-value; the first dimension may be unknown.
    Array(VarType),
    /// The implicit logical type of comparisons and `not`/`and`/`or`.
    Cond,
    /// A call to a procedure, which has no value.
    Void,
    Error,
}

impl Ty {
    fn of_var(ty: &VarType) -> Ty {
        if ty.is_array() {
            Ty::Array(ty.clone())
        } else {
            Ty::Scalar(ty.base)
        }
    }
}

impl fmt::Display for Ty {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Ty::Scalar(d) => write!(f, "{d}"),
            Ty::Array(t) => write!(f, "{t}"),
            Ty::Cond => f.write_str("condition"),
            Ty::Void => f.write_str("no value"),
            Ty::Error => f.write_str("{error}"),
        }
    }
}

#[derive(Debug)]
pub struct TypeckResults {
    pub expr_types: ArenaMap<Expr, Ty>,
}

pub fn check(prog: &Program) -> (TypeckResults, Vec<Diagnostic>) {
    let mut cx = Checker {
        prog,
        types: ArenaMap::filled(&prog.exprs, Ty::Error),
        diags: Vec::new(),
        current: None,
    };
    for f in prog.user_funcs() {
        cx.func(f);
    }
    (
        TypeckResults {
            expr_types: cx.types,
        },
        cx.diags,
    )
}

struct Checker<'a> {
    prog: &'a Program,
    types: ArenaMap<Expr, Ty>,
    diags: Vec<Diagnostic>,
    current: Option<FuncId>,
}

impl Checker<'_> {
    fn range(&self, e: ExprId) -> rowan::TextRange {
        self.prog.exprs[e].range
    }

    fn func(&mut self, f: FuncId) {
        let func = &self.prog.funcs[f];
        let Some(body) = &func.body else { return };
        self.current = Some(f);
        self.block(body);
        if let Some(ret) = func.ret
            && block_completes(self.prog, body)
        {
            self.diags.push(
                Diagnostic::error(
                    "missing-return",
                    func.name_range,
                    format!(
                        "function `{}` can reach its end without returning a value",
                        func.name
                    ),
                )
                .with_label(format!("returns `{ret}`"))
                .with_note("every path through the function must end in `return: ...`"),
            );
        }
    }

    // ------------------------------------------------------------------
    // Statements
    // ------------------------------------------------------------------

    fn block(&mut self, block: &Block) {
        for s in block {
            self.stmt(s);
        }
    }

    fn stmt(&mut self, s: &Stmt) {
        let func = &self.prog.funcs[self.current.unwrap()];
        match &s.kind {
            StmtKind::Skip | StmtKind::Break(_) | StmtKind::Continue(_) => {}
            StmtKind::Exit => {
                if let Some(ret) = func.ret {
                    self.diags.push(
                        Diagnostic::error(
                            "exit-in-function",
                            s.range,
                            format!(
                                "`exit` in function `{}`, which must return a value",
                                func.name
                            ),
                        )
                        .with_secondary(func.name_range, format!("`{}` returns `{ret}`", func.name))
                        .with_note("use `return: <value>`"),
                    );
                }
            }
            StmtKind::Return(e) => {
                let ty = self.value(*e);
                match func.ret {
                    None => self.diags.push(
                        Diagnostic::error(
                            "return-in-procedure",
                            s.range,
                            format!(
                                "`return` with a value in `{}`, which returns nothing",
                                func.name
                            ),
                        )
                        .with_secondary(func.name_range, "declared without `is <type>`")
                        .with_note("use `exit` to leave a procedure"),
                    ),
                    Some(ret) => self.expect_scalar(*e, &ty, ret, "wrong-return-type", || {
                        format!("`{}` returns `{ret}`", func.name)
                    }),
                }
            }
            StmtKind::Assign { lhs, rhs } => {
                let lt = self.expr(*lhs);
                let rt = self.value(*rhs);
                if !self.prog.is_lvalue(*lhs) && lt != Ty::Error {
                    self.diags.push(
                        Diagnostic::error(
                            "invalid-assignment",
                            self.range(*lhs),
                            "cannot assign to this expression",
                        )
                        .with_note("the left side must be a variable or an array element"),
                    );
                    return;
                }
                match lt {
                    Ty::Scalar(d) => {
                        self.expect_scalar(*rhs, &rt, d, "assign-type-mismatch", || {
                            format!("the left side has type `{d}`")
                        })
                    }
                    Ty::Array(t) => self.diags.push(
                        Diagnostic::error(
                            "assign-to-array",
                            self.range(*lhs),
                            "cannot assign to a whole array",
                        )
                        .with_label(format!("this has type `{t}`"))
                        .with_note("assign individual elements instead"),
                    ),
                    _ => {}
                }
            }
            StmtKind::Call {
                func,
                args,
                callee_range,
            } => {
                self.call(*func, args, *callee_range, s.range);
            }
            StmtKind::If { arms, otherwise } => {
                for (cond, body) in arms {
                    self.cond(*cond);
                    self.block(body);
                }
                if let Some(body) = otherwise {
                    self.block(body);
                }
            }
            StmtKind::Loop { body, .. } => self.block(body),
        }
    }

    // ------------------------------------------------------------------
    // Expressions
    // ------------------------------------------------------------------

    /// Check `e` and record its type.
    fn expr(&mut self, e: ExprId) -> Ty {
        let ty = self.infer(e);
        self.types[e] = ty.clone();
        ty
    }

    /// `e` used where a value is needed: conditions are not values.
    fn value(&mut self, e: ExprId) -> Ty {
        match self.expr(e) {
            Ty::Cond => {
                self.diags.push(
                    Diagnostic::error("condition-as-value", self.range(e), "a condition cannot be used as a value")
                        .with_note("comparisons and `not`/`and`/`or` only appear in `if` and `elif`; use `&`, `|`, `!` on bytes for logical values"),
                );
                Ty::Error
            }
            Ty::Void => {
                if let ExprKind::Call {
                    func: Some(f),
                    callee_range,
                    ..
                } = &self.prog.exprs[e].kind
                {
                    let name = &self.prog.funcs[*f].name;
                    let mut d = Diagnostic::error(
                        "procedure-as-value",
                        *callee_range,
                        format!("`{name}` is a procedure and has no value"),
                    );
                    if !self.prog.funcs[*f].is_builtin() {
                        d = d.with_secondary(
                            self.prog.funcs[*f].name_range,
                            "declared without `is <type>`",
                        );
                    }
                    self.diags.push(d);
                }
                Ty::Error
            }
            ty => ty,
        }
    }

    /// `e` used as a condition: a comparison, or an `int`/`byte` value that
    /// is true when non-zero.
    fn cond(&mut self, e: ExprId) {
        let ty = self.expr(e);
        match ty {
            Ty::Cond | Ty::Scalar(_) | Ty::Error => {}
            Ty::Void => {
                self.value(e);
            }
            Ty::Array(t) => self.diags.push(Diagnostic::error(
                "invalid-condition",
                self.range(e),
                format!("expected a condition, found an array of type `{t}`"),
            )),
        }
    }

    fn mismatch(
        &mut self,
        code: &'static str,
        e: ExprId,
        expected: &str,
        found: &Ty,
        why: Option<String>,
    ) {
        let mut d = Diagnostic::error(
            code,
            self.range(e),
            format!("expected `{expected}`, found `{found}`"),
        );
        if let Some(why) = why {
            d = d.with_note(format!("expected because {why}"));
        }
        match (found, expected) {
            (Ty::Scalar(DataType::Byte), "int") => d = d.with_note("convert with `extend(...)`"),
            (Ty::Scalar(DataType::Int), "byte") => d = d.with_note("convert with `shrink(...)`"),
            _ => {}
        }
        self.diags.push(d);
    }

    fn expect_scalar(
        &mut self,
        e: ExprId,
        ty: &Ty,
        want: DataType,
        code: &'static str,
        why: impl FnOnce() -> String,
    ) {
        match ty {
            Ty::Error => {}
            Ty::Scalar(d) if *d == want => {}
            other => {
                let other = other.clone();
                self.mismatch(code, e, &want.to_string(), &other, Some(why()));
            }
        }
    }

    fn infer(&mut self, e: ExprId) -> Ty {
        let expr = &self.prog.exprs[e];
        match &expr.kind {
            ExprKind::Missing => Ty::Error,
            ExprKind::Int(_) => Ty::Scalar(DataType::Int),
            ExprKind::Char(_) | ExprKind::Bool(_) => Ty::Scalar(DataType::Byte),
            ExprKind::Str(s) => Ty::Array(VarType {
                base: DataType::Byte,
                dims: vec![Some(s.len() as u32 + 1)],
            }),
            ExprKind::Var(v) => Ty::of_var(&self.prog.vars[*v].ty),
            ExprKind::Index { base, index } => {
                let bt = self.expr(*base);
                let it = self.value(*index);
                if !matches!(it, Ty::Scalar(DataType::Int) | Ty::Error) {
                    self.diags.push(
                        Diagnostic::error(
                            "invalid-index",
                            self.range(*index),
                            format!("array index must be `int`, found `{it}`"),
                        )
                        .with_note("convert a byte with `extend(...)`"),
                    );
                }
                match bt {
                    Ty::Array(mut t) => {
                        t.dims.remove(0);
                        Ty::of_var(&t)
                    }
                    Ty::Error => Ty::Error,
                    other => {
                        self.diags.push(Diagnostic::error(
                            "index-non-array",
                            self.range(*base),
                            format!("cannot index into a value of type `{other}`"),
                        ));
                        Ty::Error
                    }
                }
            }
            ExprKind::Call {
                func,
                args,
                callee_range,
            } => {
                let (func, callee_range) = (*func, *callee_range);
                self.call(func, args, callee_range, expr.range)
            }
            ExprKind::Unary { op, operand } => {
                let (op, operand) = (*op, *operand);
                match op {
                    UnOp::Not => {
                        self.cond(operand);
                        Ty::Cond
                    }
                    UnOp::Plus | UnOp::Neg | UnOp::ByteNot => {
                        let want = if op == UnOp::ByteNot {
                            DataType::Byte
                        } else {
                            DataType::Int
                        };
                        let t = self.value(operand);
                        match t {
                            Ty::Error => Ty::Error,
                            Ty::Scalar(d) if d == want => t,
                            other => {
                                self.mismatch(
                                    "invalid-operand",
                                    operand,
                                    &want.to_string(),
                                    &other,
                                    Some(format!("unary `{}` works on `{want}`", op.symbol())),
                                );
                                Ty::Error
                            }
                        }
                    }
                }
            }
            ExprKind::Binary { op, lhs, rhs } => {
                let (op, lhs, rhs) = (*op, *lhs, *rhs);
                self.binary(e, op, lhs, rhs)
            }
        }
    }

    fn binary(&mut self, e: ExprId, op: BinOp, lhs: ExprId, rhs: ExprId) -> Ty {
        if matches!(op, BinOp::And | BinOp::Or) {
            self.cond(lhs);
            self.cond(rhs);
            return Ty::Cond;
        }
        let lt = self.value(lhs);
        let rt = self.value(rhs);
        let result = |d: DataType| {
            if op.is_comparison() {
                Ty::Cond
            } else {
                Ty::Scalar(d)
            }
        };
        let byte_only = matches!(op, BinOp::ByteAnd | BinOp::ByteOr);
        for (side, t) in [(lhs, &lt), (rhs, &rt)] {
            let bad = match t {
                Ty::Array(_) => true,
                Ty::Scalar(DataType::Int) => byte_only,
                _ => false,
            };
            if bad {
                let want = if byte_only { "byte" } else { "int` or `byte" };
                let t = t.clone();
                self.mismatch(
                    "invalid-operand",
                    side,
                    want,
                    &t,
                    Some(format!(
                        "`{}` works on {}",
                        op.symbol(),
                        if byte_only { "bytes" } else { "numbers" }
                    )),
                );
                return if op.is_comparison() {
                    Ty::Cond
                } else {
                    Ty::Error
                };
            }
        }
        match (&lt, &rt) {
            (Ty::Scalar(a), Ty::Scalar(b)) if a == b => result(*a),
            (Ty::Scalar(a), Ty::Scalar(b)) => {
                self.diags.push(
                    Diagnostic::error(
                        "mismatched-operands",
                        self.range(e),
                        format!(
                            "`{}` needs operands of the same type, found `{a}` and `{b}`",
                            op.symbol()
                        ),
                    )
                    .with_secondary(self.range(lhs), format!("`{a}`"))
                    .with_secondary(self.range(rhs), format!("`{b}`"))
                    .with_note(
                        "convert with `extend(...)` (byte to int) or `shrink(...)` (int to byte)",
                    ),
                );
                if op.is_comparison() {
                    Ty::Cond
                } else {
                    Ty::Error
                }
            }
            (Ty::Scalar(a), _) | (_, Ty::Scalar(a)) => result(*a),
            _ => {
                if op.is_comparison() {
                    Ty::Cond
                } else {
                    Ty::Error
                }
            }
        }
    }

    /// Check a call's arguments and return its result type.
    fn call(
        &mut self,
        func: Option<FuncId>,
        args: &[ExprId],
        _callee: rowan::TextRange,
        range: rowan::TextRange,
    ) -> Ty {
        let Some(f) = func else {
            for &a in args {
                self.expr(a);
            }
            return Ty::Error;
        };
        let callee = &self.prog.funcs[f];
        let def_label = |d: Diagnostic| {
            if callee.is_builtin() {
                d
            } else {
                d.with_secondary(callee.name_range, "defined here")
            }
        };
        if args.len() != callee.params.len() {
            let n = callee.params.len();
            let plural = if n == 1 { "" } else { "s" };
            let d = Diagnostic::error(
                "wrong-argument-count",
                range,
                format!(
                    "`{}` takes {n} argument{plural} but {} {} given",
                    callee.name,
                    args.len(),
                    if args.len() == 1 { "was" } else { "were" }
                ),
            )
            .with_label(format!("expected {n} argument{plural}"));
            self.diags.push(def_label(d));
        }
        for (i, &arg) in args.iter().enumerate() {
            let Some(&param) = callee.params.get(i) else {
                self.expr(arg);
                continue;
            };
            let p = &self.prog.vars[param];
            let VarKind::Param(mode) = p.kind else {
                unreachable!()
            };
            let pname = if callee.is_builtin() {
                format!("argument {}", i + 1)
            } else {
                format!("parameter `{}`", p.name)
            };
            match mode {
                ParamMode::Value => {
                    let t = self.value(arg);
                    self.expect_scalar(arg, &t, p.ty.base, "argument-type-mismatch", || {
                        format!("{pname} of `{}` is `{}`", callee.name, p.ty)
                    });
                }
                ParamMode::Ref => {
                    let t = self.value(arg);
                    if t != Ty::Error && !self.prog.is_lvalue(arg) {
                        self.diags.push(def_label(
                            Diagnostic::error(
                                "ref-argument-not-lvalue",
                                self.range(arg),
                                format!("{pname} of `{}` is passed by reference, so it needs a variable", callee.name),
                            )
                            .with_label("this is a value, not a variable or array element"),
                        ));
                    } else {
                        self.expect_scalar(arg, &t, p.ty.base, "argument-type-mismatch", || {
                            format!("{pname} of `{}` is `ref {}`", callee.name, p.ty)
                        });
                    }
                }
                ParamMode::Array => {
                    let t = self.expr(arg);
                    let ok = match &t {
                        Ty::Error => true,
                        Ty::Array(a) => {
                            a.base == p.ty.base
                                && a.dims.len() == p.ty.dims.len()
                                && a.dims
                                    .iter()
                                    .zip(&p.ty.dims)
                                    .all(|(have, want)| want.is_none() || have == want)
                        }
                        _ => false,
                    };
                    if !ok {
                        let mut d = Diagnostic::error(
                            "argument-type-mismatch",
                            self.range(arg),
                            format!("expected an array of type `{}`, found `{t}`", p.ty),
                        )
                        .with_note(format!("{pname} of `{}` is `{}`", callee.name, p.ty));
                        if let Ty::Array(a) = &t
                            && a.dims.first() == Some(&None)
                        {
                            d = d.with_note("an array of unknown size cannot be passed where a fixed size is expected");
                        }
                        self.diags.push(def_label(d));
                    }
                }
            }
        }
        match callee.ret {
            Some(d) => Ty::Scalar(d),
            None => Ty::Void,
        }
    }
}

/// Whether control can fall off the end of `block`.
pub fn block_completes(prog: &Program, block: &Block) -> bool {
    block.iter().all(|s| stmt_completes(prog, s))
}

fn stmt_completes(prog: &Program, s: &Stmt) -> bool {
    match &s.kind {
        StmtKind::Return(_) | StmtKind::Exit | StmtKind::Break(_) | StmtKind::Continue(_) => false,
        StmtKind::If {
            otherwise: None, ..
        } => true,
        StmtKind::If {
            arms,
            otherwise: Some(e),
        } => arms.iter().any(|(_, b)| block_completes(prog, b)) || block_completes(prog, e),
        // A loop only finishes through a `break` aimed at it.
        StmtKind::Loop { id, body } => {
            let mut targets = HashSet::new();
            collect_breaks(body, &mut targets);
            targets.contains(id)
        }
        _ => true,
    }
}

fn collect_breaks(block: &Block, out: &mut HashSet<LoopId>) {
    for s in block {
        match &s.kind {
            StmtKind::Break(Some(id)) => {
                out.insert(*id);
            }
            // An unresolved `break` was already reported; treat it as
            // leaving the loop so we don't also complain about a missing
            // return.
            StmtKind::Break(None) => {}
            StmtKind::If { arms, otherwise } => {
                for (_, b) in arms {
                    collect_breaks(b, out);
                }
                if let Some(b) = otherwise {
                    collect_breaks(b, out);
                }
            }
            StmtKind::Loop { body, .. } => collect_breaks(body, out),
            _ => {}
        }
    }
}
