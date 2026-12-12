//! LLVM IR generation, as text.
//!
//! The output targets LLVM 15+ (opaque pointers) and is handed to clang
//! together with the C run-time library. Every Dana function becomes a
//! top-level LLVM function (see `captures` for how nested functions reach
//! outer variables). Variables live in `alloca`s and are accessed through
//! loads and stores; LLVM's `mem2reg` turns them into registers.
//!
//! Conditions are compiled as jumps (`cond_br`), which gives `and`/`or`
//! their short-circuit semantics for free.

use crate::captures::Captures;
use crate::check::{Ty, TypeckResults};
use crate::hir::*;
use std::collections::HashMap;
use std::fmt::Write;

pub fn emit(
    prog: &Program,
    types: &TypeckResults,
    captures: &Captures,
    source_name: &str,
) -> String {
    let mut m = Module {
        prog,
        types,
        captures,
        strings: Vec::new(),
        used_builtins: Vec::new(),
        body: String::new(),
    };
    for f in prog.user_funcs() {
        if prog.funcs[f].body.is_some() {
            m.function(f);
        }
    }

    let mut out = String::new();
    let _ = writeln!(out, "; ModuleID = '{source_name}'");
    let _ = writeln!(
        out,
        "source_filename = \"{}\"\n",
        escape_bytes(source_name.as_bytes())
    );
    for (i, s) in m.strings.iter().enumerate() {
        let _ = writeln!(
            out,
            "@.str.{i} = private global [{} x i8] c\"{}\\00\", align 1",
            s.len() + 1,
            escape_bytes(s)
        );
    }
    if !m.strings.is_empty() {
        out.push('\n');
    }
    for &f in &m.used_builtins {
        let func = &prog.funcs[f];
        let FuncKind::Builtin { symbol } = func.kind else {
            unreachable!()
        };
        let params: Vec<&str> = func
            .params
            .iter()
            .map(|&p| param_llvm_type(&prog.vars[p]))
            .collect();
        let _ = writeln!(
            out,
            "declare {} @{symbol}({})",
            ret_type(func.ret),
            params.join(", ")
        );
    }
    out.push('\n');
    out += &m.body;
    if let Some(main) = prog.main {
        let _ = writeln!(
            out,
            "define i32 @main() {{\nentry:\n  call void {}()\n  ret i32 0\n}}",
            symbol(prog, main)
        );
    }
    out
}

fn escape_bytes(bytes: &[u8]) -> String {
    let mut s = String::new();
    for &b in bytes {
        if (0x20..0x7f).contains(&b) && b != b'"' && b != b'\\' {
            s.push(b as char);
        } else {
            let _ = write!(s, "\\{b:02X}");
        }
    }
    s
}

fn scalar(d: DataType) -> &'static str {
    match d {
        DataType::Int => "i32",
        DataType::Byte => "i8",
    }
}

fn ret_type(ret: Option<DataType>) -> &'static str {
    ret.map_or("void", scalar)
}

/// The LLVM type of an array with these (all known) dimensions.
fn array_type(base: DataType, dims: &[Option<u32>]) -> String {
    let mut t = scalar(base).to_owned();
    for d in dims.iter().rev() {
        t = format!(
            "[{} x {t}]",
            d.expect("only parameters have an unknown dimension")
        );
    }
    t
}

fn param_llvm_type(var: &Var) -> &'static str {
    match var.kind {
        VarKind::Param(ParamMode::Value) => scalar(var.ty.base),
        _ => "ptr",
    }
}

fn symbol(prog: &Program, f: FuncId) -> String {
    match prog.funcs[f].kind {
        FuncKind::Builtin { symbol } => format!("@{symbol}"),
        FuncKind::User => format!("@\"dana.{}\"", prog.qualified_name(f)),
    }
}

struct Module<'a> {
    prog: &'a Program,
    types: &'a TypeckResults,
    captures: &'a Captures,
    strings: Vec<Vec<u8>>,
    used_builtins: Vec<FuncId>,
    body: String,
}

impl Module<'_> {
    fn function(&mut self, f: FuncId) {
        let prog = self.prog;
        let func = &prog.funcs[f];
        let mut cx = FnCx {
            m: self,
            out: String::new(),
            next_reg: 0,
            next_label: 0,
            terminated: false,
            places: HashMap::new(),
            loops: HashMap::new(),
        };

        let mut params = Vec::new();
        for (i, &p) in func.params.iter().enumerate() {
            params.push(format!("{} %p{i}", param_llvm_type(&prog.vars[p])));
        }
        for (i, _) in cx.m.captures[f].iter().enumerate() {
            params.push(format!("ptr %c{i}"));
        }

        cx.out += "entry:\n";
        for (i, &p) in func.params.iter().enumerate() {
            let var = &prog.vars[p];
            match var.kind {
                VarKind::Param(ParamMode::Value) => {
                    let t = scalar(var.ty.base);
                    let slot = format!("%{}.addr", llvm_name(&var.name, p));
                    cx.line(&format!("{slot} = alloca {t}"));
                    cx.line(&format!("store {t} %p{i}, ptr {slot}"));
                    cx.places.insert(p, slot);
                }
                _ => {
                    cx.places.insert(p, format!("%p{i}"));
                }
            }
        }
        for (i, &v) in cx.m.captures[f].iter().enumerate() {
            cx.places.insert(v, format!("%c{i}"));
        }
        for &v in &func.locals {
            let var = &prog.vars[v];
            let t = array_type(var.ty.base, &var.ty.dims);
            let slot = format!("%{}", llvm_name(&var.name, v));
            cx.line(&format!("{slot} = alloca {t}"));
            cx.places.insert(v, slot);
        }

        cx.block(func.body.as_ref().unwrap());
        if !cx.terminated {
            // Only reachable for procedures: the checker rejects functions
            // whose end is reachable.
            if func.ret.is_none() {
                cx.line("ret void");
            } else {
                cx.line("unreachable");
            }
        }

        let body = std::mem::take(&mut cx.out);
        let linkage = if Some(f) == prog.main {
            ""
        } else {
            "internal "
        };
        let _ = writeln!(
            self.body,
            "; {}\ndefine {linkage}{} {}({}) {{\n{body}}}\n",
            prog.qualified_name(f),
            ret_type(func.ret),
            symbol(prog, f),
            params.join(", ")
        );
    }

    fn string(&mut self, bytes: &[u8]) -> String {
        let i = self
            .strings
            .iter()
            .position(|s| s == bytes)
            .unwrap_or_else(|| {
                self.strings.push(bytes.to_vec());
                self.strings.len() - 1
            });
        format!("@.str.{i}")
    }
}

fn llvm_name(name: &str, id: VarId) -> String {
    format!("{name}.{}", id.index())
}

struct FnCx<'m, 'a> {
    m: &'m mut Module<'a>,
    out: String,
    next_reg: u32,
    next_label: u32,
    /// The current basic block already ends in a terminator.
    terminated: bool,
    /// Pointer to each variable's storage.
    places: HashMap<VarId, String>,
    /// (continue target, break target) for each loop.
    loops: HashMap<LoopId, (String, String)>,
}

impl FnCx<'_, '_> {
    fn line(&mut self, text: &str) {
        if self.terminated {
            // Code after `return`/`break`: put it in an unreachable block
            // so the IR stays well-formed.
            let dead = self.label("dead");
            self.start_block(&dead);
        }
        self.out += "  ";
        self.out += text;
        self.out.push('\n');
    }

    fn reg(&mut self) -> String {
        self.next_reg += 1;
        format!("%t{}", self.next_reg)
    }

    fn label(&mut self, hint: &str) -> String {
        self.next_label += 1;
        format!("{hint}.{}", self.next_label)
    }

    fn start_block(&mut self, label: &str) {
        if !self.terminated {
            self.out += &format!("  br label %{label}\n");
        }
        self.out += &format!("{label}:\n");
        self.terminated = false;
    }

    fn terminate(&mut self, text: &str) {
        self.line(text);
        self.terminated = true;
    }

    fn ty(&self, e: ExprId) -> &Ty {
        &self.m.types.expr_types[e]
    }

    fn expr_scalar(&self, e: ExprId) -> DataType {
        match self.ty(e) {
            Ty::Scalar(d) => *d,
            other => panic!("codegen: expected a scalar expression, found {other}"),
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
        let prog = self.m.prog;
        match &s.kind {
            StmtKind::Skip => {}
            StmtKind::Assign { lhs, rhs } => {
                let place = self.place(*lhs);
                let t = scalar(self.expr_scalar(*lhs));
                let value = self.value(*rhs);
                self.line(&format!("store {t} {value}, ptr {place}"));
            }
            StmtKind::Call { func, args, .. } => {
                self.call(func.expect("checked"), args);
            }
            StmtKind::Exit => self.terminate("ret void"),
            StmtKind::Return(e) => {
                let t = scalar(self.expr_scalar(*e));
                let v = self.value(*e);
                self.terminate(&format!("ret {t} {v}"));
            }
            StmtKind::If { arms, otherwise } => {
                let end = self.label("if.end");
                for (cond, body) in arms {
                    let then = self.label("if.then");
                    let next = self.label("if.next");
                    self.cond(*cond, &then, &next);
                    self.start_block(&then);
                    self.block(body);
                    if !self.terminated {
                        self.terminate(&format!("br label %{end}"));
                    }
                    self.start_block(&next);
                }
                if let Some(body) = otherwise {
                    self.block(body);
                }
                self.start_block(&end);
            }
            StmtKind::Loop { id, body } => {
                let name = prog.loops[*id]
                    .label
                    .clone()
                    .unwrap_or_else(|| "loop".into());
                let head = self.label(&format!("{name}.head"));
                let exit = self.label(&format!("{name}.exit"));
                self.loops.insert(*id, (head.clone(), exit.clone()));
                self.start_block(&head);
                self.block(body);
                if !self.terminated {
                    self.terminate(&format!("br label %{head}"));
                }
                self.start_block(&exit);
            }
            StmtKind::Break(target) => {
                let exit = self.loops[&target.expect("checked")].1.clone();
                self.terminate(&format!("br label %{exit}"));
            }
            StmtKind::Continue(target) => {
                let head = self.loops[&target.expect("checked")].0.clone();
                self.terminate(&format!("br label %{head}"));
            }
        }
    }

    // ------------------------------------------------------------------
    // Expressions
    // ------------------------------------------------------------------

    /// A pointer to the storage an l-value denotes.
    fn place(&mut self, e: ExprId) -> String {
        let prog = self.m.prog;
        match &prog.exprs[e].kind {
            ExprKind::Var(v) => self.places[v].clone(),
            ExprKind::Str(bytes) => self.m.string(bytes),
            ExprKind::Index { base, index } => {
                let Ty::Array(arr) = self.ty(*base).clone() else {
                    panic!("codegen: indexing a non-array")
                };
                let elem = array_type(arr.base, &arr.dims[1..]);
                let base = self.place(*base);
                let idx = self.value(*index);
                let r = self.reg();
                self.line(&format!(
                    "{r} = getelementptr inbounds {elem}, ptr {base}, i32 {idx}"
                ));
                r
            }
            other => panic!("codegen: not an l-value: {other:?}"),
        }
    }

    /// The value of a scalar expression, as an LLVM operand.
    fn value(&mut self, e: ExprId) -> String {
        let prog = self.m.prog;
        match &prog.exprs[e].kind {
            ExprKind::Int(n) => n.to_string(),
            ExprKind::Char(c) => (*c as i8).to_string(),
            ExprKind::Bool(b) => u8::from(*b).to_string(),
            ExprKind::Var(_) | ExprKind::Index { .. } => {
                let t = scalar(self.expr_scalar(e));
                let p = self.place(e);
                let r = self.reg();
                self.line(&format!("{r} = load {t}, ptr {p}"));
                r
            }
            ExprKind::Call { func, args, .. } => self.call(func.expect("checked"), args),
            ExprKind::Unary { op, operand } => {
                let v = self.value(*operand);
                let r = self.reg();
                match op {
                    UnOp::Plus => return v,
                    UnOp::Neg => self.line(&format!("{r} = sub i32 0, {v}")),
                    UnOp::ByteNot => {
                        let b = self.reg();
                        self.line(&format!("{b} = icmp eq i8 {v}, 0"));
                        self.line(&format!("{r} = zext i1 {b} to i8"));
                    }
                    UnOp::Not => panic!("codegen: condition used as a value"),
                }
                r
            }
            ExprKind::Binary { op, lhs, rhs } => {
                let d = self.expr_scalar(*lhs);
                let t = scalar(d);
                let l = self.value(*lhs);
                let rv = self.value(*rhs);
                let r = self.reg();
                let signed = d == DataType::Int;
                let inst = match op {
                    BinOp::Add => "add",
                    BinOp::Sub => "sub",
                    BinOp::Mul => "mul",
                    BinOp::Div if signed => "sdiv",
                    BinOp::Div => "udiv",
                    BinOp::Mod if signed => "srem",
                    BinOp::Mod => "urem",
                    BinOp::ByteAnd | BinOp::ByteOr => {
                        let (a, b, c) = (self.reg(), self.reg(), self.reg());
                        let logic = if *op == BinOp::ByteAnd { "and" } else { "or" };
                        self.line(&format!("{a} = icmp ne i8 {l}, 0"));
                        self.line(&format!("{b} = icmp ne i8 {rv}, 0"));
                        self.line(&format!("{c} = {logic} i1 {a}, {b}"));
                        self.line(&format!("{r} = zext i1 {c} to i8"));
                        return r;
                    }
                    _ => panic!("codegen: condition used as a value"),
                };
                self.line(&format!("{r} = {inst} {t} {l}, {rv}"));
                r
            }
            ExprKind::Str(_) | ExprKind::Missing => panic!("codegen: not a scalar value"),
        }
    }

    /// Jump to `then` if the condition `e` holds, else to `otherwise`.
    fn cond(&mut self, e: ExprId, then: &str, otherwise: &str) {
        let prog = self.m.prog;
        match &prog.exprs[e].kind {
            ExprKind::Binary {
                op: BinOp::And,
                lhs,
                rhs,
            } => {
                let mid = self.label("and.rhs");
                self.cond(*lhs, &mid, otherwise);
                self.start_block(&mid);
                self.cond(*rhs, then, otherwise);
            }
            ExprKind::Binary {
                op: BinOp::Or,
                lhs,
                rhs,
            } => {
                let mid = self.label("or.rhs");
                self.cond(*lhs, then, &mid);
                self.start_block(&mid);
                self.cond(*rhs, then, otherwise);
            }
            ExprKind::Unary {
                op: UnOp::Not,
                operand,
            } => self.cond(*operand, otherwise, then),
            ExprKind::Binary { op, lhs, rhs } if op.is_comparison() => {
                let d = self.expr_scalar(*lhs);
                let signed = d == DataType::Int;
                let pred = match (op, signed) {
                    (BinOp::Eq, _) => "eq",
                    (BinOp::Ne, _) => "ne",
                    (BinOp::Lt, true) => "slt",
                    (BinOp::Gt, true) => "sgt",
                    (BinOp::Le, true) => "sle",
                    (BinOp::Ge, true) => "sge",
                    (BinOp::Lt, false) => "ult",
                    (BinOp::Gt, false) => "ugt",
                    (BinOp::Le, false) => "ule",
                    (BinOp::Ge, false) => "uge",
                    _ => unreachable!(),
                };
                let l = self.value(*lhs);
                let r = self.value(*rhs);
                let c = self.reg();
                self.line(&format!("{c} = icmp {pred} {} {l}, {r}", scalar(d)));
                self.terminate(&format!("br i1 {c}, label %{then}, label %{otherwise}"));
            }
            _ => {
                // An `int` or `byte` value: true when non-zero.
                let t = scalar(self.expr_scalar(e));
                let v = self.value(e);
                let c = self.reg();
                self.line(&format!("{c} = icmp ne {t} {v}, 0"));
                self.terminate(&format!("br i1 {c}, label %{then}, label %{otherwise}"));
            }
        }
    }

    /// Emit a call; returns the result register (empty for procedures).
    fn call(&mut self, f: FuncId, args: &[ExprId]) -> String {
        let prog = self.m.prog;
        let func = &prog.funcs[f];
        if func.is_builtin() && !self.m.used_builtins.contains(&f) {
            self.m.used_builtins.push(f);
        }
        let mut operands = Vec::new();
        // Arguments are evaluated left to right.
        for (&p, &a) in func.params.iter().zip(args) {
            let var = &prog.vars[p];
            let operand = match var.kind {
                VarKind::Param(ParamMode::Value) => {
                    format!("{} {}", scalar(var.ty.base), self.value(a))
                }
                _ => format!("ptr {}", self.place(a)),
            };
            operands.push(operand);
        }
        for v in self.m.captures[f].clone() {
            let place = self
                .places
                .get(&v)
                .expect("captured variable is visible at the call site")
                .clone();
            operands.push(format!("ptr {place}"));
        }
        let call = format!(
            "call {} {}({})",
            ret_type(func.ret),
            symbol(prog, f),
            operands.join(", ")
        );
        if func.ret.is_some() {
            let r = self.reg();
            self.line(&format!("{r} = {call}"));
            r
        } else {
            self.line(&call);
            String::new()
        }
    }
}
