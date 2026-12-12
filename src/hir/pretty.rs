//! A readable dump of the HIR (`--emit hir`), with resolved names shown as
//! their ids so scoping decisions are visible.

use super::*;
use std::fmt::Write;

pub fn pretty(prog: &Program) -> String {
    let mut p = Printer {
        prog,
        out: String::new(),
        indent: 0,
    };
    if let Some(main) = prog.main {
        p.func(main);
    }
    p.out
}

struct Printer<'a> {
    prog: &'a Program,
    out: String,
    indent: usize,
}

impl Printer<'_> {
    fn line(&mut self, text: &str) {
        let _ = writeln!(self.out, "{}{text}", "    ".repeat(self.indent));
    }

    fn var_decl(&self, v: VarId) -> String {
        let var = &self.prog.vars[v];
        let mode = match var.kind {
            VarKind::Param(ParamMode::Ref) => "ref ",
            _ => "",
        };
        format!("{}@v{} as {mode}{}", var.name, v.index(), var.ty)
    }

    fn func(&mut self, f: FuncId) {
        let func = &self.prog.funcs[f];
        let params: Vec<String> = func.params.iter().map(|&v| self.var_decl(v)).collect();
        let ret = func.ret.map(|r| format!(" is {r}")).unwrap_or_default();
        let params = if params.is_empty() {
            String::new()
        } else {
            format!(": {}", params.join(", "))
        };
        self.line(&format!("def {}@f{}{ret}{params}", func.name, f.index()));
        self.indent += 1;
        for &v in &func.locals {
            let d = self.var_decl(v);
            self.line(&format!("var {d}"));
        }
        for &n in &func.nested {
            self.func(n);
        }
        if let Some(body) = &func.body {
            self.block(body);
        }
        self.indent -= 1;
    }

    fn block(&mut self, block: &Block) {
        for s in block {
            self.stmt(s);
        }
    }

    fn label(&self, l: Option<LoopId>) -> String {
        match l {
            Some(id) => format!(" @l{}", id.index()),
            None => " <unresolved>".into(),
        }
    }

    fn stmt(&mut self, s: &Stmt) {
        match &s.kind {
            StmtKind::Skip => self.line("skip"),
            StmtKind::Exit => self.line("exit"),
            StmtKind::Return(e) => {
                let e = self.expr(*e);
                self.line(&format!("return: {e}"));
            }
            StmtKind::Assign { lhs, rhs } => {
                let (l, r) = (self.expr(*lhs), self.expr(*rhs));
                self.line(&format!("{l} := {r}"));
            }
            StmtKind::Call { func, args, .. } => {
                let call = self.call(*func, args);
                self.line(&call);
            }
            StmtKind::If { arms, otherwise } => {
                for (i, (cond, body)) in arms.iter().enumerate() {
                    let c = self.expr(*cond);
                    self.line(&format!("{} {c}:", if i == 0 { "if" } else { "elif" }));
                    self.indent += 1;
                    self.block(body);
                    self.indent -= 1;
                }
                if let Some(body) = otherwise {
                    self.line("else:");
                    self.indent += 1;
                    self.block(body);
                    self.indent -= 1;
                }
            }
            StmtKind::Loop { id, body } => {
                let label = self.prog.loops[*id]
                    .label
                    .clone()
                    .map(|l| format!(" {l}"))
                    .unwrap_or_default();
                self.line(&format!("loop@l{}{label}:", id.index()));
                self.indent += 1;
                self.block(body);
                self.indent -= 1;
            }
            StmtKind::Break(l) => {
                let l = self.label(*l);
                self.line(&format!("break{l}"));
            }
            StmtKind::Continue(l) => {
                let l = self.label(*l);
                self.line(&format!("continue{l}"));
            }
        }
    }

    fn call(&self, func: Option<FuncId>, args: &[ExprId]) -> String {
        let name = match func {
            Some(f) => format!("{}@f{}", self.prog.funcs[f].name, f.index()),
            None => "<unresolved>".into(),
        };
        let args: Vec<String> = args.iter().map(|&a| self.expr(a)).collect();
        format!("{name}({})", args.join(", "))
    }

    fn expr(&self, e: ExprId) -> String {
        match &self.prog.exprs[e].kind {
            ExprKind::Missing => "<missing>".into(),
            ExprKind::Int(n) => n.to_string(),
            ExprKind::Char(c) => format!("'{}'", (*c as char).escape_default()),
            ExprKind::Bool(b) => b.to_string(),
            ExprKind::Str(s) => format!("{:?}", String::from_utf8_lossy(s)),
            ExprKind::Var(v) => format!("{}@v{}", self.prog.vars[*v].name, v.index()),
            ExprKind::Index { base, index } => {
                format!("{}[{}]", self.expr(*base), self.expr(*index))
            }
            ExprKind::Call { func, args, .. } => self.call(*func, args),
            ExprKind::Unary { op, operand } => {
                let sep = if *op == UnOp::Not { " " } else { "" };
                format!("({}{sep}{})", op.symbol(), self.expr(*operand))
            }
            ExprKind::Binary { op, lhs, rhs } => {
                format!("({} {} {})", self.expr(*lhs), op.symbol(), self.expr(*rhs))
            }
        }
    }
}
