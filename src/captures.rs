//! Capture analysis for lambda lifting.
//!
//! Dana's nested functions can read and write variables of the functions
//! that enclose them. Instead of chaining activation records at run time,
//! every function is lifted to the top level and receives a pointer to each
//! outer variable it needs as an extra parameter.
//!
//! A function needs an outer variable if it uses it directly, or if it calls
//! a function that needs it and the variable is not its own. Calls can be
//! recursive, so this is a fixpoint over the call graph.

use crate::arena::ArenaMap;
use crate::hir::*;
use std::collections::BTreeSet;

pub type Captures = ArenaMap<Func, Vec<VarId>>;

pub fn captures(prog: &Program) -> Captures {
    let mut direct: ArenaMap<Func, BTreeSet<VarId>> =
        ArenaMap::filled(&prog.funcs, BTreeSet::new());
    let mut callees: ArenaMap<Func, BTreeSet<FuncId>> =
        ArenaMap::filled(&prog.funcs, BTreeSet::new());

    for f in prog.user_funcs() {
        let Some(body) = &prog.funcs[f].body else {
            continue;
        };
        let mut uses = BTreeSet::new();
        let mut calls = BTreeSet::new();
        walk_block(prog, body, &mut uses, &mut calls);
        direct[f] = uses
            .into_iter()
            .filter(|v| prog.vars[*v].owner != f)
            .collect();
        callees[f] = calls
            .into_iter()
            .filter(|g| !prog.funcs[*g].is_builtin())
            .collect();
    }

    let mut free = direct;
    loop {
        let mut changed = false;
        for f in prog.user_funcs() {
            let extra: Vec<VarId> = callees[f]
                .iter()
                .flat_map(|g| free[*g].iter().copied())
                .filter(|v| prog.vars[*v].owner != f && !free[f].contains(v))
                .collect();
            if !extra.is_empty() {
                changed = true;
                free[f].extend(extra);
            }
        }
        if !changed {
            break;
        }
    }

    let mut out = ArenaMap::filled(&prog.funcs, Vec::new());
    for f in prog.user_funcs() {
        out[f] = free[f].iter().copied().collect();
    }
    out
}

fn walk_block(
    prog: &Program,
    block: &Block,
    uses: &mut BTreeSet<VarId>,
    calls: &mut BTreeSet<FuncId>,
) {
    for s in block {
        match &s.kind {
            StmtKind::Assign { lhs, rhs } => {
                walk_expr(prog, *lhs, uses, calls);
                walk_expr(prog, *rhs, uses, calls);
            }
            StmtKind::Call { func, args, .. } => {
                calls.extend(*func);
                for &a in args {
                    walk_expr(prog, a, uses, calls);
                }
            }
            StmtKind::Return(e) => walk_expr(prog, *e, uses, calls),
            StmtKind::If { arms, otherwise } => {
                for (c, b) in arms {
                    walk_expr(prog, *c, uses, calls);
                    walk_block(prog, b, uses, calls);
                }
                if let Some(b) = otherwise {
                    walk_block(prog, b, uses, calls);
                }
            }
            StmtKind::Loop { body, .. } => walk_block(prog, body, uses, calls),
            StmtKind::Skip | StmtKind::Exit | StmtKind::Break(_) | StmtKind::Continue(_) => {}
        }
    }
}

fn walk_expr(prog: &Program, e: ExprId, uses: &mut BTreeSet<VarId>, calls: &mut BTreeSet<FuncId>) {
    match &prog.exprs[e].kind {
        ExprKind::Var(v) => {
            uses.insert(*v);
        }
        ExprKind::Index { base, index } => {
            walk_expr(prog, *base, uses, calls);
            walk_expr(prog, *index, uses, calls);
        }
        ExprKind::Call { func, args, .. } => {
            calls.extend(*func);
            for &a in args {
                walk_expr(prog, a, uses, calls);
            }
        }
        ExprKind::Unary { operand, .. } => walk_expr(prog, *operand, uses, calls),
        ExprKind::Binary { lhs, rhs, .. } => {
            walk_expr(prog, *lhs, uses, calls);
            walk_expr(prog, *rhs, uses, calls);
        }
        ExprKind::Missing
        | ExprKind::Int(_)
        | ExprKind::Char(_)
        | ExprKind::Bool(_)
        | ExprKind::Str(_) => {}
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn names(prog: &Program, caps: &Captures) -> Vec<(String, Vec<String>)> {
        prog.user_funcs()
            .map(|f| {
                let vars = caps[f].iter().map(|v| prog.vars[*v].name.clone()).collect();
                (prog.funcs[f].name.clone(), vars)
            })
            .collect()
    }

    #[test]
    fn transitive_and_recursive() {
        let text = "\
def main
    var a b is int
    def f
        def g
            a := a + 1
            g
        g
    def h
        f
        b := 2
    h
";
        let analysis = crate::analyze(text);
        assert!(
            analysis.diagnostics.is_empty(),
            "{:?}",
            analysis.diagnostics
        );
        let caps = captures(&analysis.program);
        let got = names(&analysis.program, &caps);
        assert_eq!(
            got,
            vec![
                ("main".into(), vec![]),
                ("f".into(), vec!["a".into()]),
                ("g".into(), vec!["a".into()]),
                ("h".into(), vec!["a".into(), "b".into()]),
            ]
        );
    }
}
