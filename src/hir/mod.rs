//! High-level IR: a flat, name-resolved representation of the program.
//!
//! All entities live in arenas owned by `Program`. Names are resolved
//! during lowering, so an expression refers to a variable by `VarId` and a
//! call refers to a function by `FuncId`, never by string. Every expression
//! and statement keeps the text range of the syntax it came from, which is
//! all the diagnostics later passes need.
//!
//! The HIR is error-tolerant: anything that failed to parse or resolve is
//! represented explicitly (`ExprKind::Missing`, `None` callees and loop
//! targets), so later passes can keep checking the rest of the program
//! without reporting the same problem twice.

mod lower;
mod pretty;

pub use lower::lower;
pub use pretty::pretty;

use crate::arena::{Arena, Idx};
use rowan::TextRange;
use std::fmt;

pub type FuncId = Idx<Func>;
pub type VarId = Idx<Var>;
pub type ExprId = Idx<Expr>;
pub type LoopId = Idx<Loop>;

#[derive(Debug, Default)]
pub struct Program {
    pub funcs: Arena<Func>,
    pub vars: Arena<Var>,
    pub exprs: Arena<Expr>,
    pub loops: Arena<Loop>,
    /// The program's single top-level function, if there is one.
    pub main: Option<FuncId>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DataType {
    Int,
    Byte,
}

impl fmt::Display for DataType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            DataType::Int => "int",
            DataType::Byte => "byte",
        })
    }
}

/// The declared type of a variable: a base type plus array dimensions.
/// Only the first dimension of an array parameter may be unknown (`None`).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct VarType {
    pub base: DataType,
    pub dims: Vec<Option<u32>>,
}

impl VarType {
    pub fn scalar(base: DataType) -> Self {
        VarType {
            base,
            dims: Vec::new(),
        }
    }
    pub fn is_array(&self) -> bool {
        !self.dims.is_empty()
    }
}

impl fmt::Display for VarType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.base)?;
        for d in &self.dims {
            match d {
                Some(n) => write!(f, "[{n}]")?,
                None => write!(f, "[]")?,
            }
        }
        Ok(())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParamMode {
    /// A scalar copied into the callee.
    Value,
    /// `ref` scalar: the callee gets the caller's variable.
    Ref,
    /// Arrays are always passed by reference, without `ref`.
    Array,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VarKind {
    Local,
    Param(ParamMode),
}

#[derive(Debug, Clone)]
pub struct Var {
    pub name: String,
    pub ty: VarType,
    pub kind: VarKind,
    /// The function whose frame holds this variable.
    pub owner: FuncId,
    pub range: TextRange,
}

#[derive(Debug, Clone)]
pub enum FuncKind {
    /// Provided by the runtime library under this symbol.
    Builtin {
        symbol: &'static str,
    },
    User,
}

#[derive(Debug, Clone)]
pub struct Func {
    pub name: String,
    pub kind: FuncKind,
    pub parent: Option<FuncId>,
    pub params: Vec<VarId>,
    pub ret: Option<DataType>,
    pub locals: Vec<VarId>,
    pub nested: Vec<FuncId>,
    /// `None` for builtins and for functions that were only declared.
    pub body: Option<Block>,
    /// Where the name is written in the defining header.
    pub name_range: TextRange,
}

impl Func {
    pub fn is_builtin(&self) -> bool {
        matches!(self.kind, FuncKind::Builtin { .. })
    }
}

#[derive(Debug, Clone)]
pub struct Loop {
    pub label: Option<String>,
    /// The `loop` keyword, or the label when there is one.
    pub range: TextRange,
}

pub type Block = Vec<Stmt>;

#[derive(Debug, Clone)]
pub struct Stmt {
    pub kind: StmtKind,
    pub range: TextRange,
}

#[derive(Debug, Clone)]
pub enum StmtKind {
    Skip,
    Assign {
        lhs: ExprId,
        rhs: ExprId,
    },
    Call {
        func: Option<FuncId>,
        args: Vec<ExprId>,
        callee_range: TextRange,
    },
    Exit,
    Return(ExprId),
    If {
        arms: Vec<(ExprId, Block)>,
        otherwise: Option<Block>,
    },
    Loop {
        id: LoopId,
        body: Block,
    },
    /// `None` when the target could not be resolved (already reported).
    Break(Option<LoopId>),
    Continue(Option<LoopId>),
}

#[derive(Debug, Clone)]
pub struct Expr {
    pub kind: ExprKind,
    pub range: TextRange,
}

#[derive(Debug, Clone)]
pub enum ExprKind {
    /// Missing or unresolvable; an error has already been reported.
    Missing,
    Int(i64),
    Char(u8),
    Bool(bool),
    /// A string literal's bytes, without the terminating NUL.
    Str(Vec<u8>),
    Var(VarId),
    Index {
        base: ExprId,
        index: ExprId,
    },
    Call {
        func: Option<FuncId>,
        args: Vec<ExprId>,
        callee_range: TextRange,
    },
    Unary {
        op: UnOp,
        operand: ExprId,
    },
    Binary {
        op: BinOp,
        lhs: ExprId,
        rhs: ExprId,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnOp {
    Plus,
    Neg,
    /// `!`: logical negation of a byte.
    ByteNot,
    /// `not`: negation of a condition.
    Not,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinOp {
    Add,
    Sub,
    Mul,
    Div,
    Mod,
    /// `&` on bytes (both sides always evaluated).
    ByteAnd,
    /// `|` on bytes (both sides always evaluated).
    ByteOr,
    Eq,
    Ne,
    Lt,
    Gt,
    Le,
    Ge,
    /// `and` on conditions (short-circuit).
    And,
    /// `or` on conditions (short-circuit).
    Or,
}

impl BinOp {
    pub fn symbol(self) -> &'static str {
        match self {
            BinOp::Add => "+",
            BinOp::Sub => "-",
            BinOp::Mul => "*",
            BinOp::Div => "/",
            BinOp::Mod => "%",
            BinOp::ByteAnd => "&",
            BinOp::ByteOr => "|",
            BinOp::Eq => "=",
            BinOp::Ne => "<>",
            BinOp::Lt => "<",
            BinOp::Gt => ">",
            BinOp::Le => "<=",
            BinOp::Ge => ">=",
            BinOp::And => "and",
            BinOp::Or => "or",
        }
    }

    pub fn is_comparison(self) -> bool {
        matches!(
            self,
            BinOp::Eq | BinOp::Ne | BinOp::Lt | BinOp::Gt | BinOp::Le | BinOp::Ge
        )
    }
}

impl UnOp {
    pub fn symbol(self) -> &'static str {
        match self {
            UnOp::Plus => "+",
            UnOp::Neg => "-",
            UnOp::ByteNot => "!",
            UnOp::Not => "not",
        }
    }
}

impl Program {
    /// The function's name qualified by its enclosing functions, e.g.
    /// `main.bsort.swap`.
    pub fn qualified_name(&self, f: FuncId) -> String {
        let mut parts = vec![self.funcs[f].name.as_str()];
        let mut cur = self.funcs[f].parent;
        while let Some(p) = cur {
            parts.push(&self.funcs[p].name);
            cur = self.funcs[p].parent;
        }
        parts.reverse();
        parts.join(".")
    }

    /// Whether `e` denotes a storage location (an l-value).
    pub fn is_lvalue(&self, e: ExprId) -> bool {
        match &self.exprs[e].kind {
            ExprKind::Var(_) | ExprKind::Str(_) => true,
            ExprKind::Index { base, .. } => self.is_lvalue(*base),
            _ => false,
        }
    }

    pub fn user_funcs(&self) -> impl Iterator<Item = FuncId> + '_ {
        self.funcs
            .iter()
            .filter(|(_, f)| !f.is_builtin())
            .map(|(id, _)| id)
    }
}
