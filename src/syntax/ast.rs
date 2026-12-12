//! Typed views over the untyped syntax tree. They are zero-cost wrappers:
//! a `FuncDef` *is* a `SyntaxNode` whose kind is `FUNC_DEF`. Every accessor
//! returns `Option`, because after a syntax error any part may be missing.

use super::kind::SyntaxKind::{self, *};
use super::kind::{SyntaxNode, SyntaxToken};

pub trait AstNode: Sized {
    fn can_cast(kind: SyntaxKind) -> bool;
    fn cast(node: SyntaxNode) -> Option<Self>;
    fn syntax(&self) -> &SyntaxNode;
}

macro_rules! ast_node {
    ($name:ident, $kind:ident) => {
        #[derive(Debug, Clone, PartialEq, Eq, Hash)]
        pub struct $name(SyntaxNode);

        impl AstNode for $name {
            fn can_cast(kind: SyntaxKind) -> bool {
                kind == $kind
            }
            fn cast(node: SyntaxNode) -> Option<Self> {
                Self::can_cast(node.kind()).then(|| $name(node))
            }
            fn syntax(&self) -> &SyntaxNode {
                &self.0
            }
        }
    };
}

macro_rules! ast_enum {
    ($name:ident { $($variant:ident($ty:ident) = $kind:ident),* $(,)? }) => {
        #[derive(Debug, Clone, PartialEq, Eq, Hash)]
        pub enum $name { $($variant($ty)),* }

        impl AstNode for $name {
            fn can_cast(kind: SyntaxKind) -> bool {
                matches!(kind, $($kind)|*)
            }
            fn cast(node: SyntaxNode) -> Option<Self> {
                Some(match node.kind() {
                    $($kind => $name::$variant($ty::cast(node)?),)*
                    _ => return None,
                })
            }
            fn syntax(&self) -> &SyntaxNode {
                match self { $($name::$variant(it) => it.syntax()),* }
            }
        }
    };
}

fn child<N: AstNode>(parent: &SyntaxNode) -> Option<N> {
    parent.children().find_map(N::cast)
}

fn children<N: AstNode>(parent: &SyntaxNode) -> impl Iterator<Item = N> + use<N> {
    parent.children().filter_map(N::cast)
}

fn token(parent: &SyntaxNode, pred: impl Fn(SyntaxKind) -> bool) -> Option<SyntaxToken> {
    parent
        .children_with_tokens()
        .filter_map(|e| e.into_token())
        .find(|t| pred(t.kind()))
}

ast_node!(SourceFile, SOURCE_FILE);
ast_node!(FuncDef, FUNC_DEF);
ast_node!(FuncDecl, FUNC_DECL);
ast_node!(Header, HEADER);
ast_node!(RetType, RET_TYPE);
ast_node!(ParamList, PARAM_LIST);
ast_node!(ParamGroup, PARAM_GROUP);
ast_node!(VarDef, VAR_DEF);
ast_node!(Type, TYPE);
ast_node!(Dim, DIM);
ast_node!(Name, NAME);
ast_node!(NameRef, NAME_REF);
ast_node!(Block, BLOCK);
ast_node!(SkipStmt, SKIP_STMT);
ast_node!(ExitStmt, EXIT_STMT);
ast_node!(ReturnStmt, RETURN_STMT);
ast_node!(AssignStmt, ASSIGN_STMT);
ast_node!(CallStmt, CALL_STMT);
ast_node!(IfStmt, IF_STMT);
ast_node!(ElseClause, ELSE_CLAUSE);
ast_node!(LoopStmt, LOOP_STMT);
ast_node!(BreakStmt, BREAK_STMT);
ast_node!(ContinueStmt, CONTINUE_STMT);
ast_node!(Literal, LITERAL);
ast_node!(ParenExpr, PAREN_EXPR);
ast_node!(PrefixExpr, PREFIX_EXPR);
ast_node!(BinExpr, BIN_EXPR);
ast_node!(CallExpr, CALL_EXPR);
ast_node!(IndexExpr, INDEX_EXPR);
ast_node!(ArgList, ARG_LIST);

ast_enum!(Item { FuncDef(FuncDef) = FUNC_DEF, FuncDecl(FuncDecl) = FUNC_DECL, VarDef(VarDef) = VAR_DEF });

ast_enum!(Stmt {
    Skip(SkipStmt) = SKIP_STMT,
    Exit(ExitStmt) = EXIT_STMT,
    Return(ReturnStmt) = RETURN_STMT,
    Assign(AssignStmt) = ASSIGN_STMT,
    Call(CallStmt) = CALL_STMT,
    If(IfStmt) = IF_STMT,
    Loop(LoopStmt) = LOOP_STMT,
    Break(BreakStmt) = BREAK_STMT,
    Continue(ContinueStmt) = CONTINUE_STMT,
});

ast_enum!(Expr {
    Literal(Literal) = LITERAL,
    Paren(ParenExpr) = PAREN_EXPR,
    Prefix(PrefixExpr) = PREFIX_EXPR,
    Bin(BinExpr) = BIN_EXPR,
    Call(CallExpr) = CALL_EXPR,
    Index(IndexExpr) = INDEX_EXPR,
    Name(NameRef) = NAME_REF,
});

/// An `if` or `elif` clause.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct CondClause(SyntaxNode);

impl AstNode for CondClause {
    fn can_cast(kind: SyntaxKind) -> bool {
        matches!(kind, IF_CLAUSE | ELIF_CLAUSE)
    }
    fn cast(node: SyntaxNode) -> Option<Self> {
        Self::can_cast(node.kind()).then(|| CondClause(node))
    }
    fn syntax(&self) -> &SyntaxNode {
        &self.0
    }
}

impl SourceFile {
    pub fn items(&self) -> impl Iterator<Item = Item> {
        children(&self.0)
    }
}

impl FuncDef {
    pub fn header(&self) -> Option<Header> {
        child(&self.0)
    }
    pub fn local_defs(&self) -> impl Iterator<Item = Item> {
        children(&self.0)
    }
    pub fn body(&self) -> Option<Block> {
        child(&self.0)
    }
}

impl FuncDecl {
    pub fn header(&self) -> Option<Header> {
        child(&self.0)
    }
}

impl Header {
    pub fn name(&self) -> Option<Name> {
        child(&self.0)
    }
    pub fn ret_type(&self) -> Option<RetType> {
        child(&self.0)
    }
    pub fn params(&self) -> impl Iterator<Item = ParamGroup> {
        self.0
            .children()
            .filter_map(ParamList::cast)
            .flat_map(|l| children(&l.0).collect::<Vec<_>>())
    }
}

impl RetType {
    pub fn ty(&self) -> Option<Type> {
        child(&self.0)
    }
}

impl ParamGroup {
    pub fn names(&self) -> impl Iterator<Item = Name> {
        children(&self.0)
    }
    pub fn ty(&self) -> Option<Type> {
        child(&self.0)
    }
}

impl VarDef {
    pub fn names(&self) -> impl Iterator<Item = Name> {
        children(&self.0)
    }
    pub fn ty(&self) -> Option<Type> {
        child(&self.0)
    }
}

impl Type {
    pub fn ref_token(&self) -> Option<SyntaxToken> {
        token(&self.0, |k| k == REF_KW)
    }
    /// `int` or `byte`.
    pub fn base_token(&self) -> Option<SyntaxToken> {
        token(&self.0, |k| matches!(k, INT_KW | BYTE_KW))
    }
    pub fn dims(&self) -> impl Iterator<Item = Dim> {
        children(&self.0)
    }
}

impl Dim {
    pub fn size_token(&self) -> Option<SyntaxToken> {
        token(&self.0, |k| k == INT_NUMBER)
    }
}

impl Name {
    pub fn ident(&self) -> Option<SyntaxToken> {
        token(&self.0, |k| k == IDENT)
    }
    pub fn text(&self) -> String {
        self.ident()
            .map(|t| t.text().to_owned())
            .unwrap_or_default()
    }
}

impl NameRef {
    pub fn ident(&self) -> Option<SyntaxToken> {
        token(&self.0, |k| k == IDENT)
    }
    pub fn text(&self) -> String {
        self.ident()
            .map(|t| t.text().to_owned())
            .unwrap_or_default()
    }
}

impl Block {
    pub fn stmts(&self) -> impl Iterator<Item = Stmt> {
        children(&self.0)
    }
}

impl ReturnStmt {
    pub fn expr(&self) -> Option<Expr> {
        child(&self.0)
    }
}

impl AssignStmt {
    pub fn lhs(&self) -> Option<Expr> {
        child(&self.0)
    }
    pub fn rhs(&self) -> Option<Expr> {
        children(&self.0).nth(1)
    }
}

impl CallStmt {
    pub fn callee(&self) -> Option<NameRef> {
        child(&self.0)
    }
    pub fn args(&self) -> Vec<Expr> {
        child::<ArgList>(&self.0)
            .map(|a| a.args().collect())
            .unwrap_or_default()
    }
}

impl IfStmt {
    pub fn clauses(&self) -> impl Iterator<Item = CondClause> {
        children(&self.0)
    }
    pub fn else_clause(&self) -> Option<ElseClause> {
        child(&self.0)
    }
}

impl CondClause {
    pub fn cond(&self) -> Option<Expr> {
        child(&self.0)
    }
    pub fn block(&self) -> Option<Block> {
        child(&self.0)
    }
    pub fn keyword(&self) -> Option<SyntaxToken> {
        token(&self.0, |k| matches!(k, IF_KW | ELIF_KW))
    }
}

impl ElseClause {
    pub fn block(&self) -> Option<Block> {
        child(&self.0)
    }
}

impl LoopStmt {
    pub fn label(&self) -> Option<Name> {
        child(&self.0)
    }
    pub fn block(&self) -> Option<Block> {
        child(&self.0)
    }
    pub fn keyword(&self) -> Option<SyntaxToken> {
        token(&self.0, |k| k == LOOP_KW)
    }
}

impl BreakStmt {
    pub fn label(&self) -> Option<NameRef> {
        child(&self.0)
    }
}

impl ContinueStmt {
    pub fn label(&self) -> Option<NameRef> {
        child(&self.0)
    }
}

impl Literal {
    pub fn token(&self) -> Option<SyntaxToken> {
        self.0.first_token()
    }
}

impl ParenExpr {
    pub fn inner(&self) -> Option<Expr> {
        child(&self.0)
    }
}

impl PrefixExpr {
    pub fn op(&self) -> Option<SyntaxToken> {
        self.0.first_token()
    }
    pub fn operand(&self) -> Option<Expr> {
        child(&self.0)
    }
}

impl BinExpr {
    pub fn lhs(&self) -> Option<Expr> {
        child(&self.0)
    }
    pub fn op(&self) -> Option<SyntaxToken> {
        token(&self.0, |k| !k.is_trivia())
    }
    pub fn rhs(&self) -> Option<Expr> {
        children(&self.0).nth(1)
    }
}

impl CallExpr {
    pub fn callee(&self) -> Option<NameRef> {
        child(&self.0)
    }
    pub fn args(&self) -> Vec<Expr> {
        child::<ArgList>(&self.0)
            .map(|a| a.args().collect())
            .unwrap_or_default()
    }
}

impl IndexExpr {
    pub fn base(&self) -> Option<Expr> {
        child(&self.0)
    }
    pub fn index(&self) -> Option<Expr> {
        children(&self.0).nth(1)
    }
}

impl ArgList {
    pub fn args(&self) -> impl Iterator<Item = Expr> {
        children(&self.0)
    }
}
