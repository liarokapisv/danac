//! Every kind of token and node in the lossless syntax tree.

#[allow(non_camel_case_types)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[repr(u16)]
pub enum SyntaxKind {
    // ---- trivia ----
    WHITESPACE = 0,
    LINE_COMMENT,
    BLOCK_COMMENT,

    // ---- literals and names ----
    IDENT,
    INT_NUMBER,
    CHAR,
    STRING,

    // ---- keywords ----
    AND_KW,
    AS_KW,
    BEGIN_KW,
    BREAK_KW,
    BYTE_KW,
    CONTINUE_KW,
    DECL_KW,
    DEF_KW,
    ELIF_KW,
    ELSE_KW,
    END_KW,
    EXIT_KW,
    FALSE_KW,
    IF_KW,
    INT_KW,
    IS_KW,
    LOOP_KW,
    NOT_KW,
    OR_KW,
    REF_KW,
    RETURN_KW,
    SKIP_KW,
    TRUE_KW,
    VAR_KW,

    // ---- punctuation and operators ----
    PLUS,
    MINUS,
    STAR,
    SLASH,
    PERCENT,
    BANG,
    AMP,
    PIPE,
    EQ,
    NEQ,
    LT,
    GT,
    LTEQ,
    GTEQ,
    L_PAREN,
    R_PAREN,
    L_BRACK,
    R_BRACK,
    COMMA,
    COLON,
    COLON_EQ,

    /// A character the lexer does not recognise.
    ERROR_TOKEN,
    /// Not a real token: what the parser sees past the last token.
    EOF,

    // ---- nodes ----
    SOURCE_FILE,
    FUNC_DEF,
    FUNC_DECL,
    HEADER,
    /// `is <data-type>` in a header.
    RET_TYPE,
    PARAM_LIST,
    /// `a b c as <type>` in a header.
    PARAM_GROUP,
    /// `var a b c is <type>`.
    VAR_DEF,
    /// `[ref] (int | byte) ([n] | [])*`
    TYPE,
    /// `[n]` or `[]` inside a type.
    DIM,
    /// A name being defined (function, parameter, variable, loop label).
    NAME,
    /// A use of a name.
    NAME_REF,

    BLOCK,
    SKIP_STMT,
    EXIT_STMT,
    RETURN_STMT,
    ASSIGN_STMT,
    CALL_STMT,
    IF_STMT,
    IF_CLAUSE,
    ELIF_CLAUSE,
    ELSE_CLAUSE,
    LOOP_STMT,
    BREAK_STMT,
    CONTINUE_STMT,

    LITERAL,
    PAREN_EXPR,
    PREFIX_EXPR,
    BIN_EXPR,
    CALL_EXPR,
    INDEX_EXPR,
    ARG_LIST,

    /// Input the parser could not make sense of.
    ERROR,

    #[doc(hidden)]
    __LAST,
}

use SyntaxKind::*;

impl SyntaxKind {
    pub fn is_trivia(self) -> bool {
        matches!(self, WHITESPACE | LINE_COMMENT | BLOCK_COMMENT)
    }

    pub fn from_keyword(ident: &str) -> Option<SyntaxKind> {
        Some(match ident {
            "and" => AND_KW,
            "as" => AS_KW,
            "begin" => BEGIN_KW,
            "break" => BREAK_KW,
            "byte" => BYTE_KW,
            "continue" => CONTINUE_KW,
            "decl" => DECL_KW,
            "def" => DEF_KW,
            "elif" => ELIF_KW,
            "else" => ELSE_KW,
            "end" => END_KW,
            "exit" => EXIT_KW,
            "false" => FALSE_KW,
            "if" => IF_KW,
            "int" => INT_KW,
            "is" => IS_KW,
            "loop" => LOOP_KW,
            "not" => NOT_KW,
            "or" => OR_KW,
            "ref" => REF_KW,
            "return" => RETURN_KW,
            "skip" => SKIP_KW,
            "true" => TRUE_KW,
            "var" => VAR_KW,
            _ => return None,
        })
    }

    /// How to show this kind in an "expected X" message.
    pub fn describe(self) -> &'static str {
        match self {
            IDENT => "a name",
            INT_NUMBER => "an integer",
            CHAR => "a character",
            STRING => "a string",
            AND_KW => "`and`",
            AS_KW => "`as`",
            BEGIN_KW => "`begin`",
            BREAK_KW => "`break`",
            BYTE_KW => "`byte`",
            CONTINUE_KW => "`continue`",
            DECL_KW => "`decl`",
            DEF_KW => "`def`",
            ELIF_KW => "`elif`",
            ELSE_KW => "`else`",
            END_KW => "`end`",
            EXIT_KW => "`exit`",
            FALSE_KW => "`false`",
            IF_KW => "`if`",
            INT_KW => "`int`",
            IS_KW => "`is`",
            LOOP_KW => "`loop`",
            NOT_KW => "`not`",
            OR_KW => "`or`",
            REF_KW => "`ref`",
            RETURN_KW => "`return`",
            SKIP_KW => "`skip`",
            TRUE_KW => "`true`",
            VAR_KW => "`var`",
            PLUS => "`+`",
            MINUS => "`-`",
            STAR => "`*`",
            SLASH => "`/`",
            PERCENT => "`%`",
            BANG => "`!`",
            AMP => "`&`",
            PIPE => "`|`",
            EQ => "`=`",
            NEQ => "`<>`",
            LT => "`<`",
            GT => "`>`",
            LTEQ => "`<=`",
            GTEQ => "`>=`",
            L_PAREN => "`(`",
            R_PAREN => "`)`",
            L_BRACK => "`[`",
            R_BRACK => "`]`",
            COMMA => "`,`",
            COLON => "`:`",
            COLON_EQ => "`:=`",
            EOF => "end of file",
            _ => "a token",
        }
    }
}

impl From<SyntaxKind> for rowan::SyntaxKind {
    fn from(kind: SyntaxKind) -> Self {
        rowan::SyntaxKind(kind as u16)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum DanaLanguage {}

impl rowan::Language for DanaLanguage {
    type Kind = SyntaxKind;

    fn kind_from_raw(raw: rowan::SyntaxKind) -> SyntaxKind {
        assert!(raw.0 < SyntaxKind::__LAST as u16);
        // SAFETY: `SyntaxKind` is `repr(u16)` and `raw` is in range.
        unsafe { std::mem::transmute::<u16, SyntaxKind>(raw.0) }
    }

    fn kind_to_raw(kind: SyntaxKind) -> rowan::SyntaxKind {
        kind.into()
    }
}

pub type SyntaxNode = rowan::SyntaxNode<DanaLanguage>;
pub type SyntaxToken = rowan::SyntaxToken<DanaLanguage>;
pub type SyntaxElement = rowan::SyntaxElement<DanaLanguage>;
