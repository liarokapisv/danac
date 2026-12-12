use super::parse;
use expect_test::{Expect, expect};
use std::path::Path;

fn check(text: &str, expect: Expect) {
    let parse = parse(text);
    assert_eq!(parse.syntax().to_string(), text, "tree must be lossless");
    expect.assert_eq(&parse.debug_tree());
}

fn example_files(dir: &str) -> Vec<(String, String)> {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join(dir);
    let mut files: Vec<_> = walk(&dir)
        .into_iter()
        .filter(|p| p.extension().is_some_and(|e| e == "da"))
        .map(|p| {
            (
                p.display().to_string(),
                std::fs::read_to_string(&p).unwrap(),
            )
        })
        .collect();
    files.sort();
    files
}

fn walk(dir: &Path) -> Vec<std::path::PathBuf> {
    let mut out = Vec::new();
    for entry in std::fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() {
            out.extend(walk(&path))
        } else {
            out.push(path)
        }
    }
    out
}

#[test]
fn examples_parse_cleanly_and_round_trip() {
    for (path, text) in example_files("examples")
        .into_iter()
        .chain(example_files("error_examples"))
    {
        let parse = parse(&text);
        assert_eq!(parse.syntax().to_string(), text, "{path}: not lossless");
        assert!(parse.errors.is_empty(), "{path}: {:#?}", parse.errors);
    }
}

#[test]
fn layout_and_trivia() {
    check(
        "def main # entry\n    var x is int\n    if x > 0: x := 1\n    else:\n        skip\n",
        expect![[r##"
            SOURCE_FILE@0..78
              FUNC_DEF@0..77
                DEF_KW@0..3 "def"
                WHITESPACE@3..4 " "
                HEADER@4..8
                  NAME@4..8
                    IDENT@4..8 "main"
                WHITESPACE@8..9 " "
                LINE_COMMENT@9..16 "# entry"
                WHITESPACE@16..21 "\n    "
                VAR_DEF@21..33
                  VAR_KW@21..24 "var"
                  WHITESPACE@24..25 " "
                  NAME@25..26
                    IDENT@25..26 "x"
                  WHITESPACE@26..27 " "
                  IS_KW@27..29 "is"
                  WHITESPACE@29..30 " "
                  TYPE@30..33
                    INT_KW@30..33 "int"
                WHITESPACE@33..38 "\n    "
                BLOCK@38..77
                  IF_STMT@38..77
                    IF_CLAUSE@38..54
                      IF_KW@38..40 "if"
                      WHITESPACE@40..41 " "
                      BIN_EXPR@41..46
                        NAME_REF@41..42
                          IDENT@41..42 "x"
                        WHITESPACE@42..43 " "
                        GT@43..44 ">"
                        WHITESPACE@44..45 " "
                        LITERAL@45..46
                          INT_NUMBER@45..46 "0"
                      COLON@46..47 ":"
                      WHITESPACE@47..48 " "
                      BLOCK@48..54
                        ASSIGN_STMT@48..54
                          NAME_REF@48..49
                            IDENT@48..49 "x"
                          WHITESPACE@49..50 " "
                          COLON_EQ@50..52 ":="
                          WHITESPACE@52..53 " "
                          LITERAL@53..54
                            INT_NUMBER@53..54 "1"
                    WHITESPACE@54..59 "\n    "
                    ELSE_CLAUSE@59..77
                      ELSE_KW@59..63 "else"
                      COLON@63..64 ":"
                      WHITESPACE@64..73 "\n        "
                      BLOCK@73..77
                        SKIP_STMT@73..77
                          SKIP_KW@73..77 "skip"
              WHITESPACE@77..78 "\n"
        "##]],
    );
}

#[test]
fn dangling_else_belongs_to_the_aligned_if() {
    let text = "def main\n    if a:\n        if b:\n            skip\n    else:\n        exit\n";
    let parse = parse(text);
    assert!(parse.errors.is_empty(), "{:?}", parse.errors);
    let file = parse.tree();
    let main = match file.items().next().unwrap() {
        super::ast::Item::FuncDef(f) => f,
        _ => panic!(),
    };
    let outer = match main.body().unwrap().stmts().next().unwrap() {
        super::ast::Stmt::If(i) => i,
        _ => panic!(),
    };
    assert!(
        outer.else_clause().is_some(),
        "else must attach to the outer if"
    );
}

#[test]
fn precedence() {
    let parse = parse("def main\n    if not a + b * c = d and e or f: skip\n");
    assert!(parse.errors.is_empty());
    // ((not ((a + (b * c)) = d)) and e) or f
    let text: String = parse
        .syntax()
        .descendants()
        .filter(|n| {
            n.kind() == super::SyntaxKind::BIN_EXPR || n.kind() == super::SyntaxKind::PREFIX_EXPR
        })
        .map(|n| format!("[{}]", n.text()))
        .collect();
    expect![[r#"[not a + b * c = d and e or f][not a + b * c = d and e][not a + b * c = d][a + b * c = d][a + b * c][b * c]"#]]
        .assert_eq(&text);
}

#[test]
fn recovers_and_keeps_going() {
    check(
        "def main\n    x := \n    y := 1 +\n    z := @ 2\n    loop\n        skip\n",
        expect![[r#"
            SOURCE_FILE@0..67
              FUNC_DEF@0..66
                DEF_KW@0..3 "def"
                WHITESPACE@3..4 " "
                HEADER@4..8
                  NAME@4..8
                    IDENT@4..8 "main"
                WHITESPACE@8..13 "\n    "
                BLOCK@13..66
                  ASSIGN_STMT@13..17
                    NAME_REF@13..14
                      IDENT@13..14 "x"
                    WHITESPACE@14..15 " "
                    COLON_EQ@15..17 ":="
                  WHITESPACE@17..23 " \n    "
                  ASSIGN_STMT@23..31
                    NAME_REF@23..24
                      IDENT@23..24 "y"
                    WHITESPACE@24..25 " "
                    COLON_EQ@25..27 ":="
                    WHITESPACE@27..28 " "
                    BIN_EXPR@28..31
                      LITERAL@28..29
                        INT_NUMBER@28..29 "1"
                      WHITESPACE@29..30 " "
                      PLUS@30..31 "+"
                  WHITESPACE@31..36 "\n    "
                  ASSIGN_STMT@36..42
                    NAME_REF@36..37
                      IDENT@36..37 "z"
                    WHITESPACE@37..38 " "
                    COLON_EQ@38..40 ":="
                    WHITESPACE@40..41 " "
                    ERROR@41..42
                      ERROR_TOKEN@41..42 "@"
                  WHITESPACE@42..43 " "
                  ERROR@43..44
                    INT_NUMBER@43..44 "2"
                  WHITESPACE@44..49 "\n    "
                  LOOP_STMT@49..66
                    LOOP_KW@49..53 "loop"
                    WHITESPACE@53..62 "\n        "
                    BLOCK@62..66
                      SKIP_STMT@62..66
                        SKIP_KW@62..66 "skip"
              WHITESPACE@66..67 "\n"
            error@17..17: expected an expression
            error@31..31: expected an expression
            error@41..42: unexpected character `@`
            error@43..44: expected a statement
            error@53..53: expected `:`
        "#]],
    );
}
