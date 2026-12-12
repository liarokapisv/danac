//! Front-end tests over the example programs.
//!
//! * Every program in `examples/` must analyse without diagnostics.
//! * Every program in `error_examples/` must produce the diagnostic its file
//!   name describes. All rendered diagnostics are also kept in one snapshot
//!   file, so changes to message wording show up in review.

use danac::diagnostics::render_plain;
use expect_test::expect_file;
use std::path::Path;

fn read_dir(dir: &str) -> Vec<(String, String)> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut out = Vec::new();
    let mut stack = vec![root.join(dir)];
    while let Some(d) = stack.pop() {
        for entry in std::fs::read_dir(d).unwrap() {
            let path = entry.unwrap().path();
            if path.is_dir() {
                stack.push(path);
            } else if path.extension().is_some_and(|e| e == "da") {
                let rel = path.strip_prefix(root).unwrap().display().to_string();
                out.push((rel, std::fs::read_to_string(&path).unwrap()));
            }
        }
    }
    out.sort();
    out
}

#[test]
fn examples_have_no_diagnostics() {
    for (path, text) in read_dir("examples") {
        let analysis = danac::analyze(&text);
        assert!(
            analysis.diagnostics.is_empty(),
            "{path}:\n{}",
            render_plain(&path, &text, &analysis.diagnostics)
        );
    }
}

fn expected_code(stem: &str) -> &'static str {
    match stem {
        "AlreadyDefinedFunction" => "duplicate-function",
        "AlreadyDefinedLabel" => "duplicate-label",
        "AlreadyDefinedVariable" => "duplicate-variable",
        "BreakUsedOutOfLoop" => "break-outside-loop",
        "ContinueUsedOutOfLoop" => "continue-outside-loop",
        "UndefinedFunction" => "undefined-function",
        "UndefinedLabel" => "undefined-label",
        "UndefinedVariable" => "undefined-variable",
        "ArrayOnAssignLhs" | "PointerOnAssignLhs" => "assign-to-array",
        "AssignTypeMismatch" => "assign-type-mismatch",
        "ExitInFunctionWithReturnType" => "exit-in-function",
        "ExprIncompatibleTypes" => "mismatched-operands",
        "ExprProcedureCallNotAllowed" => "procedure-as-value",
        "FuncCallIncompatibleArgIntRvalueVsIntLvalue" => "ref-argument-not-lvalue",
        s if s.starts_with("FuncCallIncompatibleArg") => "argument-type-mismatch",
        s if s.starts_with("FuncCallWrongNumberOfParameters") => "wrong-argument-count",
        "InconsistentReturnTypesExitReturn" | "InconsistentReturnTypesReturnExit" => {
            "exit-in-function"
        }
        s if s.starts_with("InconsistentReturnTypes") => "wrong-return-type",
        "LvalueAxLhsWrongType" => "index-non-array",
        "LvalueAxRhsNotIntegral" => "invalid-index",
        "NoReturnInFunctionWithReturnType" => "missing-return",
        "ReturnArrayType" | "WrongReturnType" => "wrong-return-type",
        "ReturnInFunctionWithNoReturnType" | "ReturnPointerType" => "return-in-procedure",
        other => panic!("no expectation for error example {other}"),
    }
}

#[test]
fn error_examples_report_the_right_error() {
    let mut snapshot = String::new();
    for (path, text) in read_dir("error_examples") {
        let analysis = danac::analyze(&text);
        let stem = Path::new(&path).file_stem().unwrap().to_str().unwrap();
        let want = expected_code(stem);
        let rendered = render_plain(&path, &text, &analysis.diagnostics);
        assert!(
            analysis.diagnostics.iter().any(|d| d.code == want),
            "{path}: expected `{want}`, got:\n{rendered}"
        );
        snapshot += &format!("==== {path}\n{rendered}\n");
    }
    expect_file!["snapshots/error_examples.txt"].assert_eq(&snapshot);
}
