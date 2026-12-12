//! End-to-end tests: compile programs with the real `danac` binary and
//! clang, run them with fixed input, and compare their output with the
//! snapshots in `tests/expected/`. Skipped when clang is not installed.

use expect_test::expect_file;
use std::io::Write;
use std::path::Path;
use std::process::{Command, Stdio};

const CASES: &[(&str, &str)] = &[
    ("examples/hello_world.da", ""),
    ("examples/bubblesort.da", ""),
    ("examples/hanoi.da", "3\n"),
    ("examples/is_prime.da", "50\n"),
    ("examples/pinakes.da", "1 0 0\n2 3 0\n4 5 6\n"),
    ("examples/quicksort.da", ""),
    ("examples/reverse.da", ""),
    ("examples/vizener.da", "abcde\nehello world0"),
    ("examples/worBox.da", "dana\npeace\n"),
    ("tests/programs/semantics.da", ""),
];

fn have_clang() -> bool {
    let cc = std::env::var("DANAC_CC").unwrap_or_else(|_| "clang".into());
    Command::new(cc)
        .arg("--version")
        .output()
        .is_ok_and(|o| o.status.success())
}

#[test]
fn programs_produce_expected_output() {
    if !have_clang() {
        eprintln!("skipping: clang not found (set DANAC_CC)");
        return;
    }
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let dir = tempfile::tempdir().unwrap();
    for &(source, input) in CASES {
        let stem = Path::new(source).file_stem().unwrap().to_str().unwrap();
        let exe = dir.path().join(stem);
        let compile = Command::new(env!("CARGO_BIN_EXE_danac"))
            .arg(root.join(source))
            .arg("-o")
            .arg(&exe)
            .output()
            .unwrap();
        assert!(
            compile.status.success(),
            "{source}: {}",
            String::from_utf8_lossy(&compile.stderr)
        );

        let mut child = Command::new(&exe)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        child
            .stdin
            .take()
            .unwrap()
            .write_all(input.as_bytes())
            .unwrap();
        let run = child.wait_with_output().unwrap();
        assert!(run.status.success(), "{source} exited with {}", run.status);
        let stdout = String::from_utf8_lossy(&run.stdout);
        expect_file![root.join("tests/expected").join(format!("{stem}.out"))].assert_eq(&stdout);
    }
}

#[test]
fn errors_exit_with_status_1() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let out = Command::new(env!("CARGO_BIN_EXE_danac"))
        .arg(root.join("error_examples/renamer/UndefinedVariable.da"))
        .arg("--emit")
        .arg("llvm")
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(1));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("error[undefined-variable]"), "{stderr}");
    assert!(
        !stderr.contains('\x1b'),
        "no colour codes when stderr is not a terminal"
    );
}
