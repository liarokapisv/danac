use clap::{Parser, ValueEnum};
use danac::diagnostics::emit_stderr;
use std::path::{Path, PathBuf};
use std::process::{Command, ExitCode};

const RUNTIME: &str = include_str!("../runtime/runtime.c");

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
enum Emit {
    /// The lossless concrete syntax tree.
    Cst,
    /// The name-resolved high-level IR.
    Hir,
    /// LLVM IR (`.ll`).
    Llvm,
    /// A native executable (the default).
    Exe,
}

/// Compiler for the Dana programming language.
#[derive(Debug, Parser)]
#[command(version)]
struct Args {
    /// Source file (`.da`).
    input: PathBuf,

    /// Output path. Defaults to the input's name without extension
    /// (executable) or standard output (everything else).
    #[arg(short, long)]
    output: Option<PathBuf>,

    /// What to produce.
    #[arg(long, value_enum, default_value_t = Emit::Exe)]
    emit: Emit,

    /// Optimisation level passed to clang.
    #[arg(short = 'O', default_value_t = 2, value_parser = clap::value_parser!(u8).range(0..=3))]
    opt_level: u8,

    /// C compiler used to compile LLVM IR and the run-time library.
    #[arg(long, env = "DANAC_CC", default_value = "clang")]
    cc: String,
}

fn main() -> ExitCode {
    let args = Args::parse();
    match run(&args) {
        Ok(code) => code,
        Err(message) => {
            eprintln!("danac: {message}");
            ExitCode::from(2)
        }
    }
}

fn run(args: &Args) -> Result<ExitCode, String> {
    let name = args.input.display().to_string();
    let text =
        std::fs::read_to_string(&args.input).map_err(|e| format!("cannot read {name}: {e}"))?;
    let analysis = danac::analyze(&text);

    // The syntax tree is useful precisely when there are errors.
    if args.emit == Emit::Cst {
        write_output(args, &analysis.parse.debug_tree())?;
    }
    emit_stderr(&name, &text, &analysis.diagnostics);
    if analysis.has_errors() {
        let n = analysis.diagnostics.iter().filter(|d| d.is_error()).count();
        eprintln!(
            "danac: {n} error{} in {name}",
            if n == 1 { "" } else { "s" }
        );
        return Ok(ExitCode::FAILURE);
    }

    match args.emit {
        Emit::Cst => {}
        Emit::Hir => write_output(args, &danac::hir::pretty(&analysis.program))?,
        Emit::Llvm => write_output(args, &danac::compile_to_llvm(&analysis, &name))?,
        Emit::Exe => {
            let ir = danac::compile_to_llvm(&analysis, &name);
            let output = args
                .output
                .clone()
                .unwrap_or_else(|| args.input.with_extension(""));
            if output == args.input {
                return Err("refusing to overwrite the input file; pass -o".into());
            }
            link(args, &ir, &output)?;
        }
    }
    Ok(ExitCode::SUCCESS)
}

fn write_output(args: &Args, text: &str) -> Result<(), String> {
    match &args.output {
        Some(path) => {
            std::fs::write(path, text).map_err(|e| format!("cannot write {}: {e}", path.display()))
        }
        None => {
            print!("{text}");
            Ok(())
        }
    }
}

fn link(args: &Args, ir: &str, output: &Path) -> Result<(), String> {
    let dir =
        tempfile::tempdir().map_err(|e| format!("cannot create a temporary directory: {e}"))?;
    let ll = dir.path().join("program.ll");
    let rt = dir.path().join("runtime.c");
    std::fs::write(&ll, ir).map_err(|e| e.to_string())?;
    std::fs::write(&rt, RUNTIME).map_err(|e| e.to_string())?;
    let status = Command::new(&args.cc)
        .arg(format!("-O{}", args.opt_level))
        .arg("-Wno-override-module")
        .arg(&ll)
        .arg(&rt)
        .arg("-o")
        .arg(output)
        .status()
        .map_err(|e| format!("cannot run `{}`: {e} (set --cc or DANAC_CC)", args.cc))?;
    if !status.success() {
        return Err(format!(
            "`{}` failed ({status}); this is a compiler bug, please report it",
            args.cc
        ));
    }
    Ok(())
}
