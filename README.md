# danac

A compiler for [Dana](https://courses.softlab.ntua.gr/compilers/2017a/dana2017.pdf), the small statically typed
language from the NTUA compilers course (2016–2017). Dana has `int` and `byte`, fixed-size arrays, nested functions
with lexical scope, labelled loops, and an optional indentation-based syntax.

This is a rewrite in Rust of the original Haskell implementation (still on `master`). The original was an
experiment in annotating ASTs through multi-sorted higher-order functors (compdata). This version uses the
architecture of modern IDE-grade compilers instead: a lossless syntax tree, a resilient parser, and flat IRs with
side tables.

## Usage

```sh
cargo build --release
./target/release/danac examples/hello_world.da     # produces ./examples/hello_world
./target/release/danac prog.da -o prog -O3
./target/release/danac prog.da --emit llvm          # or: cst, hir
```

Requires `clang` (LLVM 15 or newer) to build executables; set `--cc` or `DANAC_CC` to use another one. The exit
status is 0 on success, 1 when the program has errors, and 2 when something else went wrong.

## Architecture

```text
text ─lex─► tokens ─parse─► CST ─lower + resolve─► HIR ─check─► types ─captures─► LLVM IR ─clang─► executable
```

| Stage | Module | Output |
|---|---|---|
| Lexing | `syntax/lexer.rs` | Every byte in exactly one token, including whitespace, comments and bad characters |
| Parsing | `syntax/parser.rs`, `syntax/grammar.rs` | A lossless [rowan](https://github.com/rust-analyzer/rowan) green tree plus syntax errors |
| Typed AST | `syntax/ast.rs` | Zero-cost typed views over CST nodes |
| Lowering | `hir/lower.rs` | A flat, name-resolved HIR in arenas, with source ranges |
| Type checking | `check.rs` | A dense `ExprId → Ty` side table plus diagnostics |
| Capture analysis | `captures.rs` | For each function, the outer variables it needs |
| Code generation | `codegen.rs` | Textual LLVM IR (opaque pointers) |

Some design points:

- **Lossless, resilient parsing.** The parser follows rust-analyzer: grammar functions emit start/token/finish
  events and never touch trivia, and a sink turns the events into a rowan tree that reproduces the input byte
  for byte. Unknown tokens are wrapped in `ERROR` nodes and parsing continues, so one run reports every syntax
  error, followed by the scope and type errors in the parts that did parse.
- **Layout without virtual tokens.** The off-side rule is decided in the parser from token columns: a block that
  doesn't use `begin` ends at the first line whose first token is not to the right of the block's guide keyword
  (`def`, `if`, `elif`, `else`, `loop`). A continuation line has to be indented further than the statement it
  continues, which keeps a missing operand from swallowing the next line.
- **Conditions and expressions share one Pratt parser.** The grammar overlaps (`(cond)` versus `(expr)`), so the
  type checker decides which is which. That also gives better messages, such as "a condition cannot be used as a
  value".
- **IDs and side tables, not annotated trees.** The HIR refers to variables, functions and loops by typed arena
  indices. Each analysis returns a dense table keyed by those indices.
- **Errors don't cascade.** Unresolved names lower to an explicit `Missing` node and failed checks produce
  `Ty::Error`, which is compatible with everything, so each mistake is reported once.
- **Lambda lifting instead of static links.** Every nested function is lifted to the top level. A function gets a
  pointer to each outer variable it uses, directly or through the functions it calls (a fixpoint over the call
  graph), as an extra parameter.
- **Conditions compile to jumps**, which makes `and` and `or` short-circuit for free.

## Language notes

The compiler follows the course specification, with these choices where it is silent:

- `int` is 32 bits. `byte` is unsigned 8 bits, and its arithmetic and comparisons are unsigned.
- Scoping is sequential, as in Pascal: a name is visible after its definition. Mutual recursion goes through
  `decl`, and every `decl` must be followed by a matching `def` in the same function.
- A function with a return type must not be able to reach its end without `return`; this is checked statically.
- The top-level function takes no parameters and returns nothing.
- Built-in library functions can be shadowed.

## Tests

```sh
cargo test
```

- Parser snapshots and round-trip tests on every example.
- Every program in `examples/` must produce no diagnostics.
- Every program in `error_examples/` must produce the error its file name describes. All rendered diagnostics are
  kept in `tests/snapshots/error_examples.txt`.
- End-to-end tests compile and run the examples and `tests/programs/semantics.da` and compare their output with
  `tests/expected/` (skipped without clang).

To update snapshots after an intended change, run `UPDATE_EXPECT=1 cargo test` and review the diff.
