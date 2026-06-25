# Matrix & Vector Language — Interpreter (OCaml)

A statically-typed, imperative toy programming language with first-class **vector** and **matrix** types, implemented end-to-end in OCaml: lexer → parser → type checker → tree-walking interpreter.

The language is expressive enough to write real numerical programs — the [`examples/`](examples) directory includes working implementations of **Gaussian elimination**, **matrix inverse via cofactors/adjoint**, **determinants**, **eigenvalue routines**, and assorted vector/matrix algebra, all written in the language itself.

## Language features

- **Types:** `int`, `float`, `boolean`, `vector`, `matrix`, with static type checking before execution.
- **Declarations & assignment:** `type int n := INPUT(int);`, `A[i][j] := ...`, indexed access for vectors and matrices.
- **Control flow:** `IF ... THEN { } ELSE { }`, `WHILE`, and bounded `FOR(i, lo, hi) { }`.
- **Vector ops:** addition, scalar multiplication, dot product, cross product, magnitude (`_| ... |_`), dimension.
- **Matrix ops:** addition, multiplication (`*m`), transpose, determinant (`_|| ... ||_`), construction via `init(rows, cols)`.
- **I/O:** `INPUT(int|float)` and `PRINT(...)`.

## Architecture

| Stage | File | Tool |
|-------|------|------|
| Lexer | `vm.mll` | `ocamllex` |
| Parser / grammar | `parser.mly` | `ocamlyacc` |
| Abstract syntax tree | `ast.ml` | — |
| Static type checker | `typecheck.ml` | — |
| Interpreter (evaluator) | `interpreter.ml` | — |
| Driver / test harness | `test.ml` | — |

The driver parses a source file into an AST, runs the type checker (raising a typed error on mismatch), then evaluates the program and prints the final variable environment. Syntax, type, and runtime errors are reported separately with location info.

## Build & run

Requires the OCaml toolchain (`ocamlc`, `ocamllex`, `ocamlyacc`).

```bash
make                 # builds the `out` executable
./out examples/gaussian.txt
```

`make clean` removes generated artifacts.

## Examples

See [`examples/`](examples) — e.g. `gaussian.txt` (linear-system solver via matrix inverse), `matrixdeterminant.txt`, `inverse.txt`, `eigenvalues.txt`, `matrixmultiply.txt`, `vecsum.txt`.

Design notes and diagrams are in [`docs/`](docs).
