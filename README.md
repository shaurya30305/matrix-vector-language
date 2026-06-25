# Matrix & Vector Language — Interpreter (OCaml)

A statically-typed, imperative toy programming language with first-class **vector** and **matrix** types, implemented end-to-end in OCaml: lexer → parser → type checker → tree-walking interpreter.

The language is expressive enough to write real numerical programs — the [`examples/`](examples) directory includes working implementations of **Gaussian elimination**, **matrix inverse via cofactors/adjoint**, **determinants**, **eigenvalue routines**, and assorted vector/matrix algebra, all written in the language itself.

## Language overview

The language is designed around numerical computing with explicit static typing. A program is a sequence of `;`-separated statements.

- **Types:** `int`, `float`, `boolean`, `vector`, `matrix` — all variables are declared with a type that is checked statically before any code runs.
- **Declarations & assignment:** `type int n := 5;`, `type matrix A := init(rows, cols);`, indexed assignment `A[i][j] := ...` / `vec[i] := ...`.
- **Control flow:** `IF cond THEN { } ELSE { }`, `WHILE cond { }`, and bounded `FOR(i, lo, hi) { }`.
- **Vector operations:** addition, scalar multiplication, dot product, cross product, magnitude, dimension.
- **Matrix operations:** addition, multiplication (`*m`), transpose, determinant (`_|| ... ||_`), construction via `init(rows, cols)`.
- **I/O:** `INPUT(int)` / `INPUT(float)` read from stdin; `PRINT(expr)` writes a value.

Errors are reported in three distinct phases: **syntax errors** (with line/column), **type errors** (with the offending expression), and **runtime errors** (e.g. dimension mismatch, division by zero).

## Architecture

The implementation is a classic interpreter pipeline:

| Stage | File | Tool |
|-------|------|------|
| Lexer (tokenizer) | `vm.mll` | `ocamllex` |
| Parser / grammar | `parser.mly` | `ocamlyacc` |
| Abstract syntax tree | `ast.ml` | — |
| Static type checker | `typecheck.ml` | — |
| Interpreter (evaluator) | `interpreter.ml` | — |
| Driver / harness | `test.ml` | — |

The driver reads a source file, parses it to an AST, runs the type checker (which builds a typed environment and rejects ill-typed programs), then evaluates the program and prints the final variable environment.

## Build

Requires the OCaml toolchain (`ocamlc`, `ocamllex`, `ocamlyacc`):

```bash
make            # builds the `out` executable
./out examples/gaussian.txt
make clean      # removes generated artifacts
```

Examples that use `INPUT(...)` read from stdin, so pipe values in, e.g.:

```bash
printf '1\n2\n3\n4\n5\n6\n7\n8\n9\n10\n11\n12\n13\n14\n15\n' | ./out examples/vecsum.txt
```

## Testing

A small deterministic test suite (no interactive input needed) lives in [`tests/`](tests) and is driven by `run_tests.sh`. It builds the interpreter and checks three programs against known answers:

```bash
./run_tests.sh
```

Expected output:

```
Building interpreter...
Build OK.

PASS  arithmetic: sum 1..10 = 55
PASS  vector: 1+2+3 = 6
PASS  matrix: A*A = [[7,10],[15,22]]

3 passed, 0 failed
```

| Test | Program | Checks |
|------|---------|--------|
| arithmetic | `tests/t_arith.txt` | `FOR` loop accumulates 1..10 → 55 |
| vector | `tests/t_vector.txt` | vector indexing + float sum → 6 |
| matrix | `tests/t_matrix.txt` | matrix multiply `A *m A` → `[[7,10],[15,22]]` |

## Examples

See [`examples/`](examples): `gaussian.txt` (linear-system solver via matrix inverse), `matrixdeterminant.txt`, `inverse.txt`, `eigenvalues.txt`, `matrixmultiply.txt`, `matrixtranspose.txt`, `vecsum.txt`, `while.txt`, and more.
