#!/usr/bin/env bash
# Build the interpreter and run a small deterministic test suite.
# Each test program is self-contained (no interactive input required).
set -u
cd "$(dirname "$0")"

echo "Building interpreter..."
if ! make >/dev/null 2>&1; then echo "BUILD FAILED"; exit 1; fi
echo "Build OK."; echo

pass=0; fail=0
run_one () {
  name="$1"; file="$2"; expect="$3"
  out=$(./out "$file" 2>/dev/null | sed -n '/Starting interpretation/,/Interpretation complete/p')
  if printf '%s' "$out" | grep -qF -- "$expect"; then
    echo "PASS  $name"; pass=$((pass+1))
  else
    echo "FAIL  $name  (expected to contain: $expect)"; fail=$((fail+1))
  fi
}

run_one "arithmetic: sum 1..10 = 55"      tests/t_arith.txt  "55"
run_one "vector: 1+2+3 = 6"               tests/t_vector.txt "6."
run_one "matrix: A*A = [[7,10],[15,22]]"  tests/t_matrix.txt "[7., 10.]"

echo
echo "$pass passed, $fail failed"
[ "$fail" -eq 0 ]
