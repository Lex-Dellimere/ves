# Tests of `Math::Float32` and `Math::Float64`

These programs compare every function with MPFR, which gives the right answers.

## Install

Install SBCL, GCC, MPFR, GMP and the user emulators of QEMU. The check of the bounds also needs Sollya and
Gappa. It and the proof of the public functions need `cl-ppcre`, which `(ql:quickload "cl-ppcre")` fetches
once.

## Example

```bash
sbcl --script tests/math/run.lisp sine --target LinuxThumb --random 1000
```

- `run.lisp` judges functions on five targets with hard inputs, edges and random inputs. With `--full` it
  judges all 2^32 inputs of an f32 function on x86-64, and `--width 64` leaves the f32 functions out.
- `proof.lisp` builds the kernels at the level Errors.
- `proof_public.lisp` builds every public function at the level Errors, for a target or a board.
- `bounds/check.lisp` checks the tables and the error bounds of the exponentials.

Each lists its options with `--help`. [bounds.md](bounds.md) says why each function is right. `hard/` and
`hard64/` hold the inputs whose results lie closest to a tie. `oracle/search_64` finds those of f64, and is
built in `oracle` with
`gcc -O2 -I shared -o hard64 search_64/*.c -lmpfr -lgmp -lm -lpthread`.

The license is that of [Ves](../../LICENSE).
