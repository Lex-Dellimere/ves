# Tests of `FloatText` and `Text::NumberText`

`g++`, MPFR, GMP and QEMU's user emulators have to be installed.

| Command | What it does |
|---|---|
| `run.lisp` | judges every function and every power of ten on five targets with fresh random numbers, ties, ends of the types and broken texts |
| `FULL=1 TARGETS=LinuxX86_64 sbcl --script run.lisp` | also writes every f32 and reads each one back |
| `expected.lisp` | writes the expected output of `programs/numbers_to_text` and `programs/text_to_numbers` |
| `judge/proof.cpp` | proves with GMP that the rounded products decide every f32 and f64 |

Each judge prints the seed of its run, and takes it as its last argument to repeat the run.
