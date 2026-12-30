# Whole numbers and fixed point: why each function is right

The bytes are what one call adds to a program, tables included.

## Math::Bits

| Function | Table bytes | Code and table bytes, x86-64 / Thumb / RISC-V 32 | Judged on | Method and why it is right |
|---|---|---|---|---|
| `ones_8` | 0 | 48 / 32 / 64 | every input, GMP or MPFR alone | Sums of neighbours in fields that can not overflow |
| `leading_zeros_8` | 0 | 72 / 16 / 80 | every input, GMP or MPFR alone | All bits below the highest 1 are filled, and the ones counted |
| `trailing_zeros_8` | 0 | 64 / 32 / 72 | every input, GMP or MPFR alone | `(x - 1) & ~x` has a 1 for each zero below the lowest 1 |
| `reversed_8` | 0 | 64 / 16 / 64 | every input, GMP or MPFR alone | Neighbours change places at each width |
| `rotated_left_8` | 0 | 64 / 32 / 56 | every value with every count | Two shifts whose counts sum to the width |
| `rotated_right_8` | 0 | 56 / 32 / 56 | every value with every count | Two shifts whose counts sum to the width |
| `ones_16` | 0 | 48 / 48 / 88 | every input, GMP or MPFR alone | Sums of neighbours in fields that can not overflow |
| `leading_zeros_16` | 0 | 72 / 16 / 120 | every input, GMP or MPFR alone | All bits below the highest 1 are filled, and the ones counted |
| `trailing_zeros_16` | 0 | 64 / 32 / 104 | every input, GMP or MPFR alone | `(x - 1) & ~x` has a 1 for each zero below the lowest 1 |
| `reversed_16` | 0 | 104 / 16 / 104 | every input, GMP or MPFR alone | Neighbours change places at each width |
| `rotated_left_16` | 0 | 56 / 32 / 56 | every value with every count | Two shifts whose counts sum to the width |
| `rotated_right_16` | 0 | 56 / 32 / 56 | every value with every count | Two shifts whose counts sum to the width |
| `ones_32` | 0 | 48 / 48 / 96 | every input | Sums of neighbours in fields that can not overflow |
| `leading_zeros_32` | 0 | 64 / 16 / 128 | every input | All bits below the highest 1 are filled, and the ones counted |
| `trailing_zeros_32` | 0 | 56 / 24 / 104 | every input | `(x - 1) & ~x` has a 1 for each zero below the lowest 1 |
| `reversed_32` | 0 | 120 / 16 / 144 | every input | Neighbours change places at each width |
| `rotated_left_32` | 0 | 56 / 24 / 48 | edges and samples | Two shifts whose counts sum to the width |
| `rotated_right_32` | 0 | 56 / 24 / 48 | edges and samples | Two shifts whose counts sum to the width |
| `ones_64` | 0 | 48 / 72 / 128 | edges and samples | Sums of neighbours in fields that can not overflow |
| `leading_zeros_64` | 0 | 64 / 32 / 152 | edges and samples | All bits below the highest 1 are filled, and the ones counted |
| `trailing_zeros_64` | 0 | 56 / 48 / 160 | edges and samples | `(x - 1) & ~x` has a 1 for each zero below the lowest 1 |
| `reversed_64` | 0 | 232 / 24 / 336 | edges and samples | Neighbours change places at each width |
| `rotated_left_64` | 0 | 56 / 88 / 144 | edges and samples | Two shifts whose counts sum to the width |
| `rotated_right_64` | 0 | 56 / 88 / 144 | edges and samples | Two shifts whose counts sum to the width |

## Math::Whole

| Function | Table bytes | Code and table bytes, x86-64 / Thumb / RISC-V 32 | Judged on | Method and why it is right |
|---|---|---|---|---|
| `square_root_8` | 0 | 112 / 56 / 88 | every input, GMP or MPFR alone | One bit at a time, each kept only when its square fits. Promise `result * result <= value`, proven |
| `nearest_square_root_8` | 0 | 120 / 56 / 96 | every input, GMP or MPFR alone | One bit at a time, each kept only when its square fits. No tie exists |
| `square_root_16` | 0 | 112 / 56 / 88 | every input, GMP or MPFR alone | One bit at a time, each kept only when its square fits. Promise `result * result <= value`, proven |
| `nearest_square_root_16` | 0 | 120 / 56 / 88 | every input, GMP or MPFR alone | One bit at a time, each kept only when its square fits. No tie exists |
| `square_root_32` | 96 | 352 / 208 / 352 | every input | The guess is at most 1 too low (note 1), then `left > 2 * root` in whole numbers decides. Promise `result * result <= value`, proven |
| `nearest_square_root_32` | 96 | 336 / 200 / 344 | every input | The guess is at most 1 too low (note 1), then `left > root` in whole numbers decides. No tie exists |
| `square_root_64` | 96 | 432 / 368 / 624 | edges and samples | The guess is at most 1 too low (note 1), then `left > 2 * root` in whole numbers decides. Promise `result * result <= value`, proven |
| `nearest_square_root_64` | 96 | 416 / 368 / 616 | edges and samples | The guess is at most 1 too low (note 1), then `left > root` in whole numbers decides. No tie exists |
| `cube_root_32` | 0 | 152 / 88 / 128 | every input | One bit at a time in whole numbers |
| `cube_root_64` | 112 | 496 / 416 / 664 | edges and samples | The guess is at most 1 too low (note 2), then `x - r^3 > 3r(r + 1)` decides |
| `divide_up_32` | 0 | 80 / 32 / 48 | edges and samples | Quotient plus 1 when a rest is left |
| `divide_nearest_32` | 0 | 120 / 48 / 80 | edges and samples | The rest is compared with what is left of the divisor, ties to even |
| `divide_down_signed_32` | 0 | 80 / 24 / 48 | edges and samples | Quotient less 1 when the rest is below 0 |
| `divide_up_signed_32` | 0 | 88 / 24 / 56 | edges and samples | Quotient plus 1 when the rest is above 0 |
| `divide_nearest_signed_32` | 0 | 144 / 40 / 72 | edges and samples | As `divide_nearest`, from the quotient rounded down |
| `greatest_common_divisor_32` | 0 | 264 / 152 / 240 | edges and samples | Halving and subtracting. Each of the 64 steps takes a bit away, so it always ends |
| `power_32` | 0 | 368 / 432 / 504 | edges and samples | Six squarings, each with its upper half watched. `Nothing` when a part is lost |
| `multiply_divide_32` | 0 | 72 / 32 / 56 | edges and samples | A division of 64 bits |
| `divide_up_64` | 0 | 80 / 72 / 128 | edges and samples | Quotient plus 1 when a rest is left |
| `divide_nearest_64` | 0 | 120 / 112 / 192 | edges and samples | The rest is compared with what is left of the divisor, ties to even |
| `divide_down_signed_64` | 0 | 72 / 168 / 248 | edges and samples | Quotient less 1 when the rest is below 0 |
| `divide_up_signed_64` | 0 | 72 / 176 / 272 | edges and samples | Quotient plus 1 when the rest is above 0 |
| `divide_nearest_signed_64` | 0 | 112 / 216 / 360 | edges and samples | As `divide_nearest`, from the quotient rounded down |
| `greatest_common_divisor_64` | 0 | 280 / 360 / 584 | edges and samples | Halving and subtracting. Each of the 128 steps takes a bit away, so it always ends |
| `power_64` | 0 | 328 / 416 / 488 | edges and samples | Six squarings, each with its upper half watched. `Nothing` when a part is lost |
| `multiply_divide_64` | 64 | 656 / 1024 / 1584 | edges and samples | Moeller and Granlund, algorithm 4, with the inverse of note 3 |

## Math::Divisor

| Function | Table bytes | Code and table bytes, x86-64 / Thumb / RISC-V 32 | Judged on | Method and why it is right |
|---|---|---|---|---|
| `of_32 and divide_32` | 64 | 480 / 320 / 504 | edges and samples | Granlund and Montgomery, theorem 4.2, with the inverse of note 3 |
| `of_64 and divide_64` | 64 | 632 / 864 / 1304 | edges and samples | Granlund and Montgomery, theorem 4.2, with the inverse of note 3 |

## Math::Turn

| Function | Table bytes | Code and table bytes, x86-64 / Thumb / RISC-V 32 | Judged on | Method and why it is right |
|---|---|---|---|---|
| `from_degrees_32` | 0 | 72 / 32 / 64 | every input | No tie exists: the true value lies 1/90 or more from an edge, and the multiplier errs by less than 1/700 |
| `from_degrees_16` | 0 | 80 / 56 / 96 | every input | The multiplier errs by less than 1/110 of a step and quotients are 1/45 apart, so the floor is exact. The rest finds the ties |
| `to_degrees_32` | 0 | 64 / 40 / 80 | every input | `x * 45 / 8192` in whole numbers, ties to even |
| `to_degrees_16` | 0 | 40 / 16 / 40 | every input, GMP or MPFR alone | `x * 360` is a fixed32 |
| `from_radians_32` | 0 | 104 / 88 / 224 | every input | The error is below 2^-31 of a step, and the full run decides |
| `from_radians_16` | 0 | 104 / 88 / 216 | every input | The same product, rounded once at 16 bits |
| `to_radians_32` | 0 | 80 / 64 / 160 | every input | The error is below 2^-46 of a step, and the full run decides |
| `to_radians_16` | 0 | 72 / 32 / 72 | every input, GMP or MPFR alone | Pi as 6.28 in two parts of 16 bits |
| `shorter_32` | 0 | 40 / 16 / 40 | every input | Whole numbers, ties to even |

## Math::Fraction16

| Function | Table bytes | Code and table bytes, x86-64 / Thumb / RISC-V 32 | Judged on | Method and why it is right |
|---|---|---|---|---|
| `sine` | 160 | 352 / 264 / 336 | every input, GMP or MPFR alone | A cubic for each piece, searched for until every input was right |
| `cosine` | 160 | 360 / 272 / 344 | every input, GMP or MPFR alone | A cubic for each piece, searched for until every input was right |
| `sine_and_cosine` | 160 | 440 / 328 / 400 | every input, GMP or MPFR alone | A cubic for each piece, searched for until every input was right |
| `exponential_two` | 80 | 224 / 168 / 224 | every input, GMP or MPFR alone | A cubic for each piece, searched for until every input was right |
| `logarithm_two` | 160 | 360 / 264 / 400 | every input, GMP or MPFR alone | A cubic for each piece, searched for until every input was right. The result is a fixed32 |
| `square_root` | 96 | 368 / 224 / 368 | every input, GMP or MPFR alone | `nearest_square_root_32` of `x * 2^15` |
| `inverse_square_root` | 96 | 416 / 272 / 416 | every input, GMP or MPFR alone | The guess is at most 1 too low, then `p^2 x` is compared modulo 2^32. The result is a part and a power |
| `angle_of` | 329 | 1000 / 744 / 952 | every input | Two exact turns, then a comparison with the border. Error below 2^-31 of a step. The closest pair, (32485, 718), lies 2^-28.8 from a border |
| `length_of` | 96 | 384 / 224 / 376 | every input | `nearest_square_root_32` of the exact sum |
| `multiply_add` | 0 | 120 / 64 / 88 | edges and samples | An exact sum in 32 bits, rounded once |

## Math::Fraction32

| Function | Table bytes | Code and table bytes, x86-64 / Thumb / RISC-V 32 | Judged on | Method and why it is right |
|---|---|---|---|---|
| `sine` | 480 | 848 / 712 / 936 | every input | Pieces of degree 8, error below 2^-53, last bits changed until every input was right |
| `cosine` | 480 | 856 / 720 / 936 | 0 of 16 parts of every input | `sine(angle + quarter)`, so it follows from the sine |
| `sine_and_cosine` | 480 | 920 / 776 / 1016 | 0 of 16 parts of every input | The two functions above |
| `exponential_two` | 240 | 568 / 456 / 664 | every input | Pieces of degree 8, error below 2^-54, last bits changed until every input was right |
| `logarithm_two` | 416 | 784 / 616 / 896 | every input | Pieces of degree 8, error below 2^-43, last bits changed until every input was right. The result is a fixed32 |
| `square_root` | 96 | 440 / 384 / 640 | every input | `nearest_square_root_64` of `x * 2^31` |
| `inverse_square_root` | 96 | 536 / 504 / 776 | every input | The guess is at most 1 too low, then `p^2 x` is compared modulo 2^64. The result is a part and a power |
| `length_of` | 96 | 456 / 400 / 680 | edges and samples | `nearest_square_root_64` of the exact sum |
| `multiply_add` | 0 | 136 / 128 / 200 | edges and samples | An exact sum in 64 bits, rounded once |

## Math::Fixed32

| Function | Table bytes | Code and table bytes, x86-64 / Thumb / RISC-V 32 | Judged on | Method and why it is right |
|---|---|---|---|---|
| `sine` | 480 | 840 / 688 / 904 | every input | The curve of `Fraction32::sine`, rounded once at 16 bits |
| `cosine` | 480 | 848 / 696 / 912 | 0 of 16 parts of every input | `sine(angle + quarter)`, so it follows from the sine |
| `sine_and_cosine` | 480 | 912 / 752 / 992 | every input | The two functions above |
| `tangent` | 544 | 1656 / 2216 / 3136 | every input | Sine over cosine, relative error below 2^-51, and the full run decides. It uses `Math::Kernel::Circle` |
| `exponential_two` | 240 | 616 / 488 / 744 | every input | The curve of `Fraction32::exponential_two`, rounded once |
| `exponential` | 240 | 768 / 640 / 1056 | every input | The same curve and a first order step for the rest, error below 2^-52 of the result |
| `logarithm` | 416 | 840 / 696 / 1080 | every input | The curve of `logarithm_two` times ln 2, searched for together with it |
| `logarithm_two` | 416 | 784 / 616 / 904 | every input | Pieces of degree 8, error below 2^-43, last bits changed until every input was right |
| `square_root` | 96 | 440 / 384 / 640 | every input | `nearest_square_root_64` of `x * 2^16` |
| `inverse_square_root` | 96 | 448 / 424 / 680 | every input | Error below 2^-59. An edge would need `(2p + 1)^2 x = 2^50`, so none is closer than 2^-51 |
| `reciprocal` | 64 | 480 / 376 / 560 | every input | The exact inverse of note 3, rounded once. No tie exists |
| `divide` | 64 | 664 / 488 / 656 | edges and samples | Moeller and Granlund, algorithm 4, and the rest decides, ties to even |
| `angle_of` | 584 | 2744 / 2744 / 3520 | the 2,393 closest pairs, edges and samples | Proven for every pair in `tests/math/bounds.md`, "The angle of a pair". `Fraction32::angle_of` is the same function |
| `length_of` | 96 | 456 / 400 / 680 | edges and samples | `nearest_square_root_64` of the exact sum |
| `multiply_add` | 0 | 112 / 104 / 152 | edges and samples | An exact sum in 64 bits, rounded once |

## Notes

The bounds in notes 1 to 3 come from an analysis by hand, not from a proof checker.

1. Square root. The table gives the inverse root to 1 part in 1,450. One step gives it to 2^-20, and one step of the
   root gives an error of -3/2 of its square, so the guess lies below the root by less than 2^-8 before it is cut.
   For 64 bits the step is made smaller by 2^-17 or more, which is more than the 2^-30 by which the cut products could
   raise it. For 32 bits every input was tried.
2. Cube root of 64 bits. The table gives 1 part in 576, two steps give 2^-31, the cut products add 2^-27, and 2^-26 is
   taken off, so the guess is never too high and less than 1 too low.
3. The inverse `(2^(2n) - 1) / d - 2^n` of a number `d` with its top bit set. Two steps for 32 bits and three for 64
   give a guess that is right or 1 too low, and one product in whole numbers then corrects it. For 32 bits:
   every input.
4. `Math::Exact`: a sum is exact, and a product, a quotient by a `u32` and a shift are at most 2^-128 off. The error
   that each function can have stands in its doc line.

5. `Math::Bits` uses an instruction where the target has one, so its runs on x86-64 judge `popcnt` and `bsr`. The
   way without instructions, which RISC-V takes, was built for x86-64 too (`plain/`) and judged by itself:
- `ones_32` without instructions: 0 of 16 parts of every input
- `leading_zeros_32` without instructions: 0 of 16 parts of every input
- `trailing_zeros_32` without instructions: 0 of 16 parts of every input
- `reversed_32` without instructions: 0 of 16 parts of every input
6. `Steps::long` has one way for 64 bit words and one for 32 bit words. Both give the product divided by 2^32 and
   rounded down, since `floor((h * 2^32 + l) * r / 2^32)` is `h * r + floor(l * r / 2^32)` for whole numbers. The full
   runs took the first way, and the samples on Thumb and RISC-V 32 took the second.
