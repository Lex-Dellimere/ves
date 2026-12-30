# How each function is shown right

An f32 function has 2^32 inputs, and the oracle judges every one of them. The run is the proof, and the error
bound only says how close the method comes. An f64 function has too many inputs to try. Its first phase decides a
result only when its proven error can't change the rounding, and its second phase is precise enough for the
hardest inputs that a complete search has found.

## Exponentials for f32

The kernel `PowerOfTwo::size` gives 2^f from two tables of 64 and 32 entries, 768 bytes, and a cubic.

| Source of error | Relative size |
|---|---|
| Cubic for 2^r - 1 on 0 to 2^-11, from Sollya | 2^-55.7 |
| The power rounded down to units of 2^-55 | 2^-55.5 |
| Five products cut to 64 bits, table entries rounded | below 2^-60 together |

The sum lies below 2^-54.5. The hardest input of e^x, -0x1.d2259ap+3, needs 2^-52 and the hardest of 2^x,
-0x1.5a3f34p-21, needs 2^-58, so the bound alone does not settle 2^x, and the run over all inputs does. 2^-150 is
the one exact tie, and it goes to 0.

## Exponentials for f64

| Phase | Method | Error, in parts of the result |
|---|---|---|
| First, `PowerOfTwo64::size` | Tables of 64 and 128 entries, 1,536 bytes, and a cubic | below 2^-60.1 |
| Second, `size_wide` | Table of 64 entries of 128 bits and a series of 13 terms, 720 bytes more | below 2^-124 |

**First phase.** Sollya bounds the cubic: it leaves 2^t - 1 by less than 2^-63.7. MPFR checks each table entry.
`bounds/power_of_two_64.gappa` adds every cut to these, and the cut of the power to 2^-64. With `first_middle = 2`
added, the size lies between 3.47 units of 2^-62 below and 3.12 above the true one, so `first_error = 4` holds for
every input. A million samples stay between -1.95 and +2.49. About one input in 130 goes to the second phase.

**Second phase.** Its size is too low by at most 7.8 units of 2^-127, and above the true one only by a part that the
constant of 192 bits leaves, below 2^-180. The parts of the 7.8 units are:

| Source | Units of 2^-127 |
|---|---|
| The last product, with `Wide::multiply` | 3 |
| The coarse entry, cut | 1.02 |
| 13 steps of the series, each at most 4 units of 2^-128, then the shift by 6 | 1.86 |
| Terms after the 13th | 1.22 |
| The power cut to 2^-128 | 0.70 |

These five are added by hand. A million samples stay between -5.75 and 0.

The hardest inputs need 2^-113 for e^x, 2^-114 for 2^x and 2^-115 for 10^x, from Lefèvre's complete searches.
2^-1075 and 10^23 are exact ties. The size is never above the true one there, so 10^23 goes down to its even
neighbour, and `join_wide` handles the tie of 2^-1075.

## Powers

x^y is 2^(y * log2 x). The first phase gives the size of the result with a proven error, and only a result whose
rounding that error could change goes on. The table gives the exact value less the one found, from models with rational
coefficients that add up every loss.

| Phase | f64, wide products | f64, words of 32 bits | f32, words of 32 bits | f32, words of 64 bits |
|---|---|---|---|---|
| Unit | 2^-63 | 2^-63 | 2^-38 | 2^-55 |
| Size of 2^f | -0.20 to 3.36 | -0.20 to 3.98 | -0.13 to 11.42 | -1.45 to 1.26 |
| y below 8 for f64 and 16 for f32 | -0.21 to 4.07 | -0.49 to 4.98 | -0.49 to 11.80 | -69 to 2,920 |
| y below 2^11 for f64 and 2^12 for f32 | -3.45 to 7.31 | -76.1 to 82.6 | -91.5 to 102.9 | -17,160 to 22,840 |

A result that stays open is a tie, or lies above or below one. A tie needs x = n^(2^j) * 2^(a * 2^j) and
y = k / 2^j, where n^k has one bit more than a fraction. Roots of whole numbers find these. For every other pair
y * ln x is compared with the logarithm of the tie, with 128 bits first for f64, then with 256, and with 128 for f32.

No list of the hardest pairs of a power exists. If the results lie like random numbers, the chance that any pair of
f64 at all lies closer to a tie than the last comparison can tell is 2^-66, and 2^-29 for f32.

## Exponentials less one and hyperbolic functions for f32

MPFR gives the error of the wide value before it is rounded, on fresh inputs along each path. Run
`bounds/check.lisp` for the present figures.

| Path | Largest error found on 2 million inputs, as part of the result |
|---|---|
| e^x - 1, the size of x from 2^-7 | 2^-52.32 |
| e^x - 1, the size of x below 2^-7 | 2^-56.35 |
| 2^x - 1, the size of x from 2^-6 | 2^-52.65 |
| 2^x - 1, the size of x below 2^-6 | 2^-56.39 |
| 10^x - 1, the size of x from 2^-8 | 2^-52.65 |
| 10^x - 1, the size of x below 2^-8 | 2^-56.37 |
| sinh, the size of x from 2^-5 | 2^-54.79 |
| sinh, the size of x below 2^-5 | 2^-61.67 |
| cosh, the size of x from 2^-8 | 2^-54.79 |
| cosh, the size of x below 2^-8 | 2^-57.47 |
| tanh, the size of x from 1/4 to 8 | 2^-55.25 |
| tanh, the size of x below 1/4 | 2^-57.70 |

The full run over all inputs shows each function right.

## Logarithms for f32

The values are held in units of 2^-56, and for base 10 in units of 2^-58 of the logarithm. The error before the one
rounding, in these units:

| Function | x above 1 | x below 1 |
|---|---|---|
| `natural` | -4.56 to 1.23 | -4.23 to 1.56 |
| `base_two` | -4.12 to 1.58 | -4.58 to 1.12 |
| `base_ten` | -5.29 to 1.65 | -4.65 to 2.29 |

`plus_one` has the bound of `natural` from 2^-7 up, and 1 unit more for x above 2^55. Below 2^-7 its relative error is
under 2^-57. Sollya proves the polynomials of the first three functions, and the cuts are added up one by one. Some inputs need 58 bits, so the run over every input decides. Beside 1 the result is small and its last place
is finer than these units suggest: the first full run found 3 wrong inputs there, 0x3F800006, 0x3F800014 and
0x3F80001C. `hard/edges.txt` holds the 8,192 inputs around 1 since then.

## Sine, cosine and tangent for f32

| Part | Sine and cosine | Tangent | Half turns |
|---|---|---|---|
| The angle as a part of a turn | 2^-54.53 | 2^-54.53, counts pi / 2 times | exact |
| Polynomial, with the numbers of the library | 2^-53.46 | 2^-55.55, numerical | 2^-53.46 |
| Low bits that the size and the square leave out | 2^-55 | 2^-56 | 2^-55 |
| Cut products and the quotient | 2^-59.7 | 2^-57.3 | 2^-59.7 |
| Together, relative to the result | 2^-52.58 | 2^-53.17 | 2^-53.02 |

Sollya proves the polynomial of the sine. A program that visits every f32 from 2^-12 up gives the first row. The cut
products are added by hand. Below 2^-12 the sine and the tangent give the input back and the cosine gives 1, which leaves
out less than half a place.

## Roots and length for f32

Each root makes a guess T in half places of the result, and whole numbers then decide on which side of T the true root
lies. This is right when the guess is less than 1 off, and it needs no bound on the rounding.

| Function | Error of the guess, in half places |
|---|---|
| `square` | -0.178 to 0.195 |
| `inverse_square` | -0.152 to 0.162 |
| `cube` | -0.254 to 0.342 |
| `of_pair` | -0.175 to 0.285 |

These are the extremes over every value of every bit that the guess reads. The first three have no
ties. `of_pair` compares T^2 with four times x^2 + y^2, and one bit says whether anything was cut, so it finds the ties.

## Arc functions for f32

| Function | Below the border | From the border up |
|---|---|---|
| `sine`, border 1/2 | 2^-57.9 | 2^-56.5 |
| `cosine`, border 1/2 | 2^-58.3 | 2^-57.4 |
| `tangent`, border 1 | 2^-58.2 | 2^-57.7 |

Sollya certifies the polynomials, and the sums are added by hand.

## The angle of a pair

`Math::Float32::angle_of` and `Math::Fixed32::angle_of` share `Math::Kernel::PairAngle`.

First phase: the pair is turned by the arc tangent of i/16. In whole numbers, (x, y) becomes (16 x + i y, 16 y - i x), so
nothing is lost. The rest has a tangent up to 0.0318, and a series of three terms gives its angle.

| Source of the error | Largest error in radians |
|---|---|
| The quotient, from an inverse with a relative error below 2^-21.8 (all 2^31 inputs tried) | 2^-48.6 |
| The square of the tangent, cut to 2^-41 | 2^-46.0 |
| The product with the series, cut | 2^-47.5 |
| The series in 32 bits | 2^-46.4 |
| The terms left out | 2^-49.8 |
| Sum | 2^-44.7 |

A result closer than 2^-44 to a border goes to the second phase. That happens to 1 pair in 12,800 for steps of a turn. For
f32 the margin is 2^-37 of the result, and 1 pair in 8,192 goes there. With the numbers 6 to 25 places apart no turn is made, and
the relative error stays below 2^-38.4.

Second phase: the pair is turned by i/16 and by j/512, both without loss. What remains is compared with the tangent of the
border, less the two table angles, in 128 bits. The error is below 2^-116 radians, and below 2^-125 for a border below 2^-20.

A border has no fraction as its tangent, except at an eighth of a turn and its multiples, where the results are exact. So no tie
exists. The fraction closest to the tangent of a border is a step of its continued fraction. All borders were searched:

| Result | Borders | Closest pair | Distance from the border |
|---|---|---|---|
| Steps of 2^-32 of a turn | 2^29, one eighth of the turn | (146396547, 963078350) | 2^-59.8 of a step, 2^-89.2 radians |
| f32 below 1/4 of pi | 2^-26 to 1/4 of pi | (0x40BF_FFFD, 0x4B7F_FFFA) | 2^-65.6 of a step, 2^-110.6 radians |
| f32 above | up to pi | (0x4B1F_74FA, 0x443F_43E9) | 2^-53.9 of a step, 2^-76.9 radians |

Every distance is larger than the error of the second phase at that size, so every pair is rounded right. For f32 more than 25
places apart, the angle lies less than 2^-51 of itself below the quotient, and a quotient of two f32 lies at least 2^-49 of itself
from a border. There a comparison of whole numbers decides.

## The quick phase on 32 bit chips

Where `Processor::has_wide_products` is false, the exponentials, the functions less one, the hyperbolic functions, the
sine, the cosine and the tangent first make a size of 32 bits with 8 bits to spare. When the size lies within its error of a tie, the function above
computes the result again, so the bits are the same. The limits are:

| Kernel | True size less the computed one, in units of 2^-31 | Share that needs both phases |
|---|---|---|
| `QuickPower` | -0.65 to 1.85, and 2 is allowed on each side | 4 of 256 |
| `QuickLessOne`, `QuickHyperbolic`, `QuickCircle::sine` | above -1 and below 7 | 7 of 256 |
| `QuickCircle::tangent` | -8 to 8, not worked out by hand | 16 of 256 |

These come from counting the cuts by hand, and for `QuickPower` and the polynomials from models on 20,000 to 200,000
inputs. The quick path runs on x86-64 too, so the oracle judged it over all inputs there.

## Random numbers

GMP or MPFR judges each distribution on fresh inputs on four targets. `library/random` states the bound of each
function in its doc line.
