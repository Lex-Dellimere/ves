// 2^x - 1 and 10^x - 1 as MPFR functions of the same shape as mpfr_expm1.
#pragma once

#include <mpfr.h>

int exact_two_less_one(mpfr_t result, const mpfr_t input, mpfr_rnd_t mode);
int exact_ten_less_one(mpfr_t result, const mpfr_t input, mpfr_rnd_t mode);
