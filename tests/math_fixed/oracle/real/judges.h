// The judges of the fixed point functions.
#ifndef REAL_JUDGES_H
#define REAL_JUDGES_H

#include "shared/judge.h"

#define DECLARE_JUDGE(name) \
    Verdict judge_##name(Worker *worker, const uint64_t *inputs, uint64_t *right)

DECLARE_JUDGE(from_degrees_32);
DECLARE_JUDGE(from_degrees_16);
DECLARE_JUDGE(to_degrees_32);
DECLARE_JUDGE(to_degrees_16);
DECLARE_JUDGE(from_radians_32);
DECLARE_JUDGE(from_radians_16);
DECLARE_JUDGE(to_radians_32);
DECLARE_JUDGE(to_radians_16);
DECLARE_JUDGE(shorter_32);
DECLARE_JUDGE(sine_16);
DECLARE_JUDGE(cosine_16);
DECLARE_JUDGE(both_16);
DECLARE_JUDGE(power_16);
DECLARE_JUDGE(logarithm_16);
DECLARE_JUDGE(fraction_root_16);
DECLARE_JUDGE(inverse_root_16);
DECLARE_JUDGE(length_16);
DECLARE_JUDGE(sum_16);
DECLARE_JUDGE(angle_16);
DECLARE_JUDGE(sine_32);
DECLARE_JUDGE(cosine_32);
DECLARE_JUDGE(both_32);
DECLARE_JUDGE(power_two_32);
DECLARE_JUDGE(logarithm_two_32);
DECLARE_JUDGE(fraction_root_32);
DECLARE_JUDGE(inverse_root_32);
DECLARE_JUDGE(length_32);
DECLARE_JUDGE(sum_32);
DECLARE_JUDGE(angle_32);
DECLARE_JUDGE(fixed_sine);
DECLARE_JUDGE(fixed_cosine);
DECLARE_JUDGE(fixed_tangent);
DECLARE_JUDGE(fixed_power_two);
DECLARE_JUDGE(fixed_exponential);
DECLARE_JUDGE(fixed_logarithm);
DECLARE_JUDGE(fixed_logarithm_two);
DECLARE_JUDGE(fixed_root);
DECLARE_JUDGE(fixed_inverse_root);
DECLARE_JUDGE(fixed_reciprocal);
DECLARE_JUDGE(fixed_quotient);
DECLARE_JUDGE(fixed_power);
DECLARE_JUDGE(fixed_sum);
DECLARE_JUDGE(fixed_both);

#endif
