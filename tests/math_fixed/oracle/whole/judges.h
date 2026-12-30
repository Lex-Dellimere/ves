// The judges of the whole number functions.
#ifndef WHOLE_JUDGES_H
#define WHOLE_JUDGES_H

#include "shared/judge.h"

#define DECLARE_JUDGE(name) \
    Verdict judge_##name(Worker *worker, const uint64_t *inputs, uint64_t *right)

#define DECLARE_WIDTH(width)              \
    DECLARE_JUDGE(ones_##width);          \
    DECLARE_JUDGE(leading_##width);       \
    DECLARE_JUDGE(trailing_##width);      \
    DECLARE_JUDGE(reversed_##width);      \
    DECLARE_JUDGE(rotated_left_##width);  \
    DECLARE_JUDGE(rotated_right_##width); \
    DECLARE_JUDGE(root_##width);          \
    DECLARE_JUDGE(nearest_root_##width);  \
    DECLARE_JUDGE(cube_root_##width)

DECLARE_WIDTH(8);
DECLARE_WIDTH(16);
DECLARE_WIDTH(32);
DECLARE_WIDTH(64);

DECLARE_JUDGE(down_32);
DECLARE_JUDGE(up_32);
DECLARE_JUDGE(near_32);
DECLARE_JUDGE(down_64);
DECLARE_JUDGE(up_64);
DECLARE_JUDGE(near_64);
DECLARE_JUDGE(down_signed_32);
DECLARE_JUDGE(up_signed_32);
DECLARE_JUDGE(near_signed_32);
DECLARE_JUDGE(down_signed_64);
DECLARE_JUDGE(up_signed_64);
DECLARE_JUDGE(near_signed_64);
DECLARE_JUDGE(product_divided_32);
DECLARE_JUDGE(product_divided_64);
DECLARE_JUDGE(product_divided_near_32);
DECLARE_JUDGE(product_divided_near_64);
DECLARE_JUDGE(common_32);
DECLARE_JUDGE(common_64);
DECLARE_JUDGE(power_32);
DECLARE_JUDGE(power_64);
DECLARE_JUDGE(fits_32);
DECLARE_JUDGE(fits_64);
DECLARE_JUDGE(rest_32);
DECLARE_JUDGE(rest_64);
DECLARE_JUDGE(inverse_32);
DECLARE_JUDGE(inverse_64);

#endif
