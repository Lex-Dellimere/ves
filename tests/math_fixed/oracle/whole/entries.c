// The table of the whole number functions.
#include "whole/judges.h"

#define EVERY_WIDTH(width, at)                                                                    \
    { at, "ones_" #width, 1, width % 64, width, judge_ones_##width },                             \
    { at + 1, "leading_zeros_" #width, 1, width % 64, width, judge_leading_##width },             \
    { at + 2, "trailing_zeros_" #width, 1, width % 64, width, judge_trailing_##width },           \
    { at + 3, "reversed_" #width, 1, width % 64, width, judge_reversed_##width },                 \
    { at + 4, "rotated_left_" #width, 2, 0, width, judge_rotated_left_##width },                  \
    { at + 5, "rotated_right_" #width, 2, 0, width, judge_rotated_right_##width },                \
    { at + 30, "square_root_" #width, 1, width % 64, width, judge_root_##width },                 \
    { at + 31, "nearest_square_root_" #width, 1, width % 64, width, judge_nearest_root_##width }, \
    { at + 32, "cube_root_" #width, 1, width % 64, width, judge_cube_root_##width }

const Entry whole_entries[] = {
    EVERY_WIDTH(8, 1),
    EVERY_WIDTH(16, 7),
    EVERY_WIDTH(32, 13),
    EVERY_WIDTH(64, 19),
    { 60, "divide_down_signed_32", 2, 0, -32, judge_down_signed_32 },
    { 61, "divide_up_32", 2, 0, 32, judge_up_32 },
    { 62, "divide_nearest_32", 2, 0, 32, judge_near_32 },
    { 63, "divide_up_signed_32", 2, 0, -32, judge_up_signed_32 },
    { 64, "divide_nearest_signed_32", 2, 0, -32, judge_near_signed_32 },
    { 65, "divide_down_signed_64", 2, 0, -64, judge_down_signed_64 },
    { 66, "divide_up_64", 2, 0, 64, judge_up_64 },
    { 67, "divide_nearest_64", 2, 0, 64, judge_near_64 },
    { 68, "divide_up_signed_64", 2, 0, -64, judge_up_signed_64 },
    { 69, "divide_nearest_signed_64", 2, 0, -64, judge_near_signed_64 },
    { 70, "multiply_divide_32", 3, 0, 32, judge_product_divided_32 },
    { 71, "multiply_divide_64", 3, 0, 64, judge_product_divided_64 },
    { 72, "multiply_divide_nearest_32", 3, 0, 32, judge_product_divided_near_32 },
    { 73, "multiply_divide_nearest_64", 3, 0, 64, judge_product_divided_near_64 },
    { 74, "greatest_common_divisor_32", 2, 0, 32, judge_common_32 },
    { 75, "greatest_common_divisor_64", 2, 0, 64, judge_common_64 },
    { 76, "power_32", 2, 0, 32, judge_power_32 },
    { 77, "power_64", 2, 0, 64, judge_power_64 },
    { 78, "power_fits_32", 2, 0, 32, judge_fits_32 },
    { 79, "power_fits_64", 2, 0, 64, judge_fits_64 },
    { 80, "divide_by_32", 2, 0, 32, judge_down_32 },
    { 81, "divide_by_64", 2, 0, 64, judge_down_64 },
    { 82, "rest_by_32", 2, 0, 32, judge_rest_32 },
    { 83, "rest_by_64", 2, 0, 64, judge_rest_64 },
    { 84, "inverse_32", 1, 32, 32, judge_inverse_32 },
    { 85, "inverse_64", 1, 0, 64, judge_inverse_64 },
    { 0, 0, 0, 0, 0, 0 },
};
