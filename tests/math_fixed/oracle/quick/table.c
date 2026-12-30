// Finds the quick check of a function by its name.
#include "quick/quick.h"
#include <stddef.h>
#include <string.h>

typedef struct {
    const char *name;
    QuickFunction run;
} QuickEntry;

static const QuickEntry quick_entries[] = {
    { "sine_32", quick_sine_32 },
    { "cosine_32", quick_cosine_32 },
    { "sine_and_cosine_32", quick_both_32 },
    { "fixed_sine", quick_fixed_sine },
    { "fixed_cosine", quick_fixed_cosine },
    { "fixed_sine_and_cosine", quick_fixed_both },
    { "exponential_two_32", quick_power_32 },
    { "fixed_exponential_two", quick_fixed_power },
    { "fixed_exponential", quick_fixed_exponential },
    { "logarithm_two_32", quick_logarithm_two_32 },
    { "fixed_logarithm_two", quick_fixed_logarithm_two },
    { "fixed_logarithm", quick_fixed_logarithm },
    { "fraction_square_root_32", quick_root_32 },
    { "fixed_square_root", quick_fixed_root },
    { "fixed_inverse_square_root", quick_fixed_inverse_root },
    { "fixed_reciprocal", quick_fixed_reciprocal },
    { "fixed_tangent", quick_fixed_tangent },
    { "length_of_16", quick_length_16 },
    { "angle_of_16", quick_angle_16 },
    { "inverse_square_root_32", quick_inverse_root_32 },
    { "ones_32", quick_ones },
    { "leading_zeros_32", quick_leading },
    { "trailing_zeros_32", quick_trailing },
    { "square_root_32", quick_root },
    { "nearest_square_root_32", quick_nearest_root },
    { "cube_root_32", quick_cube_root },
    { "inverse_32", quick_inverse_32 },
    { "from_degrees_32", quick_from_degrees_32 },
    { "from_degrees_16", quick_from_degrees_16 },
    { "to_degrees_32", quick_to_degrees_32 },
    { "shorter_32", quick_shorter_32 },
    { "from_radians_32", quick_from_radians_32 },
    { "from_radians_16", quick_from_radians_16 },
    { "to_radians_32", quick_to_radians_32 },
};

QuickFunction find_quick(const char *name) {
    size_t count = sizeof quick_entries / sizeof *quick_entries;

    for (size_t i = 0; i < count; i++) {
        if (!strcmp(quick_entries[i].name, name)) {
            return quick_entries[i].run;
        }
    }

    return NULL;
}
