// The table of the f32 functions of two arguments.
#include <math.h>
#include <string.h>

#include "functions.h"

static long double fast_length(long double first, long double second) {
    return sqrtl(first * first + second * second);
}

static const PairFunction functions[] = {
    { "length", fast_length, mpfr_hypot },
    { "angle_of_pair", atan2l, mpfr_atan2 },
};

const PairFunction *find_pair_function(const char *name) {
    const PairFunction *found = NULL;

    for (size_t i = 0; i < sizeof functions / sizeof *functions; i++) {
        if (!strcmp(functions[i].name, name)) {
            found = &functions[i];
        }
    }

    return found;
}

int is_length_function(const PairFunction *function) {
    return function == &functions[0];
}
