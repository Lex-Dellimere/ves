// Compares the wide values of a path with MPFR and writes the range of the error.
#include <math.h>
#include <stdio.h>
#include <string.h>

#include "measure_path.h"

typedef struct {
    mpfr_t input;
    mpfr_t right;
    mpfr_t size;
    mpfr_t error;
} Numbers;

typedef struct {
    double least;
    double most;
    // The largest error as a part of the result, and the input that has it.
    double largest;
    uint32_t worst;
} Extent;

static uint64_t draw(uint64_t *state) {
    uint64_t mixed = *state += 0x9E3779B97F4A7C15u;
    mixed = (mixed ^ (mixed >> 30)) * 0xBF58476D1CE4E5B9u;
    mixed = (mixed ^ (mixed >> 27)) * 0x94D049BB133111EBu;

    return mixed ^ (mixed >> 31);
}

static uint32_t draw_input(const Path *path, uint64_t *state) {
    uint32_t raw = path->low + draw(state) % ((uint64_t)path->last - path->low + 1);

    if (path->is_signed) {
        raw |= (uint32_t)(draw(state) >> 63) << 31;
    }

    return raw;
}

static void set_wide_size(mpfr_t size, wide_signed value) {
    mpfr_set_si(size, (long)(value >> 32), MPFR_RNDN);
    mpfr_mul_2ui(size, size, 32, MPFR_RNDN);
    mpfr_add_ui(size, size, (unsigned long)(value & 0xFFFFFFFF), MPFR_RNDN);
}

static void measure_input(const Path *path, uint32_t raw, Numbers *numbers, Extent *extent) {
    float input;
    memcpy(&input, &raw, 4);
    mpfr_set_flt(numbers->input, input, MPFR_RNDN);
    path->exact(numbers->right, numbers->input, MPFR_RNDN);
    mpfr_abs(numbers->right, numbers->right, MPFR_RNDN);

    Value value = path->wide_value(raw);
    set_wide_size(numbers->size, value.size);
    mpfr_mul_2si(numbers->error, numbers->right, value.place, MPFR_RNDN);
    mpfr_sub(numbers->error, numbers->size, numbers->error, MPFR_RNDN);
    double units = mpfr_get_d(numbers->error, MPFR_RNDN);

    if (units < extent->least) {
        extent->least = units;
    }

    if (units > extent->most) {
        extent->most = units;
    }

    mpfr_div(numbers->error, numbers->error, numbers->size, MPFR_RNDN);
    double part = fabs(mpfr_get_d(numbers->error, MPFR_RNDN));

    if (part > extent->largest) {
        extent->largest = part;
        extent->worst = raw;
    }
}

void measure_path(const Path *path, long count, uint64_t *state) {
    Numbers numbers;
    mpfr_inits2(
        260,
        numbers.input,
        numbers.right,
        numbers.size,
        numbers.error,
        (mpfr_ptr)0
    );
    Extent extent = { 1e300, -1e300, 0, 0 };

    for (long i = 0; i < count; i++) {
        measure_input(path, draw_input(path, state), &numbers, &extent);
    }

    printf(
        "%-26s from %+.2f to %+.2f units, at most 2^%.2f of the result, at %08x\n",
        path->name,
        extent.least,
        extent.most,
        log2(extent.largest),
        extent.worst
    );
    mpfr_clears(numbers.input, numbers.right, numbers.size, numbers.error, (mpfr_ptr)0);
}
