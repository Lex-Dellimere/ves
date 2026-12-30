// The judgement of one f32 result: long double settles the clear cases and MPFR the close ones.
#include <math.h>
#include <stdlib.h>

#include "farthest.h"
#include "float_words.h"
#include "judge.h"
#include "report.h"
#include "settings.h"
#include "subnormal.h"

Tally32 tally;

static float round_exactly(mpfr_t input, mpfr_t exact, float number) {
    mpfr_set_flt(input, number, MPFR_RNDN);
    int direction = judging.chosen->exact(exact, input, MPFR_RNDN);
    round_to_subnormal(exact, direction);

    return mpfr_get_flt(exact, MPFR_RNDN);
}

// Returns whether the margin of the fast result leaves two floats open.
static int round_fast(float number, float *right) {
    long double fast = judging.chosen->fast(number);
    long double margin = fabsl(fast) * judging.share;
    float under = (float)(fast - margin);
    float over = (float)(fast + margin);
    *right = under;

    return bits_of_float(under) != bits_of_float(over);
}

static void count_wrong(uint32_t raw, float number, uint32_t got, float right) {
    int64_t distance = llabs(
        place_of_float_bits(got) - place_of_float_bits(bits_of_float(right))
    );
    raise_farthest(&tally.farthest, distance);

    if (tally.wrong++ < (uint64_t)judging.shown) {
        print_wrong32(raw, number, got, right);
    }
}

void judge_input(uint32_t raw, uint32_t got, mpfr_t input, mpfr_t exact) {
    float number = float_from_bits(raw);

    if (!isfinite(number) || number < judging.chosen->low || number > judging.chosen->high) {
        return;
    }

    float right;
    int close = 1;

    if (!judging.pure) {
        close = round_fast(number, &right);
    }

    if (close) {
        right = round_exactly(input, exact, number);
        tally.by_mpfr++;

        if (judging.hard && right != 0 && bits_of_float(right) != bits_of_float(number)) {
            write_hard_case(raw, right);
        }
    }

    if (judging.search || bits_of_float(right) == got) {
        return;
    }

    if (!close) {
        right = round_exactly(input, exact, number);
        tally.by_mpfr++;

        if (bits_of_float(right) == got) {
            return;
        }
    }

    count_wrong(raw, number, got, right);
}
