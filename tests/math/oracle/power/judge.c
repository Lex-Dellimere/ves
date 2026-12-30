// The judgement of powers by mpfr_pow.
#include <math.h>
#include <mpfr.h>

#include "judge.h"
#include "program.h"
#include "report.h"
#include "settings.h"
#include "subnormal.h"

PowerTally tally;

typedef struct {
    mpfr_t base;
    mpfr_t exponent;
    mpfr_t result;
} Workspace;

static void open_workspace(Workspace *workspace) {
    const Format *format = settings.format;
    mpfr_set_emin(format->least_exponent - format->precision + 2);
    mpfr_set_emax(format->end_exponent);
    mpfr_inits2(53, workspace->base, workspace->exponent, NULL);
    mpfr_init2(workspace->result, format->precision);
}

static void close_workspace(Workspace *workspace) {
    mpfr_clears(workspace->base, workspace->exponent, workspace->result, NULL);
    mpfr_free_cache();
}

// A result past the largest number is that number. The base -0.0 follows IEEE 754.
static uint64_t find_right(Workspace *workspace, Pair pair) {
    mpfr_set_d(workspace->base, read_base(pair), MPFR_RNDN);
    mpfr_set_d(workspace->exponent, read_exponent(pair), MPFR_RNDN);

    if (!settings.is_whole) {
        mpfr_abs(workspace->base, workspace->base, MPFR_RNDN);
    }

    int direction = mpfr_pow(
        workspace->result,
        workspace->base,
        workspace->exponent,
        MPFR_RNDN
    );
    round_to_subnormal(workspace->result, direction);

    return bits_of_number(settings.format, mpfr_get_d(workspace->result, MPFR_RNDN));
}

static void judge_result(Workspace *workspace, Pair pair, uint64_t got) {
    uint64_t right = find_right(workspace, pair);
    tally.judged++;

    if (right == got) {
        return;
    }

    uint64_t distance = count_places(settings.format, got, right);

    if (distance > tally.farthest) {
        tally.farthest = distance;
    }

    if (tally.wrong++ < (uint64_t)settings.shown) {
        print_wrong_power(pair, got, right);
    }
}

void judge_pairs(Pairs *pairs) {
    Workspace workspace;
    run_program(pairs);
    open_workspace(&workspace);

    for (uint64_t i = 0; i < pairs->count; i++) {
        judge_result(&workspace, pairs->given[i], pairs->got[i]);
    }

    close_workspace(&workspace);
    pairs->count = 0;
}
