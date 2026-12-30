// The judgement of pairs: long double settles the clear cases and MPFR the close ones.
#include <math.h>
#include <stdlib.h>
#include <string.h>

#include "cases.h"
#include "child.h"
#include "farthest.h"
#include "float_words.h"
#include "judge.h"
#include "report.h"
#include "settings.h"
#include "subnormal.h"

static const long double share = 0x1p-55L;

PairTally tally;

void open_workspace(Workspace *workspace) {
    mpfr_set_emin(-148);
    mpfr_set_emax(128);
    mpfr_inits2(24, workspace->one, workspace->two, workspace->out, NULL);
}

static uint32_t round_exactly(Workspace *workspace, uint32_t first, uint32_t second) {
    mpfr_set_flt(workspace->one, float_from_bits(first), MPFR_RNDN);
    mpfr_set_flt(workspace->two, float_from_bits(second), MPFR_RNDN);

    int direction = settings.chosen->exact(
        workspace->out,
        workspace->one,
        workspace->two,
        MPFR_RNDN
    );
    round_to_subnormal(workspace->out, direction);

    return bits_of_float(mpfr_get_flt(workspace->out, MPFR_RNDN));
}

// Returns whether the margin of the fast result leaves two floats open.
static int round_fast(uint32_t first, uint32_t second, uint32_t *right) {
    long double fast = settings.chosen->fast(float_from_bits(first), float_from_bits(second));
    long double margin = fabsl(fast) * share + 0x1p-190L;
    float under = (float)(fast - margin);
    float over = (float)(fast + margin);
    *right = bits_of_float(under);

    return bits_of_float(under) != bits_of_float(over);
}

static void count_wrong(uint32_t first, uint32_t second, uint32_t got, uint32_t right) {
    int64_t distance = llabs(place_of_float_bits(got) - place_of_float_bits(right));
    raise_farthest(&tally.farthest, distance);

    if (tally.wrong++ < (uint64_t)settings.shown) {
        print_wrong_pair(first, second, got, right);
    }
}

void judge_pair(Workspace *workspace, uint64_t pair, uint32_t got, int must_be_exact) {
    uint32_t first = (uint32_t)pair;
    uint32_t second = (uint32_t)(pair >> 32);
    uint32_t right = 0;
    int close = 1;

    if (!isfinite(float_from_bits(first)) || !isfinite(float_from_bits(second))) {
        tally.beside++;

        return;
    }

    if (!settings.pure && !must_be_exact) {
        close = round_fast(first, second, &right);
    }

    if (close) {
        right = round_exactly(workspace, first, second);
        tally.by_mpfr++;
    }

    if (settings.is_length && right == 0x7f800000) {
        tally.beside++;

        return;
    }

    tally.tested++;

    if (right == got) {
        return;
    }

    count_wrong(first, second, got, right);
}

static void thin_list(void) {
    size_t kept = 0;

    for (size_t i = 0; i < listed.count; i += (size_t)runs.thin) {
        listed.pairs[kept++] = listed.pairs[i];
    }

    listed.count = kept;
}

// The last block is filled up with what stood in it before, and at first with zeros.
static void judge_blocks(Workspace *workspace, const Child *child, uint64_t *pairs, uint32_t *got) {
    for (size_t start = 0; start < listed.count; start += BLOCK_SIZE) {
        size_t some = listed.count - start < BLOCK_SIZE ? listed.count - start : BLOCK_SIZE;
        memcpy(pairs, listed.pairs + start, some * 8);
        ask_child(child, pairs, got);

        for (size_t i = 0; i < some; i++) {
            judge_pair(workspace, pairs[i], got[i], 1);
        }
    }
}

void judge_listed(const char *label) {
    Workspace workspace;
    open_workspace(&workspace);
    thin_list();

    Child child = start_child();
    uint64_t *pairs = calloc(BLOCK_SIZE, 8);
    uint32_t *got = malloc(BLOCK_SIZE * 4);
    uint64_t tested = tally.tested;
    uint64_t wrong = tally.wrong;

    judge_blocks(&workspace, &child, pairs, got);
    stop_child(&child);
    print_listed_summary(label, tally.tested - tested, tally.wrong - wrong);

    listed.count = 0;
    free(pairs);
    free(got);
}
