// The width of whole numbers: the low bits, what fits, and a judge for each width.
#ifndef WHOLE_WIDTH_H
#define WHOLE_WIDTH_H

#include "shared/judge.h"

static inline uint64_t low_bits(uint64_t value, int width) {
    return value & (~0ull >> (64 - width));
}

// Takes the result scratch. A width below 0 is signed. Writes right only when the number fits.
Verdict take_within(Worker *worker, int width, uint64_t *right);

#define DEFINE_WIDTH_JUDGE(name, width)                                                     \
    Verdict judge_##name##_##width(Worker *worker, const uint64_t *inputs, uint64_t *right) { \
        return judge_##name(worker, inputs, width, right);                                  \
    }

#define DEFINE_EVERY_WIDTH(name) \
    DEFINE_WIDTH_JUDGE(name, 8)  \
    DEFINE_WIDTH_JUDGE(name, 16) \
    DEFINE_WIDTH_JUDGE(name, 32) \
    DEFINE_WIDTH_JUDGE(name, 64)

#endif
