// A quick check that is exact in whole numbers.
#ifndef QUICK_EXACT_H
#define QUICK_EXACT_H

#include "quick/quick.h"

// is_right takes the input word, the same word as a signed number and the result.
#define DEFINE_EXACT_QUICK(name, is_right)                  \
    void quick_##name(                                      \
        uint64_t start,                                     \
        int count,                                          \
        const int64_t *restrict got,                        \
        uint8_t *restrict open                              \
    ) {                                                     \
        for (int i = 0; i < count; i++) {                   \
            uint32_t word = (uint32_t)(start + i);          \
            int64_t number = (int32_t)word;                 \
            open[i] = !is_right(word, number, got[i]);      \
        }                                                   \
    }

#endif
