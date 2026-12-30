// The largest distance that any thread has seen.
#pragma once

#include <stdatomic.h>
#include <stdint.h>

static inline void raise_farthest(_Atomic int64_t *farthest, int64_t distance) {
    int64_t previous = *farthest;

    while (distance > previous && !atomic_compare_exchange_weak(farthest, &previous, distance)) {
    }
}
