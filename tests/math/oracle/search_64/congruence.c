// The search for the first multiple that lands in a window, by the steps of Euclid.
#include "congruence.h"

wide least_solution(wide factor, wide modulus, wide low, wide high, int depth) {
    if (low == 0) {
        return 0;
    }

    if (factor == 0 || depth > 80) {
        return (wide)1 << 100;
    }

    if (2 * factor > modulus) {
        return least_solution(
            modulus - factor,
            modulus,
            modulus - high,
            modulus - low,
            depth + 1
        );
    }

    wide direct = (low + factor - 1) / factor;

    if (direct * factor <= high) {
        return direct;
    }

    wide turns = least_solution(
        modulus % factor,
        factor,
        (factor - high % factor) % factor,
        (factor - low % factor) % factor,
        depth + 1
    );

    if (turns > STEP) {
        return (wide)1 << 100;
    }

    return (low + modulus * turns + factor - 1) / factor;
}
