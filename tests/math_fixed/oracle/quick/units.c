// Quick checks of the changes between degrees, radians, turns and shorter numbers.
#include "quick/exact.h"

// 2^15 / pi and pi / 2^15 to 100 bits after the point.
#define PER_RADIAN (((__int128)10430 << 64) + 0x60DB9391054A7F0Aull)
#define PER_STEP ((__int128)0xC90FDAA22168C235ull)

static inline int64_t floor_divide(int64_t top, int64_t bottom) {
    return top / bottom - (top % bottom < 0);
}

static inline int64_t divide_nearest_even(int64_t top, int64_t bottom) {
    int64_t quotient = floor_divide(top, bottom);
    int64_t rest = 2 * (top - quotient * bottom);

    return quotient + (rest > bottom || (rest == bottom && (quotient & 1)));
}

// A result closer than 2^-30 to an edge stays open.
static inline int is_near_edge(__int128 value, int bits) {
    __int128 half = (__int128)1 << (bits - 1);
    __int128 part = (value + half) & (((__int128)1 << bits) - 1);
    __int128 far = (__int128)1 << (bits - 30);

    return part < far || part > ((__int128)1 << bits) - far;
}

static inline int64_t round_shifted(__int128 value, int bits) {
    return (int64_t)((value + ((__int128)1 << (bits - 1))) >> bits);
}

static inline int is_from_degrees_32(uint32_t word, int64_t number, int64_t got) {
    (void)word;

    return got == (floor_divide(number * 16384 + 45, 90) & 0xFFFFFFFF);
}

static inline int is_from_degrees_16(uint32_t word, int64_t number, int64_t got) {
    (void)word;

    return got == (divide_nearest_even(number, 360) & 0xFFFF);
}

static inline int is_to_degrees_32(uint32_t word, int64_t number, int64_t got) {
    (void)word;

    return got == divide_nearest_even(number * 45, 8192);
}

static inline int is_shorter_32(uint32_t word, int64_t number, int64_t got) {
    (void)number;

    return got == (divide_nearest_even((int64_t)word, 65536) & 0xFFFF);
}

static inline int is_from_radians_32(uint32_t word, int64_t number, int64_t got) {
    (void)word;
    __int128 value = number * PER_RADIAN;

    return !is_near_edge(value, 64) && got == (round_shifted(value, 64) & 0xFFFFFFFF);
}

static inline int is_from_radians_16(uint32_t word, int64_t number, int64_t got) {
    (void)word;
    __int128 value = number * PER_RADIAN;

    return !is_near_edge(value, 80) && got == (round_shifted(value, 80) & 0xFFFF);
}

static inline int is_to_radians_32(uint32_t word, int64_t number, int64_t got) {
    (void)word;
    __int128 value = number * PER_STEP;

    return !is_near_edge(value, 77) && got == round_shifted(value, 77);
}

DEFINE_EXACT_QUICK(from_degrees_32, is_from_degrees_32)
DEFINE_EXACT_QUICK(from_degrees_16, is_from_degrees_16)
DEFINE_EXACT_QUICK(to_degrees_32, is_to_degrees_32)
DEFINE_EXACT_QUICK(shorter_32, is_shorter_32)
DEFINE_EXACT_QUICK(from_radians_32, is_from_radians_32)
DEFINE_EXACT_QUICK(from_radians_16, is_from_radians_16)
DEFINE_EXACT_QUICK(to_radians_32, is_to_radians_32)
