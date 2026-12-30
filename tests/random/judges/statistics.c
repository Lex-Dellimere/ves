/* Judges a stream of 32 bit words from standard input. Prints one p value per test and exits with 1
   when any lies within LIMIT of 0 or 1. The first argument is the most bytes to read. */
#include <math.h>
#include <mpfr.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define LIMIT 1e-9
#define BLOCK 262144

typedef uint32_t u32;
typedef uint64_t u64;

static u32 words[BLOCK];
static int failures;
static int tests;

/* The upper incomplete gamma function over the whole one, from MPFR, which takes minutes far out in
   the tail. There (x / a)^a e^(a - x) is above the result, and below 1e-40 it stands for 0. */
static double upper_gamma(double a, double x) {
    if (x > a && a * log(x / a) + a - x < -92) {
        return 0;
    }

    mpfr_t top, whole, shape, at;
    mpfr_inits2(96, top, whole, shape, at, NULL);
    mpfr_set_d(shape, a, MPFR_RNDN);
    mpfr_set_d(at, x, MPFR_RNDN);
    mpfr_gamma_inc(top, shape, at, MPFR_RNDN);
    mpfr_gamma(whole, shape, MPFR_RNDN);
    mpfr_div(top, top, whole, MPFR_RNDN);
    double p = mpfr_get_d(top, MPFR_RNDN);
    mpfr_clears(top, whole, shape, at, NULL);
    return p;
}

static void judge(const char *name, double p) {
    tests++;
    const char *verdict = "";
    if (!(p > LIMIT && p < 1 - LIMIT)) {
        verdict = "  FAILED";
        failures++;
    } else if (p < 1e-4 || p > 1 - 1e-4) {
        verdict = "  unusual";
    }

    printf("  %-34s p = %.6g%s\n", name, p, verdict);
}

/* Cells with an expected count below 10 are joined to their neighbour. */
static void chi_squared(const char *name, const u64 *counts, const double *chance, int cells) {
    double total = 0;
    for (int i = 0; i < cells; i++) {
        total += counts[i];
    }

    if (total == 0) {
        return;
    }

    double sum = 0;
    double held = 0;
    double wanted = 0;
    int degrees = -1;
    for (int i = 0; i < cells; i++) {
        held += counts[i];
        wanted += total * (chance ? chance[i] : 1.0 / cells);
        if (wanted >= 10 || i == cells - 1) {
            if (wanted > 0) {
                sum += (held - wanted) * (held - wanted) / wanted;
                degrees++;
            }

            held = 0;
            wanted = 0;
        }
    }

    if (degrees > 0) {
        judge(name, upper_gamma(degrees / 2.0, sum / 2));
    }
}

static u64 bytes[256];
static u64 halves[65536];
static u64 low_bits[65536];
static u64 pairs_high[65536];
static u64 pairs_low[65536];
static u64 triples_high[32768];
static u64 triples_low[32768];
static u64 gaps_high[256];
static u64 gaps_low[256];
static u64 weights[6561];
static u64 spacings[32];
static u64 ranks_small[4];
static u64 ranks_wide[4];
static u64 ranks_low[4];
static double class_chance[3];
static unsigned char class_of[33];

static void count_cells(void) {
    for (int i = 0; i < BLOCK; i++) {
        u32 w = words[i];
        bytes[w & 255]++;
        bytes[(w >> 8) & 255]++;
        bytes[(w >> 16) & 255]++;
        bytes[w >> 24]++;
        halves[w & 65535]++;
        halves[w >> 16]++;
    }

    for (int i = 0; i + 1 < BLOCK; i += 2) {
        pairs_high[(words[i] >> 24) << 8 | words[i + 1] >> 24]++;
        pairs_low[(words[i] & 255) << 8 | (words[i + 1] & 255)]++;
    }

    for (int i = 0; i + 2 < BLOCK; i += 3) {
        triples_high[(words[i] >> 27) << 10 | (words[i + 1] >> 27) << 5 | words[i + 2] >> 27]++;
        triples_low[(words[i] & 31) << 10 | (words[i + 1] & 31) << 5 | (words[i + 2] & 31)]++;
    }

    for (int i = 0; i + 15 < BLOCK; i += 16) {
        u32 joined = 0;
        for (int j = 0; j < 16; j++) {
            joined = joined << 1 | (words[i + j] & 1);
        }

        low_bits[joined]++;
    }

    for (int i = 0; i + 7 < BLOCK; i += 8) {
        int cell = 0;
        for (int j = 0; j < 8; j++) {
            cell = cell * 3 + class_of[__builtin_popcount(words[i + j])];
        }

        weights[cell]++;
    }
}

static void count_gaps(void) {
    static int since_high;
    static int since_low;
    for (int i = 0; i < BLOCK; i++) {
        if (words[i] >> 28) {
            since_high++;
        } else {
            gaps_high[since_high > 255 ? 255 : since_high]++;
            since_high = 0;
        }

        if (words[i] & 15) {
            since_low++;
        } else {
            gaps_low[since_low > 255 ? 255 : since_low]++;
            since_low = 0;
        }
    }
}

static int compare(const void *one, const void *two) {
    u32 a = *(const u32 *)one;
    u32 b = *(const u32 *)two;
    return (a > b) - (a < b);
}

/* 4,096 birthdays in a year of 2^32 days give 4 equal spacings on average. */
static void birthdays(const u32 *from) {
    u32 days[4096];
    u32 gaps[4096];
    memcpy(days, from, sizeof days);
    qsort(days, 4096, 4, compare);
    gaps[0] = days[0] - days[4095];
    for (int i = 1; i < 4096; i++) {
        gaps[i] = days[i] - days[i - 1];
    }

    qsort(gaps, 4096, 4, compare);
    int equal = 0;
    for (int i = 1; i < 4096; i++) {
        equal += gaps[i] == gaps[i - 1];
    }

    spacings[equal > 31 ? 31 : equal]++;
}

static int rank_of(u64 *rows, int size, int stride) {
    int rank = 0;
    for (int column = 0; column < size; column++) {
        int word = column / 64;
        u64 bit = 1ull << (column % 64);
        int pivot = rank;
        while (pivot < size && !(rows[pivot * stride + word] & bit)) {
            pivot++;
        }

        if (pivot == size) {
            continue;
        }

        for (int i = 0; i < stride; i++) {
            u64 held = rows[pivot * stride + i];
            rows[pivot * stride + i] = rows[rank * stride + i];
            rows[rank * stride + i] = held;
        }

        for (int row = rank + 1; row < size; row++) {
            if (rows[row * stride + word] & bit) {
                for (int i = word; i < stride; i++) {
                    rows[row * stride + i] ^= rows[rank * stride + i];
                }
            }
        }

        rank++;
    }

    return rank;
}

static void rank_test(u64 *counts, u64 *rows, int size, int stride) {
    int lost = size - rank_of(rows, size, stride);
    counts[lost > 3 ? 3 : lost]++;
}

static void ranks(u64 block) {
    static u64 rows[1024 * 16];
    for (int start = 0; start < 32 * 256; start += 32) {
        for (int i = 0; i < 32; i++) {
            rows[i] = words[start + i];
        }

        rank_test(ranks_small, rows, 32, 1);
    }

    if (block % 8 == 0) {
        memcpy(rows, words, 512 * 64);
        rank_test(ranks_wide, rows, 512, 8);
    }

    if (block % 64 == 0) {
        memset(rows, 0, sizeof rows);
        for (int i = 0; i < 512 * 512; i++) {
            rows[(i / 512) * 8 + (i % 512) / 64] |= (u64)(words[i] & 1) << (i % 64);
        }

        rank_test(ranks_low, rows, 512, 8);
    }
}

static void report(u64 read) {
    double chance[256];
    printf("after %.0f bytes (2^%.2f)\n", (double)read, log2((double)read));
    chi_squared("chi squared, bytes", bytes, 0, 256);
    chi_squared("chi squared, 16 bits", halves, 0, 65536);
    chi_squared("lowest bit of 16 words", low_bits, 0, 65536);
    chi_squared("serial pairs, high bits", pairs_high, 0, 65536);
    chi_squared("serial pairs, low bits", pairs_low, 0, 65536);
    chi_squared("serial triples, high bits", triples_high, 0, 32768);
    chi_squared("serial triples, low bits", triples_low, 0, 32768);
    double left = 1;
    for (int i = 0; i < 255; i++) {
        chance[i] = left / 16;
        left -= chance[i];
    }

    chance[255] = left;
    chi_squared("gap, high bits", gaps_high, chance, 256);
    chi_squared("gap, low bits", gaps_low, chance, 256);
    static double weight_chance[6561];
    for (int i = 0; i < 6561; i++) {
        double product = 1;
        for (int j = 0, rest = i; j < 8; j++, rest /= 3) {
            product *= class_chance[rest % 3];
        }

        weight_chance[i] = product;
    }

    chi_squared("Hamming weight of 8 words", weights, weight_chance, 6561);
    left = 1;
    for (int i = 0; i < 31; i++) {
        chance[i] = exp(-4 + i * log(4) - lgamma(i + 1));
        left -= chance[i];
    }

    chance[31] = left > 0 ? left : 0;
    chi_squared("birthday spacing", spacings, chance, 32);
    double full = 1;
    for (int i = 1; i <= 32; i++) {
        full *= 1 - pow(2, -i);
    }

    double rank_chance[4] = {full, full * 2 * (1 - pow(2, -32)) * (1 - pow(2, -32)), 0, 0};
    double top = pow(2, -4);
    for (int i = 0; i < 30; i++) {
        double part = 1 - pow(2, i - 32);
        top *= part * part / (1 - pow(2, i - 30));
    }

    rank_chance[2] = top;
    double one = 1;
    for (int i = 0; i < 31; i++) {
        double part = 1 - pow(2, i - 32);
        one *= part * part / (1 - pow(2, i - 31));
    }

    rank_chance[1] = one / 2;
    rank_chance[3] = 1 - rank_chance[0] - rank_chance[1] - rank_chance[2];
    chi_squared("binary rank, 32 by 32", ranks_small, rank_chance, 4);
    double wide_full = 0.2887880950866024;
    double wide_chance[4] = {wide_full, wide_full * 2, wide_full * 4 / 9, 0};
    wide_chance[3] = 1 - wide_chance[0] - wide_chance[1] - wide_chance[2];
    chi_squared("binary rank, 512 by 512", ranks_wide, wide_chance, 4);
    chi_squared("binary rank of lowest bits", ranks_low, wide_chance, 4);
    fflush(stdout);
}

int main(int count, char **given) {
    u64 most = count > 1 ? strtoull(given[1], 0, 10) : 1ull << 30;
    double below = 0;
    double middle = 0;
    for (int i = 0; i <= 32; i++) {
        double chance = exp(lgamma(33) - lgamma(i + 1) - lgamma(33 - i) - 32 * log(2));
        class_of[i] = i < 15 ? 0 : i < 18 ? 1 : 2;
        below += i < 15 ? chance : 0;
        middle += i >= 15 && i < 18 ? chance : 0;
    }

    class_chance[0] = below;
    class_chance[1] = middle;
    class_chance[2] = 1 - below - middle;
    u64 read = 0;
    u64 block = 0;
    u64 next_report = 1ull << 28;
    while (read < most && fread(words, 4, BLOCK, stdin) == BLOCK) {
        count_cells();
        count_gaps();
        if (block < 65536) {
            birthdays(words);
        }

        ranks(block);
        block++;
        read += sizeof words;
        if (read == next_report && read < most) {
            report(read);
            next_report *= 4;
            tests = 0;
            failures = 0;
        }
    }

    report(read);
    printf("%d tests, %d failed\n", tests, failures);
    return failures > 0;
}
