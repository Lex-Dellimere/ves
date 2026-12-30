/* Judges the draws of programs/shapes_stream.ves: 1,024 equal cells per shape, and 32 by 32 cells
   for the two halves of a normal pair. MPFR gives the p values. */
#include <math.h>
#include <mpfr.h>
#include <stdio.h>

static double upper(double a, double x) {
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

static double cells[10][1024];

static int cell(double part) {
    int at = (int)(part * 1024);
    return at < 0 ? 0 : at > 1023 ? 1023 : at;
}

int main(void) {
    static const char *names[] = {
        "normal first, Philox", "normal second, Philox", "normal first, Carry",
        "normal second, Carry", "exponential, Philox",   "exponential, Carry",
        "below one, Philox",    "part, Carry",           "normal pairs, Philox",
        "normal pairs, Carry",
    };
    double drawn[8];
    double total = 0;
    double greatest = 0;
    while (fread(drawn, 8, 8, stdin) == 8) {
        int at[4];
        for (int i = 0; i < 4; i++) {
            at[i] = cell(erfc(-drawn[i] / sqrt(2)) / 2);
            cells[i][at[i]]++;
            greatest = fmax(greatest, fabs(drawn[i]));
        }

        cells[4][cell(-expm1(-drawn[4]))]++;
        cells[5][cell(-expm1(-drawn[5]))]++;
        cells[6][cell(drawn[6])]++;
        cells[7][cell(drawn[7])]++;
        cells[8][at[0] / 32 * 32 + at[1] / 32]++;
        cells[9][at[2] / 32 * 32 + at[3] / 32]++;
        total++;
    }

    int failed = total < 10240;
    for (int i = 0; i < 10; i++) {
        double sum = 0;
        for (int j = 0; j < 1024; j++) {
            double gap = cells[i][j] - total / 1024;
            sum += gap * gap / (total / 1024);
        }

        double p = upper(1023 / 2.0, sum / 2);
        int good = p > 1e-8 && p < 1 - 1e-8;
        failed += !good;
        printf("%-24s p = %.4g%s\n", names[i], p, good ? "" : "  FAILED");
    }

    printf("%.0f draws of each, greatest normal %.3f\n", total, greatest);
    return failed > 0;
}
