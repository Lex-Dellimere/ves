/* Judges the counts that programs/range.ves prints with chi squared. MPFR gives the p values. */
#include <mpfr.h>
#include <stdio.h>
#include <string.h>

static double upper(double a, double x) {
    mpfr_t top, whole, shape, at;
    mpfr_inits2(128, top, whole, shape, at, NULL);
    mpfr_set_d(shape, a, MPFR_RNDN);
    mpfr_set_d(at, x, MPFR_RNDN);
    mpfr_gamma_inc(top, shape, at, MPFR_RNDN);
    mpfr_gamma(whole, shape, MPFR_RNDN);
    mpfr_div(top, top, whole, MPFR_RNDN);
    double p = mpfr_get_d(top, MPFR_RNDN);
    mpfr_clears(top, whole, shape, at, NULL);
    return p;
}

int main(void) {
    char name[32];
    int cells;
    int failed = 0;
    int judged = 0;
    while (scanf("%31s %d", name, &cells) == 2) {
        double draws = 1200000;
        double counts[200];
        double total = 0;
        int have = 0;
        int next;
        while (have < 200 && scanf("%d", &next) == 1) {
            counts[have++] = next;
            total += next;
        }

        double sum = 0;
        double degrees;
        if (!strcmp(name, "chance")) {
            double middle = draws * 0.3;
            sum = (counts[0] - middle) * (counts[0] - middle) / (middle * 0.7);
            degrees = 1;
        } else {
            if (have != cells || total != draws) {
                printf("%s has %d cells and %.0f draws  FAILED\n", name, have, total);
                failed++;
                continue;
            }

            for (int i = 0; i < have; i++) {
                sum += (counts[i] - total / have) * (counts[i] - total / have) / (total / have);
            }

            degrees = have - 1;
        }

        double p = upper(degrees / 2, sum / 2);
        int good = p > 1e-7 && p < 1 - 1e-9;
        failed += !good;
        judged++;
        printf("%-8s p = %.4g%s\n", name, p, good ? "" : "  FAILED");
    }

    return failed > 0 || judged != 7;
}
