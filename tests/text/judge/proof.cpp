// proof.cpp: proves that the rounded products of FloatText decide every f32 and every f64
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <gmpxx.h>
typedef mpz_class Z;

static Z five(int n) {
    Z r;
    mpz_ui_pow_ui(r.get_mpz_t(), 5, n);
    return r;
}

static long size(const Z &x) {
    return mpz_sizeinbase(x.get_mpz_t(), 2);
}

static Z mod(const Z &a, const Z &m) {
    Z r;
    mpz_fdiv_r(r.get_mpz_t(), a.get_mpz_t(), m.get_mpz_t());
    return r;
}

static Z up(const Z &a, const Z &m) {
    Z r;
    mpz_cdiv_q(r.get_mpz_t(), a.get_mpz_t(), m.get_mpz_t());
    return r;
}

// the least x >= 0 with l <= a x mod m <= r, or -1
static Z first(Z a, const Z &m, const Z &l, const Z &r) {
    if (l > r)
        return -1;
    if (l == 0)
        return 0;
    a = mod(a, m);
    if (a == 0)
        return -1;
    Z c = up(l, a);
    if (a * c <= r)
        return c;
    Z y = first(m, a, mod(-r, a), mod(-l, a));
    if (y < 0)
        return -1;
    return up(l + m * y, a);
}

// for n up to `most`, is n * 2^q * 10^-k ever within `below` under or `above` over a whole number
// without being one?
static int close_calls(const char *name, int low, int high, int size_bits, long sticky,
                       long error) {
    int bad = 0;
    for (int q = low; q <= high; q++)
        for (int odd = 0; odd < 2; odd++) {
            int k = (int)(((long)q * 1262611 - (odd ? 524031 : 0)) >> 22);
            long h = q + (((long)-k * 1741647) >> 19) + 1;
            if (h < 1 || h > 4) {
                bad++;
                printf("%s q %d: shift %ld\n", name, q, h);
            }
            Z a = 1, b = 1;
            int two = q - k;
            if (two >= 0)
                a <<= two;
            else
                b <<= -two;
            if (k >= 0)
                b *= five(k);
            else
                a *= five(-k);
            Z most = (Z(1) << (size_bits + 2)) + 2, near = b >> sticky, under = b >> error;
            Z x = first(a, b, 1, near - (Z(near << sticky) == b ? 1 : 0));
            if (x > 0 && x <= most) {
                bad++;
                gmp_printf("%s q %d k %d: over a whole number at %Zd\n", name, q, k, x.get_mpz_t());
            }
            x = first(a, b, b - under - 1, b - 1);
            if (under > 0 && x > 0 && x <= most) {
                bad++;
                gmp_printf("%s q %d k %d: under one at %Zd\n", name, q, k, x.get_mpz_t());
            }
        }
    printf("%s: %d exponents, %d close calls\n", name, high - low + 1, bad);
    return bad;
}

int main() {
    int bad = close_calls("f32 with 64 bits", -149, 104, 24, 34, 34) +
              close_calls("f64 with 128 bits", -1074, 971, 53, 69, 69);
    return bad != 0;
}
