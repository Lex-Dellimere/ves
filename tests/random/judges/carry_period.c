/* Decides with GMP the facts that Random::Carry rests on: its period, jump and stream count. */
#include <gmp.h>
#include <stdio.h>

int main(void) {
    mpz_t m, half, a, power, exponent, jump;
    mpz_inits(m, half, a, power, exponent, jump, NULL);
    mpz_set_str(m, "fff145f7ffffffff", 16);
    mpz_set_str(a, "fff145f8", 16);
    mpz_sub_ui(half, m, 1);
    mpz_fdiv_q_2exp(half, half, 1);
    mpz_powm(power, a, half, m);
    int prime = mpz_probab_prime_p(m, 64) && mpz_probab_prime_p(half, 64);
    int period = mpz_cmp_ui(power, 1) == 0 && mpz_cmp_ui(a, 1) != 0;
    mpz_ui_pow_ui(exponent, 2, 48);
    mpz_powm(jump, a, exponent, m);
    mpz_fdiv_q_2exp(power, half, 48);
    gmp_printf(
        "modulus and its half prime: %d, period (m - 1) / 2 = %Zx: %d\n", prime, half, period
    );
    gmp_printf("jump of 2^48 draws: %Zx, whole streams of 2^48 draws: %Zd\n", jump, power);
    return !(prime && period);
}
