/* Generators with known faults, to prove that statistics.c can fail one. */
#include <stdint.h>
#include <stdio.h>
#include <string.h>

int main(int count, char **given) {
    static uint32_t words[16384];
    uint32_t x = 12345;
    uint32_t s[4] = {123456789, 362436069, 521288629, 88675123};
    uint64_t place = 0;
    for (;;) {
        for (int i = 0; i < 16384; i++) {
            if (!strcmp(given[1], "lcg")) {
                words[i] = x = x * 69069 + 1;
            } else if (!strcmp(given[1], "randu")) {
                x = (x * 65539u) & 0x7FFFFFFF;
                words[i] = x << 1 | x >> 30;
            } else if (!strcmp(given[1], "xorshift")) {
                uint32_t t = s[0] ^ (s[0] << 11);
                memmove(s, s + 1, 12);
                s[3] = (s[3] ^ (s[3] >> 19)) ^ (t ^ (t >> 8));
                words[i] = s[3];
            } else {
                uint32_t c[4] = {(uint32_t)place, 0, 0, 0};
                for (int round = 0; round < 3; round++) {
                    uint64_t a = (uint64_t)0xD2511F53u * c[0];
                    uint64_t b = (uint64_t)0xCD9E8D57u * c[2];
                    c[0] = (uint32_t)(b >> 32) ^ c[1];
                    c[1] = (uint32_t)b;
                    c[2] = (uint32_t)(a >> 32) ^ c[3];
                    c[3] = (uint32_t)a;
                }

                words[i] = c[place++ & 3];
            }
        }

        if (fwrite(words, 4, 16384, stdout) != 16384) {
            return 0;
        }
    }
}
