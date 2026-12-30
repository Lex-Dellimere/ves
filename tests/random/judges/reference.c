/* Streams written from the published definitions, to compare with the Ves programs byte for byte.
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void philox_block(uint64_t seed, uint64_t stream, uint64_t place, uint32_t out[4]) {
    uint32_t c[4] = {
        (uint32_t)place, (uint32_t)(place >> 32), (uint32_t)stream, (uint32_t)(stream >> 32)
    };
    uint32_t k0 = (uint32_t)seed;
    uint32_t k1 = (uint32_t)(seed >> 32);
    for (int round = 0; round < 10; round++) {
        uint64_t a = (uint64_t)0xD2511F53u * c[0];
        uint64_t b = (uint64_t)0xCD9E8D57u * c[2];
        uint32_t next[4] = {
            (uint32_t)(b >> 32) ^ c[1] ^ k0, (uint32_t)b, (uint32_t)(a >> 32) ^ c[3] ^ k1,
            (uint32_t)a
        };
        memcpy(c, next, 16);
        k0 += 0x9E3779B9u;
        k1 += 0xBB67AE85u;
    }

    memcpy(out, c, 16);
}

#define A 0xfff145f8ull
#define M 0xfff145f7ffffffffull

static uint64_t times(uint64_t a, uint64_t b) {
    return (uint64_t)((unsigned __int128)a * b % M);
}

static void carry_stream(uint64_t seed, uint64_t stream, uint64_t rounds) {
    uint64_t z = seed + 0x9e3779b97f4a7c15ull;
    z = (z ^ (z >> 30)) * 0xbf58476d1ce4e5b9ull;
    z = (z ^ (z >> 27)) * 0x94d049bb133111ebull;
    z ^= z >> 31;
    uint64_t state = (uint32_t)z | (1 + ((z >> 32) * (A - 2) >> 32)) << 32;
    uint64_t step = A;
    for (int i = 0; i < 48; i++) {
        step = times(step, step);
    }

    for (uint64_t i = 0; i < stream; i++) {
        state = times(state, step);
    }

    static uint32_t block[16384];
    for (uint64_t round = 0; round < rounds; round++) {
        for (int i = 0; i < 16384; i++) {
            block[i] = (uint32_t)state ^ (uint32_t)(state >> 32);
            state = A * (uint32_t)state + (state >> 32);
        }

        fwrite(block, 4, 16384, stdout);
    }
}

/* One word from each of 1,024 neighbour streams in turn. */
static void carry_many(uint64_t seed, uint64_t rounds) {
    uint64_t z = seed + 0x9e3779b97f4a7c15ull;
    z = (z ^ (z >> 30)) * 0xbf58476d1ce4e5b9ull;
    z = (z ^ (z >> 27)) * 0x94d049bb133111ebull;
    z ^= z >> 31;
    uint64_t state[1024];
    uint64_t step = A;
    for (int i = 0; i < 48; i++) {
        step = times(step, step);
    }

    state[0] = (uint32_t)z | (1 + ((z >> 32) * (A - 2) >> 32)) << 32;
    for (int i = 1; i < 1024; i++) {
        state[i] = times(state[i - 1], step);
    }

    static uint32_t block[16384];
    for (uint64_t round = 0; round < rounds; round++) {
        for (int i = 0; i < 16384; i++) {
            uint64_t now = state[i & 1023];
            block[i] = (uint32_t)now ^ (uint32_t)(now >> 32);
            state[i & 1023] = A * (uint32_t)now + (now >> 32);
        }

        fwrite(block, 4, 16384, stdout);
    }
}

/* One block from each of 1,024 neighbour streams in turn. */
static void philox_many(uint64_t seed, uint64_t rounds) {
    static uint32_t block[16384];
    for (uint64_t round = 0; round < rounds; round++) {
        for (uint64_t index = 0; index < 4096; index++) {
            philox_block(seed, index & 1023, round * 4 + (index >> 10), block + index * 4);
        }

        fwrite(block, 4, 16384, stdout);
    }
}

static void xoshiro_step(uint64_t s[4]) {
    uint64_t t = s[1] << 17;
    s[2] ^= s[0];
    s[3] ^= s[1];
    s[1] ^= s[2];
    s[0] ^= s[3];
    s[2] ^= t;
    s[3] = s[3] << 45 | s[3] >> 19;
}

static uint64_t xoshiro_next(uint64_t s[4]) {
    uint64_t sum = s[0] + s[3];
    uint64_t given = (sum << 23 | sum >> 41) + s[0];
    xoshiro_step(s);
    return given;
}

static void xoshiro_jump(uint64_t s[4], const uint64_t polynomial[4]) {
    uint64_t total[4] = {0};
    for (int bit = 0; bit < 256; bit++) {
        if (polynomial[bit / 64] >> (bit % 64) & 1) {
            for (int i = 0; i < 4; i++) {
                total[i] ^= s[i];
            }
        }

        xoshiro_step(s);
    }

    memcpy(s, total, sizeof total);
}

/* Streams first to first + many - 1 in turn, one number from each. */
static void xoshiro_streams(uint64_t seed, uint64_t first, uint64_t many, uint64_t rounds) {
    static const uint64_t near[4] = {
        0x180ec6d33cfd0aba, 0xd5a61266f0c9392c, 0xa9582618e03fc9aa, 0x39abdc4529b1661c
    };
    static const uint64_t far[4] = {
        0x76e15d3efefdcbbf, 0xc5004e441c522fb3, 0x77710069854ee241, 0x39109bb02acbe635
    };
    static uint64_t state[1024][4];
    for (uint64_t i = 0; i < many; i++) {
        uint64_t place = seed;
        for (int j = 0; j < 4; j++) {
            uint64_t z = place += 0x9e3779b97f4a7c15ull;
            z = (z ^ (z >> 30)) * 0xbf58476d1ce4e5b9ull;
            z = (z ^ (z >> 27)) * 0x94d049bb133111ebull;
            state[i][j] = z ^ (z >> 31);
        }

        for (uint64_t j = 0; j < ((first + i) & 255); j++) {
            xoshiro_jump(state[i], near);
        }

        for (uint64_t j = 0; j < (first + i) >> 8; j++) {
            xoshiro_jump(state[i], far);
        }
    }

    static uint64_t block[8192];
    for (uint64_t round = 0; round < rounds; round++) {
        for (uint64_t i = 0; i < 8192; i++) {
            block[i] = xoshiro_next(state[i % many]);
        }

        fwrite(block, 8, 8192, stdout);
    }
}

int main(int count, char **words) {
    if (count == 5 && !strcmp(words[1], "xoshiro")) {
        xoshiro_streams(
            strtoull(words[2], 0, 10), strtoull(words[3], 0, 10), 1, strtoull(words[4], 0, 10)
        );
        return 0;
    }

    if (count == 4 && !strcmp(words[1], "xoshiro_many")) {
        xoshiro_streams(strtoull(words[2], 0, 10), 0, 1024, strtoull(words[3], 0, 10));
        return 0;
    }

    if (count == 4 && !strcmp(words[1], "carry_many")) {
        carry_many(strtoull(words[2], 0, 10), strtoull(words[3], 0, 10));
        return 0;
    }

    if (count == 4 && !strcmp(words[1], "philox_many")) {
        philox_many(strtoull(words[2], 0, 10), strtoull(words[3], 0, 10));
        return 0;
    }

    if (count == 5 && !strcmp(words[1], "carry")) {
        carry_stream(
            strtoull(words[2], 0, 10), strtoull(words[3], 0, 10), strtoull(words[4], 0, 10)
        );
        return 0;
    }

    if (count < 6 || strcmp(words[1], "philox")) {
        return 2;
    }

    uint64_t seed = strtoull(words[2], 0, 10);
    uint64_t stream = strtoull(words[3], 0, 10);
    uint64_t first = strtoull(words[4], 0, 10);
    uint64_t rounds = strtoull(words[5], 0, 10);
    static uint32_t block[16384];
    for (uint64_t round = 0; round < rounds; round++) {
        for (uint64_t index = 0; index < 4096; index++) {
            philox_block(seed, stream, first + round * 4096 + index, block + index * 4);
        }

        fwrite(block, 4, 16384, stdout);
    }
}
