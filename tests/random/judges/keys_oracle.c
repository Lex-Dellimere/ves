/* Runs a program under ptrace, gives its getrandom calls known bytes, and judges Random::Keys.
   The program writes fills of 70 bytes to standard output. The oracle has its own ChaCha20, which
   it first checks with two vectors of RFC 8439. At every write and at the end it searches the
   memory of the program for the keys that should be gone. A second getrandom call before the first
   write is a renewal: the chain then starts at the block of both noises together, and a copy of the
   first noise alone is harmless. */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ptrace.h>
#include <sys/user.h>
#include <sys/wait.h>
#include <unistd.h>

static uint32_t turn(uint32_t v, int n) {
    return v << n | v >> (32 - n);
}

static void quarter(uint32_t *s, int a, int b, int c, int d) {
    s[a] += s[b];
    s[d] = turn(s[d] ^ s[a], 16);
    s[c] += s[d];
    s[b] = turn(s[b] ^ s[c], 12);
    s[a] += s[b];
    s[d] = turn(s[d] ^ s[a], 8);
    s[c] += s[d];
    s[b] = turn(s[b] ^ s[c], 7);
}

static void block(const uint8_t key[32], uint32_t counter, uint8_t out[64]) {
    uint32_t first[16] = {0x61707865, 0x3320646e, 0x79622d32, 0x6b206574};
    memcpy(first + 4, key, 32);
    first[12] = counter;
    uint32_t s[16];
    memcpy(s, first, 64);
    for (int i = 0; i < 10; i++) {
        quarter(s, 0, 4, 8, 12);
        quarter(s, 1, 5, 9, 13);
        quarter(s, 2, 6, 10, 14);
        quarter(s, 3, 7, 11, 15);
        quarter(s, 0, 5, 10, 15);
        quarter(s, 1, 6, 11, 12);
        quarter(s, 2, 7, 8, 13);
        quarter(s, 3, 4, 9, 14);
    }

    for (int i = 0; i < 16; i++) {
        s[i] += first[i];
    }

    memcpy(out, s, 64);
}

static uint8_t keys[64][32];
static uint8_t parts[64][32];

static void follow(void) {
    uint8_t out[64];
    for (int i = 0; i + 1 < 64; i++) {
        block(keys[i], 0, out);
        memcpy(keys[i + 1], out, 32);
        memcpy(parts[i], out + 32, 32);
    }
}

/* Gives a set of the numbers of the keys of which any 8 bytes in a row lie in writable memory. */
static uint64_t search(pid_t child) {
    char name[64];
    snprintf(name, sizeof name, "/proc/%d/maps", child);
    FILE *maps = fopen(name, "r");
    snprintf(name, sizeof name, "/proc/%d/mem", child);
    FILE *memory = fopen(name, "r");
    uint64_t found = 0;
    char line[512];
    while (fgets(line, sizeof line, maps)) {
        unsigned long from, to;
        char rights[8];
        if (sscanf(line, "%lx-%lx %7s", &from, &to, rights) != 3 || rights[1] != 'w' ||
            to - from > 1 << 28) {
            continue;
        }

        uint8_t *held = malloc(to - from);
        fseek(memory, from, SEEK_SET);
        size_t got = fread(held, 1, to - from, memory);
        for (size_t at = 0; at + 8 <= got; at++) {
            for (int k = 0; k < 40; k++) {
                for (int part = 0; part < 32; part += 8) {
                    if (held[at] == keys[k][part] && !memcmp(held + at, keys[k] + part, 8)) {
                        found |= 1ull << k;
                    }
                }
            }
        }

        free(held);
    }

    fclose(maps);
    fclose(memory);
    return found;
}

static void show(const char *when, uint64_t found) {
    fprintf(stderr, "%s: keys in memory:", when);
    for (int k = 0; k < 40; k++) {
        if (found >> k & 1) {
            fprintf(stderr, " %d", k);
        }
    }

    fprintf(stderr, "\n");
}

int main(int count, char **words) {
    static const uint8_t first_vector[8] = {0x76, 0xb8, 0xe0, 0xad, 0xa0, 0xf1, 0x3d, 0x90};
    static const uint8_t second_vector[8] = {0x9f, 0x07, 0xe7, 0xbe, 0x55, 0x51, 0x38, 0x7a};
    uint8_t out[64];
    uint8_t zero[32] = {0};
    block(zero, 0, out);
    int good = !memcmp(out, first_vector, 8);
    block(zero, 1, out);
    if (!good || memcmp(out, second_vector, 8) || count < 2) {
        return 2;
    }

    FILE *noise = fopen("/dev/urandom", "r");
    if (fread(keys[0], 1, 32, noise) != 32) {
        return 2;
    }

    static uint8_t noise_given[2][32];
    memcpy(noise_given[0], keys[0], 32);
    if (fread(noise_given[1], 1, 32, noise) != 32) {
        return 2;
    }

    follow();
    int kept = count > 2 && !strcmp(words[2], "kept");
    int calls = 0;
    int line[2];
    if (pipe(line)) {
        return 2;
    }

    pid_t child = fork();
    if (child == 0) {
        dup2(line[1], 1);
        ptrace(PTRACE_TRACEME, 0, 0, 0);
        execv(words[1], words + 1);
        _exit(99);
    }

    int status;
    waitpid(child, &status, 0);
    ptrace(PTRACE_SETOPTIONS, child, 0, PTRACE_O_TRACESYSGOOD | PTRACE_O_EXITKILL);
    int entering = 1;
    int wrong = 0;
    int writes = 0;
    int blocks = 0;
    for (;;) {
        ptrace(PTRACE_SYSCALL, child, 0, 0);
        waitpid(child, &status, 0);
        if (WIFEXITED(status)) {
            break;
        }

        struct user_regs_struct registers;
        ptrace(PTRACE_GETREGS, child, 0, &registers);
        if (!entering && registers.orig_rax == 318) {
            for (int i = 0; i < 32; i += 8) {
                long word;
                memcpy(&word, noise_given[calls & 1] + i, 8);
                ptrace(PTRACE_POKEDATA, child, registers.rdi + i, word);
            }

            if (++calls == 2) {
                uint8_t both[32];
                for (int i = 0; i < 32; i++) {
                    both[i] = noise_given[0][i] ^ noise_given[1][i];
                }

                block(both, 0, out);
                memcpy(keys[0], out, 32);
                follow();
                fprintf(stderr, "renewed\n");
            }
        } else if (entering && registers.orig_rax == 1 && registers.rdi == 1) {
            uint64_t found = search(child);
            blocks += 3;
            show("write", found);
            wrong += found != 1ull << blocks;
            writes++;
        } else if (entering && (registers.orig_rax == 60 || registers.orig_rax == 231)) {
            uint64_t found = search(child);
            show("end", found);
            wrong += found != (kept ? 1ull << blocks : 0);
        }

        entering = !entering;
    }

    close(line[1]);
    int bad = 0;
    for (int fill = 0; fill < writes; fill++) {
        uint8_t have[70];
        if (read(line[0], have, 70) != 70) {
            bad++;
            break;
        }

        for (int i = 0; i < 70; i++) {
            bad += have[i] != parts[fill * 3 + i / 32][i % 32];
        }
    }

    printf(
        "%d fills, %d wrong bytes, %d searches found more than the newest key\n", writes, bad, wrong
    );
    return bad || wrong || writes == 0;
}
