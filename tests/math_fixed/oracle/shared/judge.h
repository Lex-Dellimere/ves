// What a judge of one case reads and writes, and the tables of the judges.
#ifndef SHARED_JUDGE_H
#define SHARED_JUDGE_H

#include <gmp.h>
#include <mpfr.h>
#include <stdint.h>

typedef struct {
    mpfr_t out;
    mpfr_t first;
    mpfr_t second;
} RealScratch;

typedef struct {
    mpz_t first;
    mpz_t second;
    mpz_t spare;
    mpz_t result;
} WholeScratch;

typedef struct {
    RealScratch reals;
    WholeScratch wholes;
    uint64_t by_mpfr;
} Worker;

// OUTSIDE says that a function owes nothing for the inputs.
typedef enum { OUTSIDE, INSIDE } Verdict;

typedef Verdict (*JudgeFunction)(Worker *worker, const uint64_t *inputs, uint64_t *right);

typedef struct {
    int number;
    const char *name;
    // How many words the program reads for one result.
    int input_count;
    // Bits of input that a full run counts through, or 0.
    int domain;
    // Bits of the result, below 0 for a signed one, 0 for packed parts.
    int width;
    JudgeFunction judge;
} Entry;

// Set by the word pure: GMP or MPFR decides every input.
extern int pure;
extern const Entry whole_entries[];
extern const Entry real_entries[];

#endif
