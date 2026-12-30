// Judges whole blocks of neighbouring f32 inputs.
#pragma once

#include <mpfr.h>
#include <stdint.h>

enum { BLOCK_SIZE = 65536 };

// Judges every input of the blocks with no program.
void judge_search_blocks(uint64_t start, uint64_t blocks, mpfr_t input, mpfr_t exact);

// Judges the blocks at start together with the same blocks with the sign set.
void judge_odd_blocks(uint64_t start, uint64_t blocks, mpfr_t input, mpfr_t exact);

// Exits with code 2 when the program fails or gives less than a block.
void judge_program_blocks(uint64_t start, uint64_t blocks, mpfr_t input, mpfr_t exact);
