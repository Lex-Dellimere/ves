// The threads of hard64.
#pragma once

#include <stdint.h>
#include <time.h>

// Searches until the end time in at most 64 threads, each seeded by the system.
void search_until(time_t end);

// Blocks of STEP * STRETCHES inputs that the threads have finished.
uint64_t count_blocks(void);
