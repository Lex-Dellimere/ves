// A running copy of the program under test that answers block by block.
#pragma once

#include <stdint.h>
#include <sys/types.h>

enum { BLOCK_SIZE = 32768 };

typedef struct {
    int to;
    int back;
    pid_t process;
} Child;

Child start_child(void);

// Takes BLOCK_SIZE pairs and fills as many results, or exits with code 2.
void ask_child(const Child *child, const uint64_t *pairs, uint32_t *got);
// Exits with code 2 when the program ended with a failure.
void stop_child(const Child *child);
