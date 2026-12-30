// Starts the tested program on a request and checks how it ends.
#ifndef SHARED_PROGRAM_H
#define SHARED_PROGRAM_H

#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <sys/types.h>

// Returns the program's standard output, which finish_program closes. Fails when it can't start.
FILE *start_program(const char *command, const uint64_t *words, size_t count, pid_t *child);

// Fails unless the program ended with exit code 0.
void finish_program(FILE *results, pid_t child);

#endif
