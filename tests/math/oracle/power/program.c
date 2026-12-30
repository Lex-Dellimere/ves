// The program under test reads its pairs from a file in TMPDIR and writes its results to one.
#define _GNU_SOURCE
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>

#include "failure.h"
#include "program.h"
#include "settings.h"
#include "temporary.h"

void run_program(Pairs *pairs) {
    char from_name[4096];
    char to_name[4096];
    write_temporary(from_name, sizeof from_name, "in", pairs->given, sizeof(Pair), pairs->count);
    close(make_temporary(to_name, sizeof to_name, "out"));

    char command[12288];
    snprintf(command, sizeof command, "%s 2 < %s > %s", settings.program, from_name, to_name);
    int status = system(command);

    FILE *received = open_file(to_name, "r");
    uint64_t back = fread(pairs->got, 8, pairs->count, received);
    fclose(received);

    unlink(from_name);
    unlink(to_name);
    check_program_status(status);

    if (back != pairs->count) {
        stop_run("%lu results came back for %lu pairs", back, pairs->count);
    }
}
