// The program under test reads its inputs from a file in TMPDIR and writes its results to one.
#define _GNU_SOURCE
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>

#include "failure.h"
#include "program.h"
#include "report.h"
#include "settings.h"
#include "temporary.h"

int run_program(const Inputs *inputs) {
    char from_name[4096];
    char to_name[4096];
    write_temporary(from_name, sizeof from_name, "in", inputs->given, 8, inputs->count);
    close(make_temporary(to_name, sizeof to_name, "out"));

    char command[12288];
    snprintf(command, sizeof command, "%s 2 < %s > %s", settings.program, from_name, to_name);
    int status = system(command);

    FILE *received = open_file(to_name, "r");
    uint64_t back = fread(inputs->got, 8, inputs->count, received);
    fclose(received);

    unlink(from_name);
    unlink(to_name);
    check_program_status(status);

    if (back != inputs->count) {
        print_missing_results(back, inputs->count);

        return 0;
    }

    return 1;
}
