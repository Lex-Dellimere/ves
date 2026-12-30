// Compares a program's results with the right ones, which GMP and MPFR decide.
#include "run/catalog.h"
#include "run/options.h"
#include "run/report.h"
#include "run/threads.h"
#include "shared/fail.h"
#include <sys/random.h>

int pure;

// Sets the mode and the end that no word gave. Returns false when a full run is too long.
static bool complete_source(Source *source, const Entry *chosen) {
    if (source->mode == MODE_UNSET) {
        source->mode = MODE_EVERY;

        if (!chosen->domain && !source->has_last) {
            return false;
        }
    }

    if (!source->has_last) {
        source->last = 1ull << chosen->domain;
    }

    return true;
}

// Returns the exit code, or 0 when the run is ready.
static int prepare_run(Run *run, int argc, char **argv) {
    run->chosen = find_function(argv[1]);

    if (!run->chosen) {
        fprintf(stderr, "no function %s\n", argv[1]);

        return 2;
    }

    run->program = argv[2];

    if (getrandom(&run->source.seed, 8, 0) != 8) {
        return 2;
    }

    for (int i = 3; i < argc; i++) {
        if (!apply_option(run, argv[i])) {
            fprintf(stderr, "unknown option %s\n", argv[i]);

            return 2;
        }
    }

    if (!complete_source(&run->source, run->chosen)) {
        fprintf(stderr, "%s has too many inputs for a full run\n", argv[1]);

        return 2;
    }

    return 0;
}

int main(int argc, char **argv) {
    static Shared shared = { .lock = PTHREAD_MUTEX_INITIALIZER };
    Run run = { .threads = 4, .source = { .mode = MODE_UNSET }, .output = { .shown = 20 } };

    setvbuf(stdout, NULL, _IOLBF, 0);

    if (argc < 3) {
        print_catalog();
        print_usage();

        return 2;
    }

    int failure = prepare_run(&run, argc, argv);

    if (failure) {
        return failure;
    }

    run_threads(&run, &shared);

    if (shared.tally.tested == 0) {
        fail("no input was judged");
    }

    if (run.output.hard) {
        fclose(run.output.hard);
    }

    print_summary(&run, &shared.tally);

    return shared.tally.wrong != 0;
}
