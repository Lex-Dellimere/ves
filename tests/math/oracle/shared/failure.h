// How an oracle ends a run that it cannot judge: one line on standard error and exit code 2.
#pragma once

#include <errno.h>
#include <pthread.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/wait.h>

static inline _Noreturn void stop_run(const char *format, ...) {
    // Never unlocked, so that a second thread cannot add a line before the process ends.
    flockfile(stderr);

    va_list values;
    va_start(values, format);
    vfprintf(stderr, format, values);
    va_end(values);
    fputc('\n', stderr);
    exit(2);
}

static inline FILE *open_file(const char *path, const char *mode) {
    FILE *file = fopen(path, mode);

    if (!file) {
        stop_run("cannot open %s: %s", path, strerror(errno));
    }

    return file;
}

static inline FILE *open_command(const char *command) {
    FILE *pipe = popen(command, "r");

    if (!pipe) {
        stop_run("cannot start %s: %s", command, strerror(errno));
    }

    return pipe;
}

static inline void start_thread(pthread_t *thread, void *(*work)(void *), void *argument) {
    int error = pthread_create(thread, NULL, work, argument);

    if (error) {
        stop_run("cannot start a thread: %s", strerror(error));
    }
}

// status is what system, pclose or waitpid gave for the program under test.
static inline void check_program_status(int status) {
    if (status == -1) {
        stop_run("cannot wait for the program: %s", strerror(errno));
    }

    if (WIFSIGNALED(status)) {
        stop_run("the program was ended by signal %d", WTERMSIG(status));
    }

    if (WEXITSTATUS(status)) {
        stop_run("the program ended with exit code %d", WEXITSTATUS(status));
    }
}
