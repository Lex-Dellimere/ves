// Runs the tested program through the shell, with the request as its standard input.
#define _GNU_SOURCE
#include "shared/program.h"
#include "shared/fail.h"
#include <errno.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/wait.h>
#include <unistd.h>

static int write_request(const uint64_t *words, size_t count) {
    int request = memfd_create("request", 0);
    ssize_t length = (ssize_t)(count * 8);

    if (request < 0) {
        fail("memfd_create failed: %s", strerror(errno));
    }

    if (write(request, words, count * 8) != length) {
        fail("writing the request failed: %s", strerror(errno));
    }

    lseek(request, 0, SEEK_SET);

    return request;
}

static void run_shell(const char *command, int request, const int results[2]) {
    dup2(request, 0);
    dup2(results[1], 1);
    close(request);
    close(results[0]);
    close(results[1]);
    execl("/bin/sh", "sh", "-c", command, NULL);
    _exit(127);
}

FILE *start_program(const char *command, const uint64_t *words, size_t count, pid_t *child) {
    int request = write_request(words, count);
    int results[2];

    if (pipe(results)) {
        fail("pipe failed: %s", strerror(errno));
    }

    *child = fork();

    if (*child < 0) {
        fail("fork failed: %s", strerror(errno));
    }

    if (*child == 0) {
        run_shell(command, request, results);
    }

    close(request);
    close(results[1]);
    FILE *stream = fdopen(results[0], "r");

    if (!stream) {
        fail("fdopen failed: %s", strerror(errno));
    }

    return stream;
}

void finish_program(FILE *results, pid_t child) {
    int status;

    fclose(results);

    if (waitpid(child, &status, 0) != child) {
        fail("waitpid failed: %s", strerror(errno));
    }

    if (WIFSIGNALED(status)) {
        fail("the program was ended by signal %d", WTERMSIG(status));
    }

    if (WEXITSTATUS(status) != 0) {
        fail("the program ended with exit code %d", WEXITSTATUS(status));
    }
}
