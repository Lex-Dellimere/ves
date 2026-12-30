// Starts the program under test and talks to it through pipes.
#define _GNU_SOURCE
#include <fcntl.h>
#include <pthread.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/wait.h>
#include <unistd.h>

#include "child.h"
#include "failure.h"
#include "settings.h"

static pthread_mutex_t start_lock = PTHREAD_MUTEX_INITIALIZER;

static void run_shell(const char *command, int input, int output) {
    signal(SIGPIPE, SIG_DFL);
    dup2(input, 0);
    dup2(output, 1);
    execl("/bin/sh", "sh", "-c", command, (char *)NULL);
    _exit(127);
}

Child start_child(void) {
    int input[2];
    int output[2];
    pthread_mutex_lock(&start_lock);
    // A program that leaves early must end in a failed write, which can be named.
    signal(SIGPIPE, SIG_IGN);

    if (pipe2(input, O_CLOEXEC) || pipe2(output, O_CLOEXEC)) {
        abort();
    }

    char command[4096];
    snprintf(command, sizeof command, "exec %s 2", settings.program);
    pid_t process = fork();

    if (!process) {
        run_shell(command, input[0], output[1]);
    }

    close(input[0]);
    close(output[1]);
    pthread_mutex_unlock(&start_lock);

    return (Child){ input[1], output[0], process };
}

static int wait_for(const Child *child) {
    int status;

    return waitpid(child->process, &status, 0) < 0 ? -1 : status;
}

// A program that failed is named before the pipe that it left.
static _Noreturn void stop_early(const Child *child, const char *message) {
    close(child->to);
    close(child->back);
    check_program_status(wait_for(child));
    stop_run("%s", message);
}

static void send_pairs(const Child *child, const uint64_t *pairs) {
    for (size_t done = 0; done < BLOCK_SIZE * 8;) {
        ssize_t moved = write(child->to, (const char *)pairs + done, BLOCK_SIZE * 8 - done);

        if (moved <= 0) {
            stop_early(child, "the program stopped");
        }

        done += (size_t)moved;
    }
}

static void receive_results(const Child *child, uint32_t *got) {
    for (size_t done = 0; done < BLOCK_SIZE * 4;) {
        ssize_t moved = read(child->back, (char *)got + done, BLOCK_SIZE * 4 - done);

        if (moved <= 0) {
            stop_early(child, "the program stopped early");
        }

        done += (size_t)moved;
    }
}

void ask_child(const Child *child, const uint64_t *pairs, uint32_t *got) {
    send_pairs(child, pairs);
    receive_results(child, got);
}

void stop_child(const Child *child) {
    close(child->to);
    check_program_status(wait_for(child));
    close(child->back);
}
