// Names what is wrong and ends the process.
#include "shared/fail.h"
#include <pthread.h>
#include <stdarg.h>
#include <stdio.h>
#include <unistd.h>

_Noreturn void fail(const char *format, ...) {
    // Never unlocked, so that two failing threads write one line.
    static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
    va_list values;

    pthread_mutex_lock(&lock);
    fflush(stdout);

    va_start(values, format);
    vfprintf(stderr, format, values);
    va_end(values);
    fputc('\n', stderr);

    // Other threads may still run, so no handlers of exit may run here.
    _exit(2);
}
