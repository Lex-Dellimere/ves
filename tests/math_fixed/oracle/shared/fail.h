// Ends a test that can't be trusted.
#ifndef SHARED_FAIL_H
#define SHARED_FAIL_H

// Writes one line to standard error and exits with 2. Only the first thread to call it writes.
_Noreturn void fail(const char *format, ...) __attribute__((format(printf, 1, 2)));

#endif
