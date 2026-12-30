// Judges a whole run with several threads.
#ifndef RUN_THREADS_H
#define RUN_THREADS_H

#include "run/run.h"

// Returns when every chunk is judged. run->threads is 1 to MOST_THREADS.
void run_threads(const Run *run, Shared *shared);

#endif
