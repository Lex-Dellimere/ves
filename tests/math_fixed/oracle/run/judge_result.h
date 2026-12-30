// Judges one result of the program.
#ifndef RUN_JUDGE_RESULT_H
#define RUN_JUDGE_RESULT_H

#include "run/run.h"

void judge_result(const Job *job, Worker *worker, const uint64_t *inputs, uint64_t got);

#endif
