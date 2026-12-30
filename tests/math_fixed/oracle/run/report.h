// The text that the oracle prints and writes.
#ifndef RUN_REPORT_H
#define RUN_REPORT_H

#include "run/run.h"

void print_usage(void);

void print_wrong_case(const Entry *chosen, const uint64_t *inputs, uint64_t got, uint64_t right);

void write_hard_case(FILE *hard, const Entry *chosen, const uint64_t *inputs, uint64_t right);

void print_summary(const Run *run, const Tally *tally);

#endif
