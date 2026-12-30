// Reads the cases of a list file.
#ifndef RUN_LIST_H
#define RUN_LIST_H

#include "run/run.h"

// Sets source->listed, input_count words for each line. Fails on an unreadable file or short line.
void read_list(Source *source, const char *path, int input_count);

#endif
