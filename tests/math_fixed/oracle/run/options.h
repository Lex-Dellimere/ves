// The words after the function and the program.
#ifndef RUN_OPTIONS_H
#define RUN_OPTIONS_H

#include "run/run.h"
#include <stdbool.h>

// Returns false for an unknown word. run->chosen has to be set.
bool apply_option(Run *run, const char *word);

#endif
