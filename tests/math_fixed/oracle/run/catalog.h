// The functions of both tables, by name.
#ifndef RUN_CATALOG_H
#define RUN_CATALOG_H

#include "shared/judge.h"

void print_catalog(void);

// Returns NULL for an unknown name.
const Entry *find_function(const char *name);

#endif
