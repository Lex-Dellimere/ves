// Sends pairs through the program under test.
#pragma once

#include "pairs.h"

// Fills got, or ends the run with exit code 2.
void run_program(Pairs *pairs);
