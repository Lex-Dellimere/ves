// Sends inputs through the program under test.
#pragma once

#include "inputs.h"

// Fills got and returns 1, or says how many results came back and returns 0.
int run_program(const Inputs *inputs);
