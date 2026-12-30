// A quotient of the two scratch operands, rounded as asked.
#ifndef WHOLE_DIVIDE_H
#define WHOLE_DIVIDE_H

#include "shared/judge.h"

typedef enum { DOWN, UP, NEAREST } Rounding;

// Divides first by second into result. NEAREST takes a tie to the even quotient.
void divide_scratch(Worker *worker, Rounding rounding);

#endif
