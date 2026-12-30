// Solves the linear congruence of one stretch.
#pragma once

#include "settings.h"

// The least x >= 0 with factor * x mod modulus in low..high, or a number past every limit.
wide least_solution(wide factor, wide modulus, wide low, wide high, int depth);
