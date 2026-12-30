// The wide values of the hyperbolic functions, before rounding.
#pragma once

#include <stdint.h>

#include "wide_value.h"

Value wide_cosine(uint32_t raw);
Value wide_sine(uint32_t raw);
Value wide_tangent(uint32_t raw);
