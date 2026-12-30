// The chosen pairs: edges of the domain, exact results, ties and the limits of the results.
#pragma once

#include "pairs.h"

// Pairs of small, large and special numbers.
void add_edges(Pairs *pairs);

// Pairs x = n^(2^j) * 2^(a 2^j) and y = k / 2^j, whose results n^k * 2^(a k) end after few bits.
void add_exact_results(Pairs *pairs);

// Pairs whose results lie beside the largest number, the smallest normal one and the smallest one.
void add_limits(Pairs *pairs);
