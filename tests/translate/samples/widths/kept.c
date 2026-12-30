int add(int v) { static int total; total += v & 7; return total; }
int one(void) { return 1; }
