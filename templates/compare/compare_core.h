/* Lets instructions of a microcontroller pass on this computer, where they do nothing. */
#if defined(__x86_64__)
__asm__(
    ".macro dmb rest:vararg\n.endm\n"
    ".macro dsb rest:vararg\n.endm\n"
    ".macro isb rest:vararg\n.endm\n"
    ".macro wfi rest:vararg\n.endm\n"
    ".macro wfe rest:vararg\n.endm\n"
    ".macro cpsid rest:vararg\n.endm\n"
    ".macro cpsie rest:vararg\n.endm\n"
    ".macro fence rest:vararg\n.endm\n"
);
#endif
