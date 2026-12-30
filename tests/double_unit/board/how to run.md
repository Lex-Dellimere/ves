# The f64 unit on a Pico 2

This program compares the f64 unit of the RP2350 with the software, bit by bit, on random and hard numbers. It does the
same in an interrupt that comes every 97 microseconds.

1. Hold the BOOTSEL button, plug in the USB cable, and let the button go.
2. Type `build/ves run tests/double_unit/board` in the folder of the project. Let it run for a minute.
3. The light tells the result:
   - on for a second and off for a second: every result was right.
   - a fast flicker: a result was wrong, or the program stopped with a fault.
   - always on or always off: the program did not start.
4. Keep the lines that it writes. `compared` and `in interrupts` count the results. `work 0` to `work 8` are the cycles
   of 64 rounds: an empty round, then sum, product, quotient and root with the unit, then the same four in software.

When every result was right, `uses_double_unit` in `chips/RP2350/rp2350.ves` can turn true.
