# First light on the Pico 2

1. Hold the BOOTSEL button, plug in the USB cable, and let the button go. A drive named `RP2350` appears.
2. Type `build/ves put boards/Pico2/blink.uf2`. The drive goes away. Copying the file onto it by hand does the same. To
   build the file from its source and copy it: `build/ves put examples/blink`.
3. The green LED beside the USB socket turns on for half a second and off for half a second, without end.
4. The LED stays dark: the program did not start, or the board is a Pico 2 W, whose LED is on the radio chip.
5. The LED stays lit: the core stopped while the clocks started. Two long flashes and a pause, again and again: the
   crystal, the clock or a device did not answer. Flickers fast: a fault. A flash of 6 ms at the start is normal.
6. For text, do step 1 again and type `build/ves run examples/hello`. It copies the program and shows what it writes.
7. A line comes each second: `running for 1 s`, `running for 2 s`. Ctrl-C ends the listening, and the board goes on.
   `build/ves listen` shows the lines again.
8. Type `build/ves run examples/hello` once more, without the button. The board goes into BOOTSEL by itself.
9. `boards/Pico2/starts.uf2` counts how often it has started and keeps the number in flash. `this is start 1` comes the
   first time, and one more each time you plug the board in.
10. No `/dev/ttyACM0`: `journalctl -k -n 20` shows what the computer said about the board.
