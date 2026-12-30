# A picture by two boards

A Pico 2 and a computer compute one picture together. Neither of them leads. Each takes a piece that nobody has, and tells
the other one its letters. Each side takes 100 ms for a piece, so that one can watch.

1. `build/ves build examples/alph/shared_picture/board` makes `board/build/program.uf2`.
2. Hold the BOOTSEL button, plug in the USB cable, and let the button go. A drive named `RP2350` appears. Copy the file
   onto it. The drive goes away.
3. `build/ves build examples/alph/shared_picture/desk` makes the program for the computer. On a Pi 400, write
   `target = LinuxArm64` in `desk/build.ves` first.
4. In `examples/alph/shared_picture`, alone: `desk/build/program < /dev/null > /dev/null`. It takes about 10 seconds, and the
   picture is in `picture.txt`.
5. `stty -F /dev/ttyACM0 raw -echo min 0 time 0`
6. Together: `desk/build/program < /dev/ttyACM0 > /dev/ttyACM0`. The light of the board changes with each piece it has
   done, and the last line says who did how many, and in how many seconds.
7. Run step 6 again and pull the cable out in the middle. The computer does the rest alone.
