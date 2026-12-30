# What the board tells of its chip

A Pico 2 sends the temperature of its chip and the longest pause of its program over the USB cable. A value goes out when
it has moved, and every 5 seconds. A program on the computer writes what comes.

Type every command in the folder `veslang`. What to do when a step doesn't go as written stands in
`examples/alph/usb_light/how to run.md`.

## 1. Build both programs

```bash
build/ves build examples/telemetry/chip_values/board
```

```bash
build/ves build examples/telemetry/chip_values/desk
```

## 2. Load the board

Hold the BOOTSEL button, plug in the USB cable, and let the button go. A drive named `RP2350` appears. Copy the file:

```bash
cp examples/telemetry/chip_values/board/build/program.uf2 /media/$USER/RP2350/
```

## 3. Watch the values

```bash
sbcl --script examples/telemetry/chip_values/show.lisp
```

This needs SBCL, which `apt install sbcl` brings on Debian and Ubuntu.

It writes lines such as these, until you press Ctrl and C:

```
the board has started
the chip has 31.3 degrees
the longest pause was 1152 microseconds
```

Lay a finger on the chip, and the temperature comes more often.
