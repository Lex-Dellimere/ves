# A light over the USB cable

A computer tells a Pico 2 ten times to switch its green light. Every third frame from the computer is damaged on purpose,
and the light still switches ten times.

Type every command in the folder `veslang`. A line that starts with `error[V` means that a build has stopped.

## 1. Build the program for the board

```bash
build/ves build examples/alph/usb_light/board
```

You see one line with a count of functions and operations. The file `examples/alph/usb_light/board/build/program.uf2` is
there, with about 24 KB.

## 2. Load it onto the board

Hold the BOOTSEL button, plug in the USB cable, and let the button go. A drive named `RP2350` appears. Copy the file:

```bash
cp examples/alph/usb_light/board/build/program.uf2 /media/$USER/RP2350/
```

The drive goes away by itself, and the green light flashes once, for a moment. Then it stays dark. The program runs and waits
for the computer. The flash comes each time you plug the board in.

- **No drive.** `lsusb -d 2e8a:` lists the board when the computer sees it. When it lists nothing, try another cable, since
  some only carry power, and hold the button until the cable is in. When it lists the board, mount the drive with
  `udisksctl mount -b /dev/disk/by-label/RP2350`.
- **No flash.** Unplug the board, plug it in again without the button, and watch the light. When there is none, go on with
  step 3 all the same, and note whether the port is there in step 4. A Pico 2 W has its light on the radio chip, and this
  program doesn't reach it.
- **The light stays on.** The board stopped while its clocks started.
- **Two long flashes and a pause, again and again.** The crystal, a clock or a part of the chip did not answer.
- **A fast flicker without end.** The program ended on a fault.
- **The drive comes back.** The board has not taken the file. Copy it again.

## 3. Build the program for the computer

```bash
build/ves build examples/alph/usb_light/desk
```

You see one line with a count again. To run it on a Pi 400, write `target = LinuxArm64` in
`examples/alph/usb_light/desk/build.ves` first, and copy `desk/build/program` to the Pi.

## 4. Set the port

```bash
stty -F /dev/ttyACM0 raw -echo min 0 time 0
```

You see nothing, and that is right. Do this again each time the board was unplugged.

- **`No such file or directory`.** `ls /dev/ttyACM*` lists the ports. When the board has another number, such as
  `ttyACM1`, use it here and in step 5. When there is none, `journalctl -k -n 20` shows what the computer said
  about the board when you plugged it in.
- **`Permission denied`.** Your user has to be in the group `dialout`. `groups` lists yours.
- **`Device or resource busy`.** Another program holds the port, such as a serial monitor. Close it.

## 5. Switch the light

```bash
examples/alph/usb_light/desk/build/program < /dev/ttyACM0 > /dev/ttyACM0
```

The light changes twice a second, on first and then off. For each change the computer writes a line, from
`switched, 1 so far` to `switched, 10 so far`. After about 5 seconds the program ends, and the light is off. Type step 5 again,
and the count goes on from 10.

- **No line at all, and the light doesn't change.** The port waits for whole lines. Stop the program with Ctrl C and type
  step 4 again.
- **`the board is silent`.** Nothing has come from the board for 3 seconds. The program goes on by itself when the board
  answers. When it doesn't, stop it with Ctrl C, unplug the board, plug it in without the button, and go on from step 4. Stop
  the program first, or the board gets another port number.
- **The count stops and nothing is written.** Wait 3 seconds for `the board is silent`. When that doesn't come, the board
  still sends. Note the last number and whether the light is on.
- **The lines come and the light doesn't change.** The commands arrive and the pin doesn't move the light. Note it.
- **`the board can't say whether it switched`.** The board has started again in the middle. The count begins at 1 then.

## What to tell the Alph session

The step, the words on the screen, whether the light is on, off or changing, and the last number. After `ls /dev/ttyACM*` and
`lsusb -d 2e8a:`, what the two say.
