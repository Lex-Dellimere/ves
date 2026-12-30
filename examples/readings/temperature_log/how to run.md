# A log of the temperature

A Pico 2 measures the temperature of its chip once a second and keeps it in its flash. It needs no computer for that, so it
can run on a battery or a charger. When a computer is there, it gets every measurement that it doesn't have yet.

Type every command in the folder `veslang`. What to do when a step doesn't go as written stands in
`examples/alph/usb_light/how to run.md`.

## 1. Build both programs

```bash
build/ves build examples/readings/temperature_log/board
```

```bash
build/ves build examples/readings/temperature_log/desk
```

## 2. Load the board

Hold the BOOTSEL button, plug in the USB cable, and let the button go. A drive named `RP2350` appears. Copy the file:

```bash
cp examples/readings/temperature_log/board/build/program.uf2 /media/$USER/RP2350/
```

The drive goes away, and the green light flashes once a second. Each flash is a measurement that stands in flash. No flash
means that the flash didn't take it.

## 3. Take the measurements

```bash
sbcl --script examples/readings/temperature_log/take.lisp
```

This needs SBCL, which `apt install sbcl` brings on Debian and Ubuntu. It sets the port `/dev/ttyACM0` and starts the program from step 1. For another port, write its name behind it. A line comes
for each measurement, and the same lines go into `readings.csv` beside the script, which a spreadsheet can open. Ctrl C ends
it.

```
time,store,number,start,seconds,degrees
2026-12-23 14:43:34,174584833,8,2,1.0,24.80
```

- `time` is the time of day by the clock of your computer. It stays empty for a start of the board in which the computer
  never met it, since the board has no clock.
- `store` stands for this row of measurements, and `number` counts them.
- `start` says how often the board had started, and `seconds` goes from that start on.
- `degrees` is in Celsius. The chip is some degrees warmer than the room, and its sensor moves in steps of about half a
  degree.

## 4. Take the computer away

- **End the script, wait a minute, and start it again.** About 60 lines come at once, and the numbers go on where they were.
- **Pull the cable out, and run the board on a charger for a while.** Plug it into the computer again, start the script, and
  all of it comes. `start` is higher by one for each time the board got power.
- **Two numbers are missing after each start.** The board leaves them out, because the power may have gone while a
  measurement was written there.

The board keeps about 130,000 measurements, which is 36 hours. After that the newest take the place of the oldest.

## What to tell the Alph session

The step, the words on the screen, what the light does, and the last lines of `readings.csv`.
