# A place from satellites on a Pico 2

The board reads a receiver such as a u-blox NEO-6M, and tells the computer on its USB cable where it is and how fast it moves.

You need a Pico 2, a receiver that takes 3.3 V, and four wires.

| Receiver | Pico 2 |
|---|---|
| VCC | pin 36, 3V3 |
| GND | pin 38 |
| TX | pin 2, GPIO 1 |
| RX | pin 1, GPIO 0, only for commands to the receiver |

1. Build the program with `build/ves build examples/nmea/satellite_place`.
2. Hold BOOTSEL while you plug the board in, and copy `examples/nmea/satellite_place/build/program.uf2` onto the drive `RP2350`.
3. Open the serial port of the board, such as `/dev/ttyACM0`.

A receiver takes up to a minute under the open sky to find its place, and the board says `no satellites yet` until then. Latitude and longitude are in
ten millionths of a degree: 481173000 is 48.1173 degrees north.

If nothing comes, TX and RX are swapped or the ground is missing. If `sentences were damaged` counts up, the receiver talks at another speed than 9,600 baud.

It has run on the simulated Pico 2, and on no physical board yet.
