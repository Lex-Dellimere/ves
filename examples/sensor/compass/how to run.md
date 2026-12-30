# A compass

An MPU-6050 and a GY-271 board on a Pico 2 find north, even while the board leans. The light on the Pico 2 is on while it points to magnetic
north, within 10 degrees.

Type the commands in the folder `veslang`. This has run on the simulated Pico 2 with simulated sensors. Nobody has tried it on a physical board
yet.

## 1. Join the parts

Both sensors hang on the same two wires. Lay them flat on their backs, with the X arrow of each pointing the same way. That way is the front.
The program says so at the end of the lesson when the arrows differ. Keep the GY-271 a few centimetres away from the USB plug, from screws and
from motors.

```mermaid
flowchart LR
    subgraph pico[Pico 2]
        data[GP4]
        clock[GP5]
        supply[3V3]
        ground[GND]
    end
    data --- sda[SDA of both sensors]
    clock --- scl[SCL of both sensors]
    supply --- vcc[VCC of both sensors]
    ground --- gnd[GND of both sensors]
```

GY-271 boards carry a QMC5883L or a QMC5883P, and the program finds out which. Very old ones carry an HMC5883L, which this program doesn't know.

## 2. Put the program on the Pico 2

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/sensor/compass
```

## 3. Teach it

At the first start the light blinks once a second, and stays on for a longer part of the second the more it has learned. Point each side of the
board to the ground in turn and turn it around slowly there, which takes two or three minutes. When the blinks end, the lesson is over. To read
which side is missing, type:

```bash
build/ves listen
```

If the light falls back to short blinks, iron or a magnet moved near the board, and the lesson has begun again.

The board keeps the lesson without power. Give it a new one when a part near the sensors changes, and in another country. To do that, join GP15
to GND while the board starts.

## 4. Read the light

- It is on while the board points north, and off while it points elsewhere.
- Five blinks a second say that a sensor doesn't answer. Look at the four wires of both first.
- One blink a second after the lesson says that iron or a magnet is near.
- A map counts from true north. `Compass::find_true_heading` adds the difference, which maps name for each place.
