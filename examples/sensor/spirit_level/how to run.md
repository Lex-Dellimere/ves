# A spirit level

An MPU-6050 on a Pico 2 tells whether the board lies level. The light on the Pico 2 is on while it leans by less than 3 degrees.

Type the commands in the folder `veslang`. This has run on the simulated Pico 2 with a simulated sensor. Nobody has tried it on a physical board
yet.

## 1. Join the parts

```mermaid
flowchart LR
    subgraph pico[Pico 2]
        data[GP4]
        clock[GP5]
        supply[3V3]
        ground[GND]
    end
    data --- sda[MPU-6050 SDA]
    clock --- scl[MPU-6050 SCL]
    supply --- vcc[MPU-6050 VCC]
    ground --- gnd[MPU-6050 GND]
```

Leave the other pins of the board with the sensor open. When its pin AD0 is joined to 3V3, the sensor has another address. Then write
`MPU6050::other_address` in `src/main.ves` in place of `MPU6050::usual_address`.

## 2. Put the program on the Pico 2

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/sensor/spirit_level
```

## 3. Read the light

- It is on while the board lies level, and off while it leans.
- Five blinks a second say that no sensor answers. Look at the four wires first, and then at AD0.
- One blink in two seconds says that the chip is another one than an MPU-6050 or a known copy of it. Many cheap boards carry such chips, and
  their numbers may be wrong.
- If the light stays off on a level table, hold the board at other angles. A chip that sits a few degrees off on its board needs that much.
