# A cart that sees

The firmware of a small cart for a Pico 2. A lidar looks around ten times a second, and the cart drives about, slows down before a thing, and turns
to the side with more room.

Type the commands in the folder `veslang`. This has driven on the simulated Pico 2 in a simulated room. Nobody has tried it on a physical board yet.

## 1. Join the parts

```mermaid
flowchart LR
    subgraph pico[Pico 2]
        hear[GP9]
        leftahead[GP2]
        leftback[GP3]
        rightahead[GP4]
        rightback[GP5]
        awake[GP6]
        five[VBUS or VSYS, 5 V]
        ground[GND]
    end
    hear --- tx[LD19 Tx]
    leftahead --- ain1[DRV8833 AIN1]
    leftback --- ain2[DRV8833 AIN2]
    rightahead --- bin1[DRV8833 BIN1]
    rightback --- bin2[DRV8833 BIN2]
    awake --- sleep[DRV8833 nSLEEP]
    ain1 -.- left[left motor at AOUT1 and AOUT2]
    bin1 -.- right[right motor at BOUT1 and BOUT2]
    five --- supply[LD19 P5V]
    ground --- grounds[GND of the battery, the DRV8833 and the LD19, and the PWM pin of the LD19]
```

The motors take their power from a battery at VM of the DRV8833, from 2.7 to 10.8 V as your motors need it. The PWM pin of the LD19 has to go to GND, or
its motor does not turn at its own speed. An LD06 works the same way.

Fix the lidar flat on the top of the cart, above everything else, with its front to the front of the cart.

## 2. Put the program on the Pico 2

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/lidar/cart
```

## 3. Try it on a box first

Set the cart on a box so its wheels hang in the air.

- The wheels turn forward as soon as the lidar runs. If one turns backward, change the two wires of its motor.
- Hold a hand 30 centimetres before the lidar. One wheel turns backward now.
- Pull the wire at GP9. Both wheels stop within half a second.

Then set it on the floor.

## What it does not see

The lidar looks along one flat plane. The cart runs into a table whose legs stand wide apart, falls down stairs, and drives over what is lower than
the lidar. Black cloth and glass may give no light back. When a part of 10 degrees ahead gives none at all, the cart stops, but a thin black pole
before a bright wall stays unseen.
