# A robot that drives a square

A robot with two wheels drives a square of 30 centimetres at the press of a button, with a Pico 2. It knows its place from the encoders at its
motors, and says which wheel is held or joined the wrong way.

Type the commands in the folder `veslang`. This has driven on the simulated Pico 2 with two simulated motors. Nobody has tried it on a physical
board yet.

## 1. Join the parts

The robot needs two geared motors with encoders, a wheel on each, and a ball or a small loose wheel as the third foot.

```mermaid
flowchart LR
    subgraph pico[Pico 2]
        leftahead[GP2]
        leftback[GP3]
        rightahead[GP4]
        rightback[GP5]
        awake[GP6]
        leftfirst[GP10]
        leftsecond[GP11]
        rightfirst[GP12]
        rightsecond[GP13]
        press[GP15]
        supply[3V3]
        ground[GND]
    end
    leftahead --- ain1[DRV8833 AIN1]
    leftback --- ain2[DRV8833 AIN2]
    rightahead --- bin1[DRV8833 BIN1]
    rightback --- bin2[DRV8833 BIN2]
    awake --- sleep[DRV8833 nSLEEP]
    ain1 -.- left[left motor at AOUT1 and AOUT2]
    bin1 -.- right[right motor at BOUT1 and BOUT2]
    leftfirst --- lefta[A of the left encoder]
    leftsecond --- leftb[B of the left encoder]
    rightfirst --- rightb[B of the right encoder]
    rightsecond --- righta[A of the right encoder]
    press --- button[a button, and through it to GND]
    supply --- vcc[VCC of both encoders]
    ground --- grounds[GND of the battery, the DRV8833 and both encoders]
```

The motors take their power from a battery at VM of the DRV8833, from 2.7 to 10.8 V as your motors need it. The encoders have to run on 3.3 V, since
their outputs go straight into the Pico 2.

A and B of the right encoder change places, since that motor looks the other way.

## 2. Set the numbers of your robot

They stand in `src/body.ves`:

- `wheel` is the diameter of a wheel in millimetres.
- `steps_in_turn` is how many steps an encoder makes in one turn of the wheel. An encoder with 7 pulses gives 28 steps for each turn of the motor, so
  gears of 50 to 1 make 1400.
- `width` is the way from the middle of one wheel to the middle of the other.
- `top_speed` is how many millimetres a second a wheel goes at full power. 43 millimetres and 200 turns a minute make 450.
- `lag` is 0.1 for a small robot. Take 0.2 when its wheels change their speed all the time.

## 3. Put the program on the Pico 2

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/robot/square
```

## 4. Try it on a box first

Set the robot on a box so its wheels hang in the air, and press the button. Both wheels turn forward, and the light on the Pico 2 is on.

When the robot stops by itself, the light blinks five times a second. To read the reason, type:

```bash
build/ves listen
```

- **Two wires of a motor or its encoder:** change the two wires of that motor when its wheel turned backward, and A and B of its encoder when it
  turned forward.
- **Something holds a wheel:** the wheel stood for 0.3 seconds with much power on it. The battery may be empty, or a wire of the encoder loose.

A wheel that turns backward without a stop has both pairs crossed, so change both.

## 5. Let it drive

Set it on the floor with a metre of room to the front and to the right, and press the button. While the robot rests, each press sends it around the
same square again. The square begins where the robot stood when the board got its power, so press RESET after you have carried it away.

- **Its sides are too long or too short:** make `wheel` larger when they are too long, and smaller when they are too short.
- **It turns too far at each corner:** make `width` smaller. Make it larger when the robot turns too little.

The robot sees nothing. It runs into things until a wheel stands, and falls off a table.
