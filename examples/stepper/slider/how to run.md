# A slide on a rail

A stepper motor moves a slide between two ends of a rail, such as one with a camera, with a Pico 2: it finds its switch, speeds up and slows down
gently, and stops on the wanted step.

Type the commands in the folder `veslang`. This has moved a slide on the simulated Pico 2. Nobody has tried it on a physical board yet.

**Keep your fingers off the belt.** The motor starts by itself as soon as the board has power.

## 1. Join the parts

```mermaid
flowchart LR
    subgraph pico[Pico 2]
        step[GP2]
        direction[GP3]
        off[GP4]
        home[GP7]
        press[GP8]
        supply[3V3]
        ground[GND]
    end
    step --- steps[STEP of the driver]
    direction --- directions[DIR]
    off --- enable[EN, and through 10 kilohms to 3V3]
    home --- switch[a switch that is closed at rest, and through it to GND]
    press --- button[a button, and through it to GND]
    supply --- logic[VDD or VIO of the driver]
    ground --- grounds[GND of the driver and of its supply]
```

The driver needs a supply of its own for the motor, and a few wires that differ from board to board. All of them set 16 microsteps:

- **A4988:** VDD, MS1, MS2 and MS3 go to 3V3. RESET goes to SLEEP beside it, or the motor stands still or jerks.
- **DRV8825:** RESET, SLEEP and M2 go to 3V3, and M0 and M1 stay free. It has FAULT where the A4988 has VDD, which may go to 3V3 as well.
- **TMC2209:** VIO, MS1 and MS2 go to 3V3.

Put a capacitor of 100 microfarads between the two wires of the motor's supply, right at the driver. Long wires make a peak when the supply comes on,
and it can destroy the driver, also at 12 volts.

Turn the little screw of the board to the current of your motor before you join the motor. Pulling the motor off a driver with power can destroy the
driver.

The switch opens when the slide presses it. So a broken wire looks like a pressed switch, and the slide stops.

## 2. Set the numbers of your slide

They stand at the top of `src/main.ves`:

- `belt` says that 3200 steps move the slide by 40,000 micrometres: 200 steps in a turn, 16 microsteps each, and a wheel with 20 teeth on a belt of
  2 millimetres.
- `near_end` and `far_end` are places in micrometres from the switch.
- `fastest` and `gain` are steps a second, and how many more in each second. A motor that hums and stays behind needs less of both.
- `longest` in `search_settings` is more steps than your whole rail has, and `away` as many as surely free the switch.

## 3. Put the program on the Pico 2

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/stepper/slider
```

## 4. Watch it

The slide looks for its switch while the light flickers. It visits the switch twice, the second time slowly, and goes to its near end. The light stays
on then, and each press of the button sends the slide to its other end, also in the middle of a move.

- **It moves away from the switch at the start:** swap the two wires of one winding.
- **The light blinks twice:** nothing pressed the switch on the longest way.
- **It blinks three times:** the switch stays pressed, or its wire is broken.
- **It blinks four times:** the two visits found the switch at two places, as with a wire beside those of the motor.

A stepper motor does not notice when something holds it. Hold the button for two seconds, and the slide visits its switch again. The log says by how
many steps it was off, which `build/ves listen` shows.

A motor that turns without load may lose its place where one with a load does not. Microsteps help there: with whole steps little of its strength is
left.
