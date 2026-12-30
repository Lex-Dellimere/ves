# A drone

The firmware of a drone with four motors for a Pico 2: it hears a radio, holds the angle that the sticks ask for, and lands by itself when the
radio falls silent.

Type the commands in the folder `veslang`. This has flown on the simulated Pico 2 in simulated air. Nobody has tried it on a physical board yet.

**Take the propellers off.** Put them on only after every step below has gone well, and then tie the drone down for its first start. A propeller
cuts to the bone.

## 1. Join the parts

```mermaid
flowchart LR
    subgraph pico[Pico 2]
        left[GP2]
        right[GP3]
        rearleft[GP4]
        rearright[GP5]
        send[GP8]
        hear[GP9]
        answer[GP16]
        select[GP17]
        clock[GP18]
        order[GP19]
        supply[3V3]
        five[VSYS]
        ground[GND]
    end
    left --- one[speed controller front left, motor turns clockwise]
    right --- two[speed controller front right, motor turns the other way]
    rearleft --- three[speed controller rear left, motor turns the other way]
    rearright --- four[speed controller rear right, motor turns clockwise]
    send --- radiohears[receiver RX]
    hear --- radiosays[receiver TX]
    answer --- sdo[ICM-42688-P SDO]
    select --- cs[ICM-42688-P CS]
    clock --- sck[ICM-42688-P SCLK]
    order --- sdi[ICM-42688-P SDI]
    supply --- vdd[ICM-42688-P VDD]
    five --- supplies[5 V from a speed controller or a converter, and to the receiver]
    ground --- grounds[GND of all parts]
```

The directions of the motors are those that you see from above. The receiver speaks CRSF, as ExpressLRS and Crossfire do.

Fix the sensor flat in the middle of the drone, with its chip up and the X that is printed on the board to the front. If it has to sit another
way, say so in `src/main.ves`, such as `Placing::Placing { forward = Y, down = Z }` for one that hangs below the board with its Y to the front.

## 2. Put the program on the Pico 2

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/flight/drone
```

## 3. Set the radio

Channels 1 to 4 are roll, pitch, throttle and yaw, which most radios send in this order. Channel 5 is the switch that lets the motors turn. Set
the receiver so that it sends nothing while the radio is off.

## 4. Start without propellers

Lay the drone down and leave it alone for a second, so the sensor finds its rest. Put the switch off and the throttle down, and then the switch
on. The light on the board stays on and the motors turn slowly.

While the motors stand still, the light blinks the reason, and again every three seconds:

```mermaid
flowchart LR
    one[1 blink] --- off[the switch is off]
    two[2 blinks] --- on[the switch was on already, so put it off first]
    three[3 blinks] --- throttle[the throttle is up]
    four[4 blinks] --- lean[the drone leans by more than 25 degrees]
    five[5 blinks] --- sensor[the sensor does not answer, or the drone moves]
    six[6 blinks] --- radio[no radio]
    seven[7 blinks] --- tipped[the drone has tipped over]
    eight[8 blinks] --- loose[a wire of the sensor is loose, a propeller is out of balance, or a blow hit the drone]
```

Now test each of these, still without propellers:

- Lean the drone to the right by hand. The two motors on the right have to turn faster. If the left ones do, the sensor or the motors are joined
  the wrong way round.
- Lean its nose down. The two motors at the front have to turn faster.
- Turn the radio off with the throttle down. The motors stop within a second.
- Pull a wire of the sensor. The motors stop at once.

## 5. Find the throttle that holds the height

In `src/main.ves`, `hover` is the throttle in thousandths at which your drone neither climbs nor sinks. Read it from the first calm flight and
write it there. Without a radio the drone begins its way down with a tenth less than that, and finds the exact value on the way.

`Hold::usual` fits a drone of about half a kilogram whose motors stand 11 centimetres from its middle. A heavier one needs higher gains, and one
that trembles needs lower ones.
