# A motor that turns at a steady speed

A Pico 2 drives a small brushless motor of the kind that holds a camera still. It measures the motor by itself first, and then turns it five
times a second.

Type the commands in the folder `veslang`. This has run on the simulated Pico 2 with a simulated motor. Nobody has tried it on a physical board
yet.

## 1. Join the parts

You need a motor with a magnet on the end of its shaft, an AS5047P or AS5048A in front of that magnet, a bridge with three inputs and one input
that turns it on (such as a DRV8313), two INA240A2 with resistors of 0.01 ohms in the wires of the first two windings, a switch, and a supply of
12 volts.

```mermaid
flowchart LR
    subgraph pico[Pico 2]
        first[GP2]
        second[GP3]
        third[GP4]
        power[GP6]
        switch[GP7]
        answer[GP16]
        select[GP17]
        clock[GP18]
        order[GP19]
        one[GP26]
        two[GP27]
        three[GP28]
        supply[3V3]
        ground[GND]
    end
    first --- inone[bridge input 1]
    second --- intwo[bridge input 2]
    third --- inthree[bridge input 3]
    power --- enable[bridge enable, and 10 kilohms to GND]
    switch --- closes[switch, whose other side goes to GND]
    answer --- miso[encoder MISO]
    select --- cs[encoder CSn]
    clock --- sck[encoder CLK]
    order --- mosi[encoder MOSI]
    one --- outone[output of the current sensor in wire 1]
    two --- outtwo[output of the current sensor in wire 2]
    three --- divider[between 100 kilohms to 12 V and 10 kilohms to GND]
    supply --- supplies[supply of the encoder and the current sensors]
    ground --- grounds[GND of all parts]
```

The resistor at GP6 keeps the bridge off while the chip starts. Three parts need a few wires more:

- **Each INA240:** join REF1 to 3V3 and REF2 to GND. Then its output rests at 1.65 volts and shows both directions of the current. A current that
  flows into the motor has to raise it. The sensors measure up to 3.3 amperes.
- **The encoder:** at 3.3 volts its pins VDD and VDD3V3 have to be joined. Boards that carry it have a jumper for that, and many come with it set to
  5 volts.
- **A bare DRV8313:** join EN1, EN2 and EN3 to GP6 together, and nSLEEP and nRESET to 3V3. A finished board does that itself.

A load that hangs from the shaft needs a brake, since every fault takes the power away.

## 2. Say what motor it is

Change these in `src/main.ves`:

- `kv` stands on the motor or in its datasheet, in turns a minute for each volt.
- `inductance` is half of what a meter reads between two wires, in henries.
- `torque_limit` is the current that the windings bear for long, in amperes, and `limits.current` is where the power goes away.
- `pickup` is how many turns a second faster the motor gets in a second with one ampere. Half of the right value is close enough.
- `wanted_speed` is in turns a second. 12 volts and a KV of 40 allow about 7.

## 3. Put the program on the Pico 2

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/brushless/camera_motor
```

On an oscilloscope, the pulses of all three inputs begin together every 50 microseconds, and the program measures both currents in the 4 microseconds
before that. The third input runs some nanoseconds behind the first two.

## 4. Let it measure the motor

Take everything off the shaft and put the switch on. The shaft turns slowly one way and back, which takes about seven seconds. Then the light
blinks twice.

Put the switch off and on again. The motor turns, and the light stays on. The program measures the motor again after each start.

While the motor has no power, the light blinks the reason, and again every three seconds:

```mermaid
flowchart LR
    one[1 blink] --- off[the switch is off]
    two[2 blinks] --- on[the switch was on already, so put it off first]
    three[3 blinks] --- supply[the supply is below 9 or above 15 volts]
    four[4 blinks] --- encoder[the encoder does not answer]
    five[5 blinks] --- current[too much current]
    six[6 blinks] --- wires[a winding or a current sensor is not joined as in the picture]
    seven[7 blinks] --- shaft[the shaft is held, or something hangs on it]
```
