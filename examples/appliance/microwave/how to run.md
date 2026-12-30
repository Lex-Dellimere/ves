# A microwave oven

The firmware of a microwave oven for a Pico 2: a keypad, four digits, two switches at the door, the relay of the magnetron, a fan, a lamp and
a buzzer.

Type the commands in the folder `veslang`. This has run on the simulated Pico 2. Nobody has tried it on a physical board yet.

**Try it with LEDs on a desk. Never join it to a magnetron or to the mains.** The capacitor of an oven holds thousands of volts, also hours after
somebody has pulled the plug. In an oven that is sold, the switches of the door also cut the power of the magnetron by themselves, without any
program, and a laboratory tests that.

## 1. Join the parts

```mermaid
flowchart LR
    subgraph pico[Pico 2]
        lines[GP2 to GP5]
        segments[GP6 to GP13]
        columns[GP14 to GP17]
        upper[GP18]
        lower[GP19]
        crossing[GP20]
        relay[GP21]
        buzzer[GP22]
        fan[GP26]
    end
    lines --- cathodes[cathodes of the four digits, from the left]
    lines --- diodes[a BAT85 diode for each line, its ring at the pin] --- rows[rows 1 to 4 of the keypad]
    segments --- resistors[1 kΩ for each segment] --- anodes[segments a to g and the point]
    columns --- keys[columns 1 to 4 of the keypad]
    upper --- first[upper switch, shut to GND]
    lower --- second[lower switch, shut to GND]
    crossing --- generator[100 Hz at 3.3 V]
    relay --- red[an LED with 1 kΩ to GND]
    fan --- green[an LED with 1 kΩ to GND]
    buzzer --- sound[an active buzzer for 3.3 V]
```

The digits have a common cathode. The 100 Hz stand for the mains, which cross zero 100 times a second at 50 hertz. They come from a signal
generator or from a second board, and without them nothing starts.

## 2. Put the program on the Pico 2

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/appliance/microwave
```

## 3. Cook

The keys are those of a common keypad with 16 keys:

```
1 2 3 A      A lowers the power by 20 percent
4 5 6 B      B does nothing
7 8 9 C      C is Stop
* 0 # D      D is Start
```

Type 130 for a minute and a half, and press D. The display counts down, and three tones end it. An open door stops the run at once, and D goes on
with it when the door is shut again.

## When the display says Err

The two switches did not agree for a second, so one of them sticks. The oven keeps that in its flash and stays off, also after a loss of power.
After mending the switch, hold C down while the power comes on.
