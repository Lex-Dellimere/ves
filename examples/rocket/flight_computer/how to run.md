# A flight computer for a rocket

The firmware of a hobby rocket with two parachutes for a Pico 2: it finds the highest point and releases a small parachute there, releases a
large one low above the ground, and keeps a diary of the last 16 flights in flash. It does not steer.

Type the commands in the folder `veslang`. This has flown on the simulated Pico 2 in simulated air. Nobody has tried it on a physical board yet.

**An igniter burns skin and eyes.** Put a small lamp of 6 volts in the place of each one until every step below has gone well. Switch the computer
on only when the rocket stands on its pad and points away from everybody. Follow the rules of your rocket club.

## 1. Join the parts

```mermaid
flowchart LR
    subgraph pico[Pico 2]
        answer[GP16]
        push[GP17]
        clock[GP18]
        order[GP19]
        air[GP20]
        first[GP14]
        second[GP15]
        firsttest[GP26]
        secondtest[GP27]
        arm[GP7]
        sound[GP21]
        supply[3V3]
        five[VSYS]
        ground[GND]
    end
    answer --- outs[SDO of both sensors]
    push --- pushselect[ICM-42688-P CS]
    clock --- clocks[SCLK of both sensors]
    order --- ins[SDI of both sensors]
    air --- airselect[BMP388 CSB]
    first --- gateone[gate of transistor 1]
    second --- gatetwo[gate of transistor 2]
    firsttest --- middleone[middle of divider 1]
    secondtest --- middletwo[middle of divider 2]
    arm --- pole[one half of the switch, and through it to GND]
    sound --- buzzer[a piezo buzzer with its own tone that needs at most 4 mA]
    supply --- supplies[VDD of both sensors]
    five --- battery[battery of the computer, 3.7 volts]
    ground --- grounds[GND of all parts and of both batteries]
```

Each igniter gets its current from a second battery of 7.4 volts, so the computer keeps its supply while one burns:

```mermaid
flowchart LR
    plus[plus of the second battery] --- switch[other half of the switch]
    switch --- igniter[igniter]
    igniter --- drain[drain of an N transistor for 3.3 volts at its gate]
    drain --- source[source, to GND]
    drain --- upper[33 kilohms]
    upper --- middle[middle of the divider, to the pin of the Pico 2]
    middle --- lower[10 kilohms, to GND]
```

- **The switch has two halves.** One tells the computer that it is on, and the other cuts the battery of the igniters. The computer ignores its
  half while the rocket flies, since the motor can shake a contact open. Take a switch that locks or one with a screw, since that contact alone
  can still keep both charges off, and a slide switch moves under many g.
- **The test current** through each igniter is 0.17 mA. The data sheet of your igniter names the current that it surely bears, and that has to be far
  more.
- **A louder buzzer** needs a transistor of its own, since a pin of the Pico 2 gives 4 mA.
- **Each gate needs 10 kilohms to GND**, which keep the transistor off while the chip starts.
- **The bay needs three or four holes** of 3 millimetres to the air, at one height around it and far from the nose. Without them the barometer never
  feels the climb, and a single one feels the wind as height.

Fix the push sensor so that the X printed on it points to the nose. If it has to sit another way, change `placing` in `src/main.ves`: `down` is the
axis that points to the motor, and `forward` any other one.

## 2. Set the numbers of your rocket

Fly your rocket in a simulation first, such as OpenRocket, and write four numbers into `settings` in `src/main.ves`:

- `opening_height`: how many metres above the pad the large parachute opens.
- `falling_speed`: how fast the rocket falls under the small one, in metres a second, rather too fast than too slow.
- `earliest`: milliseconds from the launch in which nothing fires, more than the motor burns.
- `latest`: the time to the highest point in milliseconds, and 2000 more.

## 3. Put the program on the Pico 2

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/rocket/flight_computer
```

## 4. Listen to it

Stand the rocket up, switch it on, and leave it alone for a few seconds. One long tone every three seconds says that it is ready. Short tones say
what is missing:

```mermaid
flowchart LR
    one[1 tone] --- off[the switch is off, or the flash is still being erased]
    two[2 tones] --- push[the push sensor is silent]
    three[3 tones] --- air[the barometer is silent]
    four[4 tones] --- still[the rocket moves]
    five[5 tones] --- upright[it leans by more than 30 degrees]
    six[6 tones] --- igniter[an igniter is broken or not joined]
```

Now test each of these with the lamps. Pull a wire of each sensor, lean the rocket, and unscrew a lamp.

## 5. After the flight

The buzzer tells the greatest height in metres: thousands, hundreds, tens and ones, with ten tones for a 0. Switch the rocket off before you touch
it. A charge that has not fired can still do so while it is on.

Join the USB cable, open the port with a program such as `screen /dev/ttyACM0`, and press any key. The newest flight comes as a table with 20 lines
a second, which a spreadsheet reads. The last two columns say what each charge does: 0 waits, 2 burns, 3 burns for the second time, and 4 is spent.

## What it does when something breaks

- **A sensor that is dead, or repeats one number:** the other one and the clock release the first parachute, at `latest`.
- **A sensor that lies:** it fires nothing alone. Two of the barometer, the push and the clock have to agree.
- **A computer that starts again in the air:** it goes on from what it has kept in memory. It tries a charge that stopped it once more, and never a
  third time.
