# A web page over a network cable

A Pico 2 has no socket for a network cable. A module with the chip W5500 gives it one, and a browser in your network shows the temperature of
the Pico 2.

Type the commands in the folder `veslang`. This has run on the simulated Pico 2 with a model of the W5500 after its datasheet. Nobody has tried
it on physical boards yet.

## 1. Join the module

The board W5500-EVB-Pico2 by WIZnet has both chips and these wires already. A module needs seven:

```mermaid
flowchart LR
    subgraph pico[Pico 2]
        power[pin 36, 3V3]
        ground[pin 23, GND]
        miso[pin 21, GP16]
        select[pin 22, GP17]
        clock[pin 24, GP18]
        mosi[pin 25, GP19]
        reset[pin 26, GP20]
    end
    subgraph module[W5500]
        module_power[3.3 V]
        module_ground[GND]
        module_miso[MISO]
        module_select[SCS]
        module_clock[SCLK]
        module_mosi[MOSI]
        module_reset[RST]
    end
    power --- module_power
    ground --- module_ground
    miso --- module_miso
    select --- module_select
    clock --- module_clock
    mosi --- module_mosi
    reset --- module_reset
```

Keep the wires short, since the bus runs at 25 MHz. Then plug a network cable from your router into the module.

## 2. Put the program on the Pico 2

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/http/page_over_cable
```

## 3. Open the page

The log says where the page is, such as `the page is at http://192.168.1.42`. This command shows the log:

```bash
cat /dev/ttyACM0
```

## What the log means

- `no W5500 answers`: a wire is wrong, or the module has no power. The board tries again each second.
- `the cable is out`: the module has power and answers, but nothing is at the other end of the network cable.

Each board on one network needs an address of its own. For a second board change `own_card` in `src/main.ves`.
