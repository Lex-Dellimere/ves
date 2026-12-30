# A Raspberry Pi Pico

`board = Pico` in `build.ves` builds a program for the first Pico, whose chip is the RP2040. The [reference](reference.md) tells in section 13.8 what differs on its core. All of this has run in the simulator of `tests/boards/simulator`, which starts a program as the chip's boot ROM does. None of it has run on a physical board yet.

```mermaid
flowchart LR
    build[ves build] --> file[program.uf2]
    file --> drive[the drive RPI-RP2]
    drive --> rom[boot ROM: checks the first 256 bytes]
    rom --> stage[boot stage: sets up the flash]
    stage --> program[your program]
```

## A program on the board

1. Type `ves new blinky Pico` and `cd blinky`.
2. Hold the BOOTSEL button, plug in the USB cable, and let the button go. A drive named `RPI-RP2` appears.
3. Type `ves put`. It builds the program and copies it. The drive goes away, and the green light beside the USB socket blinks. Copying `build/program.uf2` onto the drive by hand does the same.
4. For a program that writes to its log, type `ves run`. It copies the program and shows each line. A board that runs such a program goes into BOOTSEL by itself the next time.

The light stays dark on a Pico W, since it hangs on the radio chip there.

## Regions

```
flash: Region = Region { start = 0x1000_0000, size = 2MiB }
sram: Region = Region { start = 0x2000_0000, size = 256KiB }
```

The memory goes on for 8 KiB behind these 256 KiB, in two parts of 4 KiB. A region of its own can hold them.

## A project for the Pico 2

Change the board and the two regions. Of the 28 examples for the Pico 2, 26 build for the Pico that way. The two others need the source of noise that only the RP2350 has: `examples/crypto/pico2_measure` and `examples/tls/report_over_tls`.

## Faults of the first chips

The print on the chip tells its revision, as RP2-B2 does. The data sheet of the RP2040 lists two errata of the USB port that a program of Ves works around.

- **RP2040-E5.** After a reset of the bus B0 and B1 wait for 800 us in which nothing happens there. Behind a hub with a busy device, such as a serial cable, that time never comes, and the board does not show up. So a program with a log shows the chip a bus at rest, through pin gp15 and for about 0.8 ms. When the program uses gp15 itself, the pin stays with the program. Then give such a board a port of the computer for itself, or start the other device later. B2 needs none of this.
- **RP2040-E15.** On the USB ports of a Raspberry Pi 4 or 400 with older firmware the chip can stop answering, in every revision, until it is reset. So a program sends nothing in the last fifth of each frame of 1 ms. Newer firmware of the Raspberry Pi has the cure as well.

The drive `RPI-RP2` comes from the ROM of the chip and has no cure for the first one. If it does not appear, plug the board into another port.

Both cures have run on the simulated chip, with a busy bus and with a hub that hangs the controller. A physical chip has not tried them yet.

## Looking into a program

- `ves live` reads and changes the values of a running program and holds it, all over the USB cable. An editor speaks with it, as section 25.2 of the reference tells.
- `ves debug` and `ves trace` need a server that holds the core. The one for the simulated Pico is `tests/boards/simulator/gdb_server.lisp`, and no other one has been tried. Sections 25.1 and 25.6 tell how to start it.
