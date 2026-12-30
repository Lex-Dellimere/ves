# Tests that need a board

QEMU has no DMA for the STM32F405 and its converter never finishes, so the first four programs run on a
FeatherF405 only. Each prints through the debugger's log.

`uart_last_bytes`: join PB6 to PB11. You should see `all 3 bytes arrived`.

`converter_ring`: you should see `the ring went round 10 times`.

`late_ring_reaction`: you should see `no late reaction sent anything`. The compiler has no check for this
yet, so today it prints `a late reaction sent 16`.

`ring_out_of_reach`: you should see `start` twice or more, with no reset of the chip in between. The program
puts its buffer where the DMA has no access, and the build refuses that with V1005. Before you build it, let
`reaches` in a private copy of `chips/STM32F405/dma.ves` give true for 0x1000_0000.

`pico2_after_a_fault`: for a Pico 2, and the light on the board is enough to judge it. You should see, again and
again:

1. The light changes every half second, for 5 seconds. Then a check fails and the reactor starts again.
2. The light changes every tenth of a second, for 5 seconds. Then the reactor hangs with the light on.
3. The light stays on for 2 seconds. Then the watchdog resets the chip, and the slow blinking begins again.

A light that stays on for 8 seconds means that the watchdog did not reset the chip.
