# Measuring on a Pico 2

This program measures how long the crypto functions take on the chip, how good the noise source of the chip is, and
whether the driver for its hash unit works. It writes nothing to flash and can't harm the board.

1. Hold the BOOTSEL button, plug in the USB cable, and let the button go. A drive named `RP2350` appears.
2. Copy `examples/crypto/pico2_measure/measure.uf2` onto it. The drive goes away, and the program waits for a reader.
3. In the folder of the project, type `sbcl --script examples/crypto/pico2_measure/judge.lisp`. It needs SBCL, which
   `sudo apt install sbcl` brings on Debian.
4. Wait about four minutes. The script counts the KiB it has read. The LED blinks when the program is done.
5. The last line says `everything is as it should be`, or asks you to pass on the folder `pico2_results`.

Plug the board in again to run it once more. With `pico2_results/log.txt` behind the command of step 3, the script judges
a kept run without the board.

## The times

Each function runs 1,000 times with the same key and 1,000 times with a new key each time, in mixed order. The
simulator counts these cycles, and the times are for a clock of 150 MHz:

- SHA-256 of 1,024 bytes takes 82,636 cycles, or 0.55 ms. On the hash unit it takes 9,081 cycles, or 0.06 ms.
- ChaCha20-Poly1305 of 1,024 bytes takes 70,214 cycles, or 0.47 ms.
- AES-128-GCM of 1,024 bytes takes 314,893 cycles, or 2.1 ms.
- An X25519 public key takes 1,409,777 cycles, or 9.4 ms.
- An Ed25519 signature with its own check takes 5,512,835 cycles, or 37 ms.

A good result has a `t` between -4.5 and 4.5 in every line. Then the time does not tell the same key from new ones.

The chip may well be slower than the simulator, since the code lies in flash behind a cache, and the simulator does not
count the wait for it. A `largest` above `smallest` comes from the same cache and is harmless while `t` is small.

Run the program once more when a line says `LOOK: the time depends on the key`. If the same function says so again, it
gives something away about its key on this chip, and the library has to change before anybody uses that function there.

## The noise

The program takes over a million bits for each of six settings, with every check of the unit switched off.

- A good result has near 50 percent ones, and one setting with 0.1 bits of entropy a bit or more. The library needs that
  much. It mixes many samples into each seed, so a low number costs time and no safety, as long as the program is told
  the true number.
- An echo near 1 means that bits repeat after that many looks. It is common when the looks come quickly, at distance 25.
- `NOT WHOLE` or `nothing came` means that the unit stopped. Plug the board in again. If it stays, pass the folder
  `pico2_results` on to the crypto work.
- `LOOK: too many` at the starts means that the unit begins in a similar way after each reset. Then the first bits must
  not count.
- The two entropy numbers are the simplest of the ten in NIST SP 800-90B. The files in `pico2_results` can go to the
  full tool.

## The hash unit

The hash unit comes last, so the times and the noise are safe when it fails. The program hashes one message with the
unit and with the software.

- `good: the hash unit gives the same digest as the software` is the good result.
- `LOOK: the hash unit gave no digest or a wrong one` means that the driver has a fault on this chip. Your board is
  fine. Pass the folder `pico2_results` on to the crypto work.
- `LOOK: the board went away before the end` means that the board started anew. The script keeps what it has read until
  then.

## When nothing happens

- When `/dev/ttyACM0 is not there`, do steps 1 and 2 again. `journalctl -k -n 20` prints what the computer said about
  the board.
- When you see `Permission denied`, your user needs the group `dialout`.
- When another device has that name, type `ls /dev/ttyACM*` and put the right one behind the command of step 3.

The program has run on a simulated Pico 2 and on no board. `build/ves examples/crypto/pico2_measure` builds it.
