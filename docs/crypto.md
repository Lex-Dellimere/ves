# The crypto library

`stdlib/crypto` holds hashes, ciphers, signatures, random numbers and the layers firmware builds on them: signed and
measured boot, encrypted drives, sealed files, and frames for networks, cars, drones, sensors and spacecraft. It is
written in Ves alone and needs no heap, no C library and no operating system. Nobody outside the project has audited
it.

## What each kind of firmware needs

```mermaid
flowchart LR
    F[Firmware for] --> A[An oven or another small appliance]
    F --> B[A CPU or its boot stages]
    F --> C[A network card or a switch]
    F --> D[An SSD or another drive]
    F --> E[A Wi-Fi chip such as the ESP32-C6]
    F --> G[A control unit in a car]
    A --> A1[AsconAEAD128, Counters, Replay, BootManifest]
    B --> B1[BootManifest, DICE, LMS, MLDSA]
    C --> C1[MACsec, KeyWrap, Random]
    D --> D1[XTS, KeyWrap, BootManifest]
    E --> E1[X25519, HKDF, Units::ESP32C6AES, OSCORE]
    G --> G1["CMAC with 3 byte tags, MACsec, Counters"]
```

Each of these programs is whole firmware without an operating system. The figures come from `ves report`, and the
stack is the most that the program can use.

- [oven_commands](../examples/crypto/oven_commands) takes sealed commands from a phone and refuses old ones, on a
  Cortex-M4. 4,296 bytes of flash, 814 bytes of stack, and at most 25,615 cycles to check a command, which is 0.15 ms
  at 168 MHz.
- [message_code](../examples/crypto/message_code) checks a code of HMAC-SHA-256. 3,776 bytes of flash and 919 of
  stack.
- [signed_boot](../examples/crypto/signed_boot) is a loader with two slots and an Ed25519 check. 23,336 bytes of flash
  and 3,054 of stack.
- [measured_boot](../examples/crypto/measured_boot) gives a kernel its identity and a certificate, on RISC-V with 64
  bits. 22,152 bytes of flash and 4,814 of stack.
- [sealed_ethernet](../examples/crypto/sealed_ethernet) seals and opens frames for a network card. 11,096 bytes of
  flash and 2,174 of stack.
- [sealed_sectors](../examples/crypto/sealed_sectors) encrypts a drive and erases it. 13,120 bytes of flash and 3,133
  of stack.
- [key_exchange](../examples/crypto/key_exchange) pairs two devices with X25519 on RV32IMAC, the instruction set of
  the ESP32-C6. 11,608 bytes of flash and 1,583 of stack.
- [sealed_message](../examples/crypto/sealed_message) seals readings on a Pico 2 and keeps its numbers in flash.
  17,688 bytes of flash and 1,580 of stack. The functions of the library take 4,760 bytes of that flash.

The limits stand in the code. In `oven_commands` the check of a command says `cycles 65_000` and `stack 512`, and the
build stops when a change goes over one of them. Cycles are proven for a Cortex-M4. The limit holds at 168 MHz, where the
flash makes the core wait. At 16 MHz the check takes 25,438 cycles.

`XTS` encrypts the sectors of a drive with a media key, and `KeyWrap` keeps that key in flash under a key of the
device. Erase every copy of the 72 wrapped bytes, and every sector is lost at once.

`DICE` gives each boot stage secrets that follow from the device secret and from every image before it. Changed
firmware gets another signing key, so a server sees the difference. Data that a `Normal` stage has sealed stays shut
for a `Debug` stage. `enter` takes the stage from its owner and erases it, so code that uses the old secrets doesn't
build.

`MACsec` seals a frame in the buffer that the network unit fills or sends. Leave the room for the header free when you
write the frame:

```mermaid
block-beta
    columns 4
    a["bytes 0 to 11<br/>two addresses"] b["12 to 27<br/>room for the header"]
    c["from 28<br/>type and data"] d["last 16<br/>room for the code"]
```

Change its key before the 2^32 packet numbers run out. A receiver for the new key can stand beside the one for the old
key, and `read_association` tells which of them a frame is for.

What the compiler has no target for yet can't run this library: x86-64 without an operating system, the Xtensa cores
of the older ESP32 chips, AVR, Cortex-M0 and Cortex-R. For the ESP32-C6 the library has the drivers of its units and
the instruction set RV32IMAC, and no board file exists yet.

## Choosing a module

```mermaid
flowchart TD
    A[What do you need?] --> B[Seal messages]
    A --> C[Check who signed something]
    A --> D[Protect a link that has a standard]
    A --> E[Store or start firmware]
    B --> B1[Chip has no AES unit: ChaCha20Poly1305]
    B --> B2[Little flash, or a Cortex-M3: AsconAEAD128]
    B --> B3[A standard asks for AES: CCM or GCM]
    B --> B4[ESP32-C6 with its AES unit: Units::ESP32C6AES]
    C --> C1[Firmware, for 10 years or more: LMS or SLHDSA]
    C --> C2[Messages between devices: Ed25519]
    C --> C3[A partner uses P-256: ECDSA]
    D --> D1[CoAP: OSCORE]
    D --> D2[MAVLink 2: MAVLinkSigning]
    D --> D3[Space frames: SDLSCommands, SDLSTelemetry]
    D --> D4[Ethernet frames: MACsec]
    E --> E1[Start only signed images: BootManifest]
    E --> E2[Images and logs in pieces: SealedFile]
    E --> E4[Sectors that must not grow: XTS]
    E --> E5[Keys in flash: KeyWrap]
    E --> E6[Prove which firmware runs: DICE]
    E --> E3[Hash an image on an RP2350: Units::RP2350SHA]
```

A program uses the modules that stand in `stdlib/crypto` itself. `Crypto::Parts` holds what they are built from, such as
the AES block, ChaCha20 and the curves. Those functions check less, and used alone they protect nothing.

## What the types do for you

- A key belongs to one algorithm and one use. The build refuses a signing key in a cipher.
- A key has one owner. It is erased where that owner's path ends, on every path.
- A `Nonce` value can be used once. `Counters` makes nonces that hold through a power cut, because a higher limit
  is in flash before a number is given out. `Nonces::make_from_protocol` makes one from any bytes, and then the
  protocol has to see to it that no nonce comes twice.
- `sealed` types come only from the check that makes them. `BootManifest::make_start` gives the address of an
  image only for a `Verified`, and only `finish` makes one.
- An opening function changes nothing when the tag is wrong.
- A key for GCM or CMAC holds the size of its tags, and a tag of another size is refused. Never take that size
  from a message. CCM allows several sizes under one key, because IEEE 802.15.4 needs them.
- A public key of P-256 or ML-KEM comes only from the test that it is one.
- A secret can't reach a branch, an index or a division. `declassify` is the one way out, and the build
  report lists every one.

## Units of a chip

Four modules use the crypto units of a chip through their registers.

- `Units::RP2350SHA` hashes 1,024 bytes in 9,081 cycles on the simulated Pico 2. The software takes 82,636. The unit
  can't take back a hash that it has begun, so a hash holds the unit until `stop` gives it back, and a second hash on it
  does not build.
- `Units::RP2350Noise` gives raw bits from the ring oscillator of the RP2350, for `Random` and nothing else.
- `Units::ESP32C6SHA` keeps the state of a hash in the program, so several hashes can share the unit.
- `Units::ESP32C6AES` seals and opens with AES-CCM.

The program places the unit, and the reactor owns it. This one hashes a message in two parts:

```
use Crypto::Units::RP2350SHA

hash_unit: RP2350SHA::SHA at 0x400F_8000

reactor Main {
    owns device: RP2350SHA::SHA = hash_unit

    on start {
        when RP2350SHA::matches_software(device) {
            true -> none
            false -> {
                Log::info("the hash unit does not work")
                ret
            }
        }

        var hasher = RP2350SHA::start(device)
        _ = RP2350SHA::add(hasher, "the first part")
        _ = RP2350SHA::add(hasher, " and the rest")
        digest = RP2350SHA::renew(hasher)
        device = RP2350SHA::stop(hasher)

        when digest {
            Some(_) -> Log::info("hashed")
            Nothing -> Log::info("the unit stalled")
        }
    }
}
```

`start` takes the unit out of `device`, and `stop` puts it back. A block that ends without `stop` puts it back too, or
the build stops with V0702. The hash is a `var`, since each `add` changes it. `renew` gives Nothing when an `add` before
it failed, so the program may drop what `add` says. For a message in one piece, `RP2350SHA::hash(device, message)` does
all of this.

Each function gives Nothing or false when the unit stalls. A unit that answers in time with wrong bits gives a wrong
digest, and only `matches_software` notices that: it compares one result of the unit with the software. Call it in `on
start`, and again before a digest decides something, such as whether a firmware image is accepted. A fault that comes
and goes can still get past it.

This function opens the random source of a Pico 2 from its noise:

```
use Crypto::Noise
use Crypto::Random
use Crypto::Units::RP2350Noise

noise: RP2350Noise::TRNG at 0x400F_0000

open_source(change device: RP2350Noise::TRNG) = Maybe<Random::Source> {
    setting = RP2350Noise::Setting { chain = 0, distance = 25 }
    var listener = RP2350Noise::start(device, setting)
    var collector = Random::listen(Noise::make_bit_limits(1))
    for _ in 1..10_000 {
        is_good = when RP2350Noise::sample(listener) {
            Some(bit) -> Random::gather(collector, bit)
            Nothing -> false
        }

        when is_good {
            true -> none
            false -> ret Nothing
        }

        when Random::open(collector, "board 7") {
            Some(source) -> ret Some(source)
            Nothing -> none
        }
    }

    Nothing
}
```

`make_bit_limits(1)` says that each bit holds a tenth of a bit of entropy, the least that the library allows. Nobody
has measured the oscillator of a Pico 2 with this library yet, so even that is a guess. The program in
[pico2_measure](../examples/crypto/pico2_measure) collects what a measurement needs. A quality holds for one chain and
one distance, on one kind of chip.

Only secure, privileged code may use the units of the RP2350 after a reset. The clocks of the units of the ESP32-C6
run after one. The digital signature unit of the ESP32-C6 uses its AES and SHA units, and its HMAC unit uses the SHA
unit, so a program may not use a driver while one of those works. The chip masks its symmetric ciphers against power
analysis. Its manual does not say whether that covers the hash, and the data sheet of the RP2350 does not mention
power analysis.

The drivers were tested in Espressif's emulator and on a simulated Pico 2. None has run on a chip.

## Rules for using it

The programs in [examples/crypto](../examples/crypto) follow these rules, and a test builds and runs them.

- Give each direction and each purpose a key of its own. Make them with `HKDF::expand` from one root and a
  different label for each. `HKDF::make_root` takes 32 bytes that are already random. Everything else, such as a
  shared secret, goes through `extract`. A key for Ascon seals and opens at most 2^54 bytes in all.
- Take the nonce of a sealed message from `Counters`, and hold a key and its counter in one record with `kept` in its
  `$` block, so that a fault never parts them. Put into `extra` all that must not be swapped: who the message is for,
  what kind it is, and the version of its layout. Use the text only when `open` gave true.
- A seal does not stop somebody from sending a message twice. Take the number from the nonce of an opened message with
  `Nonces::read_number` and ask `Replay::accept`, and do so only after `open`. A reset loses the window, so store the
  highest number before you act on a message that does harm when it comes twice.
- Compare a message code with `is_right`. Comparing bytes with `==` tells an attacker how many were right.
- Check a signature before you read anything in the message. ECDSA has two right signatures for each message, so never
  use a signature as the name of a message. Sign a text that says what it is for, so that a signature for one purpose
  can't serve another.
- `Ed25519::verify` takes S only below the order of the group, and the public key and R only in their canonical bytes.
  It refuses a public key of small order and an R with x = 0. It tests S * B = R + k * A without the cofactor 8.
  `sign` mixes random bytes into the nonce as draft-irtf-cfrg-det-sigs-with-noise-05 does, and verifies each
  signature.
- NSA does not allow HSS and asks for a single LMS tree.
- A public key that came over the link may be an attacker's. Sign it, or compare it with one you know. `X25519::agree`
  and `ECDH::agree` give Nothing for a bad key, and then there is no key to go on with. Put both public keys into the
  label of the derivation.
- A side that signs and listens on MAVLink gives `take_next_from` the later of its clock and `read_newest` of its
  receiver, or its packets are refused once another sender has a clock that is ahead. Everyone can read a signed
  packet.
- `MAVLinkSigning::judge` says why a packet was refused, for the log of the ground station. Do not tell the sender.
  `NotSigned` has no signature or a wrong length. `WrongCode` is false or damaged, or made with another key. `TooLate`
  is more than a minute behind. `Repeated` came before, or is older than one that did. `OlderThanReset` is the first
  packet of a stream after a reset, and no newer than what came before it. `NoRoom` is a 17th stream.
- In a telecommand frame the index and the number take 6 bytes after the frame's own header, then come the data and the
  code. In a telemetry frame the index and the nonce take 14.
- Open `Random` in `on start`. Take the limits of the noise source from measurements on the chip. A good source fails
  the test of equal samples at most once in 2^40 samples, and the test of a window at most once in 2^37 windows. A
  constant or the serial number is no noise.
- A sealed file is whole only when `read_last` gave true. Do not act on earlier chunks before that, unless a part of the
  file is useful alone.
- Copy a manifest to memory that only the boot code can write before the first check. Start an image only with the
  address from `BootManifest`. Store its security version only when `Boot::entry` has accepted that address and the
  image has shown before that it runs. A version stored too early can lock out every image for good.
- Give every build a higher `release`, and install only a release above the one that runs. Raise the security version
  only when older images must never start again, since that also takes away the image to fall back to. An image is
  signed for one load address, so a release for two slots is built and signed once for each slot.
- [signed_boot](../examples/crypto/signed_boot) is a loader with two slots, an image and `sign.lisp`, which signs
  it on your computer with SBCL and OpenSSL 3. An image starts its watchdog first of all, since the loader can't get
  back one that hangs. An image that was tried and never proven starts again only when the other slot has none that
  starts, so one cut can't lose the only image.

## Time and secrets, for each processor

No function branches on a secret or uses one as an address. A test runs each function with different secrets
and compares every instruction address on Thumb, RISC-V and Arm64. A second test compares the address of every load and
store, and the operands of every division, on Thumb and RISC-V. Neither sees a multiply whose own time depends on its
operands, so the time also rests on the processor's multiply.

```mermaid
flowchart LR
    A["SHA-2, SHA-3, HMAC, HKDF, AES, CMAC, CCM, Ascon, ChaCha20"] -->|no multiply on secrets| S[Same time for every secret]
    G[GCM] -->|multiplies with a result of 32 bits| M{Processor}
    M --> M1["Cortex-M3 and M4, SiFive E31, CV32E40P, RISC-V with Zkt"] --> S
    M --> M2[Any other] --> P
    B["Poly1305, X25519, Ed25519, P-256, ML-KEM, ML-DSA"] -->|32 bit multiplies on secrets| P{Processor}
    P --> P1["Cortex-M4, SiFive E31, CV32E40P, RISC-V with Zkt"] --> S
    P --> P2["Cortex-M55 and M85, Arm64 with FEAT_DIT"] -->|start code sets the bit DIT| S
    P --> P3["Cortex-M3, Ibex with the slow multiplier"] --> D[Time depends on secrets]
    P --> P4["Cortex-M0, M0+ and M23"] --> Q[Ask the chip maker]
    P --> P5["Cortex-M7 and M33"] --> N[Not known]
```

The manuals say this about multiplies:

- On a Cortex-M3 a multiply with a result of 32 bits takes 1 cycle. A long multiply takes 3 to 7 and ends early for
  small values (DDI 0337E, table 18.1).
- On a Cortex-M4 every multiply takes 1 cycle (100166, table 3-1).
- On a Cortex-M55 or M85 the bit AIRCR.DIT covers multiplies (DDI 0553B.y, C2.4).
- On Arm64 with FEAT_DIT multiplies are on the list that the bit PSTATE.DIT covers (DDI 0601, DIT).
- On a Cortex-M0, M0+ or M23 a multiply takes 1 or 32 cycles, as the chip maker built it. The manuals do not mention
  operands.
- For the Cortex-M7 and M33 the pages we read give no time for each instruction.
- On RISC-V with Zkt multiplies are on the list with a fixed time.
- On Ibex with the slow multiplier the time depends on the second operand.
- On the SiFive E31 a multiply takes 1 cycle. On the CV32E40P it takes 1 cycle, and 5 for the high half.

On a Cortex-M7 or M33 a choice between two secrets may also take a varying time, since the compiler makes it with an
`IT` block and the manuals give no time for one.

Flash caches, wait states and a second bus master add changes of their own on any chip. The sources are in
`research_notes/Embedded and firmware cryptography/side_channels_and_faults.md`.

An attacker who holds the device can measure its current or its radio waves. No module hides secrets from that.

## After a fault

A fault takes back what the last reaction did to a `var`, although a message that the reaction sent has left already.
Four types keep their state through a fault: `Counters::Counter`, `Replay::Window`, `Replay::Rising` and
`MAVLinkSigning::Receiver`. So no number is given out twice and no packet is taken twice, wherever a program keeps
them.

A reset is another matter, since it clears the memory. Set a counter in `on start`, from the limit in flash:

```
var counter: Counters::Counter

on start {
    counter = when Counters::resume(stored_limit, 64) {
        Some(counter) -> counter
        Nothing -> Counters::start_for_new_key(0, 64)
    }
}
```

Start with `start_for_new_key` only when the flash was never written. A board that has lost its limit needs a new key.
For a protocol that counts time, such as MAVLink, `start_for_new_clock` starts a new key at the time of the clock.

## Secrets in memory

- Keys and states are erased when their owner's path ends. The compiler clears what it copied itself: the registers and
  the stack where a reaction ends, the copy of a `var` that it keeps for a restart after a fault, the slot of a port
  that was read, and what a shorter value leaves of a longer one. A search of the whole memory of a Linux program
  found nothing afterwards. Nor did a search of all registers and memory of two emulated boards, FeatherF405 and
  QemuVirt, after nine functions and after the release of keys in a `var`.
- Inside a reaction a copy can stand on the stack until the reaction ends. A function that waits keeps its secrets in
  its frame while it waits, and an interrupt keeps the registers of the function it stopped until that function returns.
- A buffer that `DMA::stop` gives back still holds its bytes. Write zeros over it when it carried a secret.
- A crash record keeps the registers and may be sent over a link. A fault inside a function that holds a key
  can put part of that key into the record.
- Start code should clear all memory on every reset, since its content survives a warm one.

## Tests

`tests/crypto/all.lisp` runs published vectors on five targets, proofs, instruction paths, the addresses of loads and
stores, secrets left in memory, firmware in QEMU, and boot code with one check taken out.
`tests/crypto/vectors/SOURCES.md` names the source of every vector. A proof means that the compiler found no index or
range that could fail. It does not mean that the arithmetic is right for every input. The vectors and models test
that.

## Known gaps

- Nothing has run on a chip.
- The library checks signatures of LMS, HSS, ML-DSA and SLH-DSA. It can't make them.
- A program can read the value of a `sealed` type, though it can't build or change one. Take keys from
  `X25519::extract_root` or `ECDH::extract` and never from the bytes of a shared secret.
- A CCM nonce of 7 bytes has no room for a number of 8 bytes, so a program makes it with `make_from_protocol`, which
  checks nothing. `Nonces::make_from_name` serves the sizes from 9 to 16.
- With random nonces of 12 bytes a GCM key serves at most 2^32 messages (SP 800-38D, section 8.3). Nonces from
  `Counters` have no such limit.
- A shorter output of SHAKE or Ascon-XOF128 is the start of a longer one for the same message. Put the length into
  the message when a shorter output may not stand for a longer one.
- `XTS` hides a sector and doesn't notice a changed one, since a sector has no room for a tag. Sign or seal what must
  not change, such as firmware. Sectors that are no multiple of 16 bytes are not taken.
- `MACsec` has no key agreement. The standard for it is MKA of IEEE 802.1X, whose messages carry the key as
  `KeyWrap` writes it.
- One skipped instruction in the loop of `Ed25519::verify` can make it accept a wrong signature. Check twice
  where an attacker holds the device, as `BootManifest` does.
- `BootManifest` checks the signature, the rules of the policy and the digest twice, each time from a calculation of
  its own. The program still gives it one policy and one copy of each part of the image, and one skipped instruction
  can spoil those. Where an attacker holds the device, run all checks twice, read the security version and the image
  again for the second run, and jump only when both give the same `Start`. The loader in
  [signed_boot](../examples/crypto/signed_boot) does this.
- No check in a program stops two faults at chosen moments, flash that changes between the check and the start, or an
  open debug port. Start from flash inside the chip and lock the port.
- A key and its negative give the same X25519 and P-256 secret. Put both public keys into the derivation.
