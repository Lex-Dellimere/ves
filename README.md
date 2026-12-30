# Ves

Ves is a language I made for writing firmware. It's a personal project, and I decided to release it.

I wanted the compiler to catch my mistakes before they get to the board. If it can't prove that an
index fits or a number stays in range, it won't build. It also works out how much stack you need.

The compiler is written in Ves and builds itself, with no LLVM and no C compiler. It makes code for
x86-64, Arm 64, RISC-V and Thumb.

## Try it

You need Linux on x86-64. `seed/ves` is an older build of the compiler, and it builds the new one:

```bash
./build.sh
```

Then make a project and run it:

```bash
build/ves new hello
build/ves run hello
```

## What it does

There's a bug in this one:

```
reactor Main {
    on start {
        readings: [u16; 4] = [10, 20, 30, 40]

        for i in 0..4 {
            reading = readings[i]
            Log::info("{reading}")
        }

        Linux::exit(0)
    }
}
```

Ranges include both ends, so `0..4` goes one too far. Ves won't build it:

```
error[V0504]: i may be outside the list
at src/main.ves:6
                reading = readings[i]
                                   ^
i can be anything from 0 to 4 after some rounds of the loop on line 5.
readings has 4 items, and the last one is item 3.
help: reading is 0 when i is outside readings
    reading: u16 = when i < length(readings) {
        true -> readings[i]
        false -> 0
    }
```

Change it to `0..3` and it prints all four.

## Before you use it

- I've only run it on Linux, in QEMU and in simulators. It hasn't been on a physical board yet.
- Nobody has audited the crypto or the maths. Don't use them for anything that matters.
- I'm still changing the language, so your code might stop building.
- I used a lot of AI to build this. There are a lot of tests, but you'll probably still find bugs.

## Docs

- [Learn Ves](docs/learn-ves.md) goes through the whole language. Start here.
- [Reference](docs/reference.md) has every rule and error code.
- [Library](docs/library.md) lists what comes with it.
- [Spec](docs/spec.md) explains how the compiler works.
- [Examples](examples) has full projects, and even [a small kernel](examples/kernel).

## Licence

[Apache 2.0](LICENSE). Two bits of the crypto come from BearSSL, and its licence is in
[the notice](stdlib/crypto/NOTICE). `editors/tree-sitter-ves/src/tree_sitter` comes from tree-sitter,
which is under [MIT](editors/tree-sitter-ves/src/tree_sitter/LICENSE).
