# Ves specification

This document says how the Ves compiler builds and enforces the language that
[reference.md](reference.md) defines. The reference holds wherever two documents disagree.
[learn-ves.md](learn-ves.md) shows each feature in use, and
[conformance.md](../tests/conformance.md) holds the tests a finished compiler passes. Item numbers
from 1 to 77 are explained in section 6 and principles P1 to P10 in section 3, and "reference 5.1"
means section 5.1 of the reference.

Sections 1 to 5 say what the compiler is for and how it is put together. Section 6 goes through the
items one by one. Sections 7 to 12 cover the prover, the IR, errors, the evaluator, the trusted core
and what is left. Section 13 holds notes on the grammar, and section 14 the smaller choices.

## 1. Decisions behind the compiler

Seven decisions shape what the compiler builds. The full reasons are in the section named.

1. **The language of the compiler's own source.** The new language could not express its own
   compiler. Five additions settle that: `depth N` for recursion through a tree, functions on
   `Bounded`, state in records, files and arguments on Linux, and one `when` over the processors
   (section 5.3).
2. **Reserved words that the documents use as names.** Reference 2.2 reserves `within`, `reduce` and
   `frame` everywhere. Every `build.ves` writes the field `within = 1s`, the library has a function
   `reduce`, and the guide and four tests name a value `frame`. They, and `unit`, have a fixed
   meaning in one place only, as `start` has (section 13.1).
3. **The fields of an older journal version.** `migrate from 1` reads `old.limit`, and nothing in
   the source gives the type of `limit` in version 1. The old fields are written inside the
   `migrate` block (item 46).
4. **DMA from memory to a device.** `DMA::start` fills a buffer from a source. A second function
   sends one: `DMA::send(channel, buffer, target, count)` (item 44).
5. **An interrupt with no `gap` at the Timing level.** With no least time between interrupts, one
   line can keep the processor busy for ever, so no deadline figure below it has a bound. The build
   enforces `gap` by keeping the line off until the gap has passed. Timing does not ask for one yet,
   so a deadline below a line with no `gap` has to count as unknown (item 56).
6. **The width of a register access, and flags cleared by another field.** Every device access is 32
   bits wide. On the STM32F405 a read of the USART's data register clears the received flag, which
   the data field says with `consume` and `after` (item 33).
7. **Arrays of any length in the library.** An array type takes only a whole number as its length,
   so `map`, `sum` and `Pool<T, n>` can't be declared in Ves. A small letter name in the length's
   place, declared nowhere, makes the function generic over the length, as `T` does for a type (item
   18).

Each sits behind one function or one table, so a different answer is a small change.

## 2. The claim

`ves report` gives for each function its bytes of code, its worst case stack and its worst case
cycles, and for the program the stack of the schedule and the interrupts, the energy and the checks
left to run time. The build stops when a limit is broken, with the code of that limit.

Each stack figure carries a label:

- **proven**: the sums hold, a second pass added them again from the calls alone, and nothing
  outside the code is counted on.
- **checked**: the figure counts on `depth N` or on the `$` figure of a C function.
- **unknown**: a function calls itself with no `depth`, or code can't be read.

Ranges, rules, rows, modes, linear values, states and information flow are decided by the checker
and the prover. They leave no certificate, so a fault in those parts could let a wrong program
through. Section 11 says what tests them.

## 3. Principles and what enforces them

- **P1, one form per job.** Section 4 lists each job with its form. The parser accepts one spelling
  for each, and `ves fmt` settles the few cases where two spellings mean the same code.
- **P2, no undefined behaviour.** Every IR operation has a result for every operand, a range the
  prover showed, or a fault operation in front of it. The optimiser may use a fact only when the
  prover showed it or a fault test stands before it.
- **P3, no hidden runtime.** The report lists the bytes of the image by function, value, constant
  and module, those the build adds among them, and every release call.
- **P4, write only what the build can't know.** Rules and promises are inferred inside a module and
  required on public items (V0414). Modes are written everywhere, since item 5 leaves them to the
  developer.
- **P5, every `$` entry works.** Each entry has one function in the compiler that carries it out or
  checks it and answers whether it had an effect. The answer no gives V0422.
- **P6, limits add up.** Stack, cycles, bytes and energy are sums over the closed call graph. Loops
  multiply by a bound that comes from a type, a range or a `within` count.
- **P7, labels.** Section 2.
- **P8, words.** The lexer's keyword list is one table, and a test holds it to reference 2.2. `asm`,
  `dma`, `var`, `ref`, `ret` and `extern` are the shorthand that the reference reserves.
- **P9, a first program needs one reactor.** T3901 to T3903 are the first programs a new user sees,
  and the build of each prints no warning.
- **P10, every example builds.** `tests/guide/run.lisp` takes every code block of the documents and
  builds it. Section 14 lists the parts the others wait for.

**Evidence.** Each source stands behind one rule, and the compiler's part in keeping that rule is
this:

- The Elixir and Ruby manuals on optional parentheses: the parser reads a call only with brackets.
- Swift SE-0004, the Go FAQ and CERT EXP30-C: assignment is a statement and has no value.
- Wuffs and SPARK's proof of absence of run time errors: exact ranges and the prover (section 7).
- Coblenz and others, ICSE 2017: a value without `var` is deeply immutable (item 1).
- Daetz and others, ICER 2026, and McCauley and others, SIGCSE 2015: loops for linear work,
  recursion for steps of different sizes (item 18). The search for this spec found the ICER listing
  and not the paper.
- Ada 2022 RM 6.2 and 6.4.1: modes, and the ban on passing one value twice (item 5).
- The SPARK User's Guide on data contracts and ghost state: effects in the report, and item 9.
- SPARK Contract_Cases and the Parnas tables of the Darlington shutdown software: rows that are
  disjoint and complete (item 13).
- Elixir's FunctionClauseError: a missing row stops the build (V0302).
- gofmt: one layout, with no settings.

## 4. One form for each job

- Declare a value: `name: Type = value`. One that changes: `var name: Type = value`.
- Declare a value that exists only for proofs: `ghost var`.
- Name a type: `type Name: base`. Make one for many types or sizes: parameters in angle brackets.
- State what must hold: `?` after the type, the result type or a reactor's members.
- State what a function guarantees: `!` after the result type.
- State how something is built, placed, reached or checked: `$ { }` after it.
- Group related items: `module Name { }` in its own file. Shorten a module's name: `use`.
- Call a function: `f(x)`, with `::` to reach into a module or type.
- Pass a value to read: a plain parameter. To keep a changed copy: `copy`. To change the caller's
  value: `change`. To move it: `take`.
- Branch: `when subject { rows }`. Take a value apart: a pattern.
- Repeat a short expression over a list: a library function with a function argument.
- Repeat a longer body, or one with a `when`: `for`, with `reduce` or `collect` for a value.
- Repeat with steps of different sizes: tail recursion with `decreases`.
- Wait for hardware: `wait condition within N cycles`.
- Keep a result in its own type: `+%`, `-%`, `*%` to wrap and `+|`, `-|`, `*|` to saturate.
- Move a value into another type: nothing when it fits, or `as`, `wrap`, `clamp`, `bits`.
- Mark data from outside: `untrusted`. Accept it: `Layout::view`, or `validate` for a single value.
- Mark a key: `secret`. Let a result out: `declassify`.
- Describe bits in a register, a packet, a descriptor or a page table: `layout`.
- Name an address: `addr`, made by `ref`. Reach raw memory: a function of `Memory` with a `Region`.
- Run an instruction: a function of the target's instruction module. Write several by hand: `asm` in
  a `naked` function. Keep a register free: `reserve`.
- Call C: `extern c`.
- Keep a record through power loss: `journal`.
- Run code on an event or a period: a reaction in a reactor. At once on a hard interrupt: a raw
  interrupt.
- Pass values between reactors: ports joined by `connect`. Share one value: `atomic`.
- Get memory whose size is known at build time: a static value or a `Pool`. At run time: the one
  `Allocator`.
- Test a fact on every build: `check`.
- Declare many similar items: a generator.
- Explain an item: one of the four doc tags. Print while debugging: `Log`.

`ves fmt` picks between equal spellings by these rules and no others:

- A function with no `$` block, a body of one expression and a whole length of 100 columns or less
  is written with `->`. Every other function has braces.
- A loop body of one expression with no `when` that fits its line is a library call. Every other
  loop is a `for`.
- A final `ret` is removed.
- `wrap(a + b, T)` becomes `a +% b` and `clamp(a + b, T)` becomes `a +| b` when `a` has type `T`,
  `T` is not a float, and `b` fits `T` with the same sign. The same holds for `-` and `*`. Reference
  4.4 leaves out the condition on `b`, and without it a program that builds would stop with V0501 or
  V0509.
- A signature or record that passes 100 columns puts one parameter or field on each line, each
  ending in a comma.
- One statement per line and four spaces of indent. Items and statements that span several lines
  have one blank line around them. So have a `ret` and the result of a function, unless they stand
  alone. Items and statements of one line keep one blank line where the source has any. `$` entries
  keep their order.

`ves fmt` turns `wrap` and `clamp` into the operators only where a name with a written type stands
beside them.

## 5. The compiler

### 5.1 Parts

![The steps of the compiler, from build.ves to the program file](compiler.png)

`compiler.uxf` is the source of the picture, for UMLet.

The checker works in one pass: it settles the types of an expression, asks the prover and writes the
IR at once. Generic functions are checked once for each set of types that calls them.

### 5.2 Folders

One idea per file. The folders of `ves/` are:

- `source/`: reading files, the lexer, the syntax tree, the parser, the words.
- `check/`: names, types, ranges, rules, rows, modes, linear values, states, information flow,
  reactors, claims.
- `prove/`: facts, questions and the solver.
- `ir/`: operations, the builder, the verifier.
- `improve/`: inlining, folding, joining, loops, memory.
- `machine/`: registers, liveness and secrets, shared by all processors.
- `x86/`, `thumb/`, `riscv/`, `arm64/`: one folder for each processor family.
- `assembly/`: the tables of instructions and `asm` blocks.
- `constant_time/`: the check that finished code takes no time that depends on a secret.
- `figures/`: stack, bytes, cycles, energy and the report.
- `image/`: layout of regions, ELF, UF2, vector table, startup rows.
- `journals/`: the plan of the flash and the source of each journal's functions.
- `archives/`: functions from C archives.
- `project/`: `build.ves`, the files of a project and the order of a build.
- `diagnostics/`: messages, helps and fixes.
- `kept/`: places and values that the tools read.
- `base/`: wide numbers, floats, text and maps.

`tools/` holds the commands: `command/` for `ves check`, `build` and `report`, `format/`, `show/`,
`explain/`, `new/`, `test/`, `debug/`, `trace/`, `live/` with `ves run`, and `lsp/` for an editor.
Nothing in `ves/` needs `tools/`.

`core/`, `stdlib/`, `targets/`, `chips/` and `boards/` stand beside `ves/`, and the compiler finds them from
the place of its own program file.

### 5.3 The compiler's own source

The compiler is written in Ves. `seed/ves` is a built copy of it, `build.sh` builds the source with
it, and two builds in a row must be equal byte for byte, on x86-64, Arm64 and RISC-V 64.

A compiler asks the language for five things that firmware seldom needs. Each is settled here.

- **Recursion through a tree.** A call that is not a tail call is allowed in a function whose `$`
  block holds `depth N`. The build counts the calls in progress and faults past N, and it counts the
  function's stack N times, so the stack figure is still proven. Without `depth` such a call stops
  with V0804, as T1708 expects.
- **Lists that grow.** `Bounded<T, n>` has the functions `Bounded::append(list, item)`,
  `Bounded::shorten(list, count)` and `Bounded::clear(list)`, and `length(list)` gives its count.
  The compiler's tables are `Bounded` values with a large `n` in zeroed memory. Linux gives a page
  of such memory only when it is first written, so a table costs what it holds.
- **State that many functions share.** The tables are fields of records, and a function takes the
  record it needs with `change`.
- **Files, arguments and exit.** LinuxX86_64 gives `files`, `arguments` and `stderr` beside
  `stdout`, with `Linux::read_file`, `Linux::write_file`, `Linux::argument` and
  `Linux::argument_count`.
- **One of several backends.** A `when` over the target's processor calls the module for it.

## 6. The items

Each item says how the compiler builds the rule, what the reference leaves open, and the codes that
stop the build. A code marked proposed is not in reference 26, and section 9.2 lists it.

### 6.1 Declarations

**Source text.** Reference 2. The lexer reads UTF-8, keeps the line and column of each token, and
stops at a character Ves does not use or a number in the wrong form. The parser ends a statement at
the end of its line unless a round or square bracket or a record's brace is open. The lines of an
`asm` block go to the target's own reader as they stand, since `#` and other marks are ordinary
there. V0101, V0102, V0110 to V0113.

**Item 1, values.** Reference 3. A name declared outside a function becomes an entry with its type,
its value and its claims. The evaluator works out every value outside a function before any code is
made, in the order the values depend on each other, and a circle stops the build (V0217). A fixed
value known at build time has no storage: lowering puts it in as a constant, and only `ref` or a
`region` entry gives it a place in the image. T0307 and T0308 look for its bytes. A local assigned
by a name in scope changes that name, and by a new name makes a local. V0207, V0208, V0209, V0211,
V0212, V0213, V0506.

- A value that holds an `addr` made by `ref`, as `buffer` in the guide does, is known only when the
  image is laid out. The evaluator keeps such an address as a name and an offset, and the image
  writer fills it in.
- A misspelt assignment makes a new local in silence. V0214 stops a local that nothing reads, unless
  its type has a `release`.
- A parameter or bound name may reuse the name of a function, as `sum` in T0426 does. It may not
  reuse a keyword, a value of its module, another name of the same function that is in view, or, by
  reference 13.6, a name from `build.ves` or the chip module.
- `pulses: atomic u32 = 0` has no `var` and changes. An `atomic` value counts as one that changes
  and always has storage.
- The result of an arithmetic operator has a range and no type. So `x = a + b` needs a type written,
  and V0506 covers it. The same holds for the left operand of a shift or of a wrapping operator.

**Item 2, types.** Reference 5. A type is an entry with a base, a rule and claims, and a type built
on another keeps a link to it, so a value is tested against each rule in the chain. The size, the
range and the tag of each type are worked out once. A generic type is built once for each set of
arguments and its name in messages shows them, as `Pair<u8>`. V0303, V0304, V0308, V0309, V0412.

- `Pair { left = 1, right = 2 }` leaves out the type arguments, and the expected type gives them.
- A layout's states belong to the layout, since they are written only after `in`. So `USART` and
  `ADC` can both have `On`.
- A case of another module is written with its module, as `State::Short`, in expressions and in
  patterns.
- A field or case may write its rule inline, as `high: u8 ? 0..9`.
- A record with a rule is tested when it is built and after each assignment to one of its fields.
  Two fields that must change together are changed by building the record again.

**Item 3, functions.** Reference 7. A function is an entry with its parameters, result, rule,
promise, claims and body. A function whose parameters name a type declared nowhere is generic, and
each call makes or finds the copy for its types. T0901 expects two copies of `first_of`. `never` has
no values, so the checker accepts a `never` expression wherever a value goes.

- `split(word: u16) = (u8, u8) -> (word >> 8, wrap(word, u8))` reads as a function type followed by
  an error, because `(u8, u8) -> T` is also a type. A result is never a function, so the parser
  reads a function type only in a parameter.
- A generic name is a single capital letter, so a misspelt type is an error (V0201).
- A result other than `none` that nothing uses stops the build with V0215. Code drops one on purpose
  with `_ = f(x)`.
- `ret` stands alone in a function that gives `none`.

**Item 4, purity.** Reference 7.4. The signature decides. For that to be true a function may name
only its parameters, fixed values, atomic values, types and other functions. One that names an
atomic value is not pure. A function that names a `var` outside it, a placed device or a region
stops the build with V0216. A reactor reaches a `var`, a device or a region through `owns`, so V1503
keeps two reactors from sharing one. Reactions and raw interrupts name atomic values directly.

- `Linux::exit(code)` takes no capability and ends the process, so by its signature it is pure. It
  is built as written, and the checker keeps it out of build time evaluation.
  `Linux::exit(process, code)` with a `Process` capability would remove the exception.
- Taking a value that is not linear has no effect, so a function with such a `take` parameter counts
  as pure.

**Item 5, modes.** Reference 7.1. Each parameter has a mode in its entry, and each argument is
checked against it at the call. The machine part picks registers or an address for a plain parameter
by a rule on size. V0213, V0520 to V0523, V0703.

- Two arguments overlap when one names the other or a part of it, so `f(a.x, a)` with `change` stops
  as `f(a, a)` does. `f(a[i], a[j])` stops unless the prover shows that `i` and `j` differ.
- V0703 for a linear value passed as `copy` stands at the call, as T1112 expects, and the function's
  own copy is not followed any further.
- A function argument that changes a name in its scope counts as a `change` argument of the call it
  is passed to.
- `usart = start_usart(usart, clock)` assigns an `owns` name. It is allowed.

### 6.2 Rules and claims

**Item 6, rules and promises.** Reference 7.2. A rule becomes facts at the places that may rely on
it: a type's rule where a value of the type is read, a function's rule inside its body, a promise
after its call, a reactor's rule at the start of each reaction. It becomes a question at the places
that must make it true. A named rule is a pure function, and the prover reads its body. V0410 to
V0416, V0501, V1505.

- A function with no public entry may leave a rule unwritten. The build finds it from a question
  that fails in the body, when the question speaks only of parameters: an index (V0504), a divisor
  (V0502), the rule of a call (V0410) or the bounds of a region. It becomes a rule of the function,
  and each caller must prove it. A value that may not fit (V0501), an `as` (V0508) and a promise
  (V0411) stop where they stand, as T0402 and T0503 expect.
- A public function with such a rule stops with V0414, as T1210 does.
- An inferred promise is the range of the result, so `nibble_at` in T4001 gives 0..15 to `hex_digit`
  although its type says `u8`.
- Below the Contracts level a promise, a reactor's rule and a rule at a call that are not proven are
  tested at run time. T1209 depends on it. At the Errors level a rule at a call that is not proven
  stops, since it could fault.
- A call the evaluator runs, as `elapsed` inside the guide's `gaps`, tests the rule with the values
  it has. A broken rule stops with V0413.
- A record or a type with a rule that the prover can't show, and that no known value breaks, stops
  at the Errors level with V0417. V0412 covers only values the build sees.

**Item 7, claims.** Reference 8. Each entry name has one record: where it may stand, its arguments,
the function that carries it out, and the function that says whether it had an effect. V0420 to
V0428.

- "Deleting an entry never changes what the program computes" is false for `release`, `overrun`,
  `priority`, `pins`, `output`, `zeroed` and `region noinit`. What holds is narrower: deleting an
  entry never changes the result of a call with the same arguments.
- A reaction takes the same limits as a function: cycles, stack, bytes and energy.
- An entry that nothing carries out stops the build, so `unroll`, `tile`, `kernel` and `phase`
  always do, and `vectorized` does on RISC-V and on Arm64 without Linux.
- `overrun fault` in T2908 stands on a timer reaction whose deadline is shorter than its period, so
  the overrun can't happen. It counts as having an effect, since it says what the reader may rely
  on. So does `little` on a chip that is little endian.
- A reaction with no `priority` is less urgent than every reaction that has one. An interrupt
  reaction with no `overrun` keeps one trigger that arrives while it runs, as the interrupt
  controller does. A timer with none runs once for each period it missed.

**Item 8, ves costs.** It is not built. The command is to build, read the figures of the report and
write them into the `$` block of each function. Functions can be named to limit it to those.
`--accept` replaces figures that grew. It writes through the formatter, so the change is one line
for each figure.

**Item 9, ghost values.** Reference 17. A ghost value exists for the checker and the prover. An
expression that a ghost value reaches may only go into another ghost value, a rule or a check, and
lowering drops all of them. T2909 looks for no bytes.

### 6.3 Calls, modules and function arguments

**Item 10, calls and modules.** Reference 1 and 7.5. The module loader reads `build.ves`, every file
under `src`, the target's chip module and the board module. T0107, T0108 and T0712 stop on a file
that nothing uses. A name is looked up in this order: the block, the parameters, the module,
`build.ves`, the chip module, the library. V0201 to V0206.

- `min` and `max` take a list, as `min([target, settings.limit])`, since Ves has no overloading.
- The processor has one instruction for each width of a checksum. `X86::crc32c` is the 32 bit one,
  and `crc32c_u8`, `crc32c_u16` and `crc32c_u64` stand beside it.
- An array `[T; n]` passes to a parameter `[T; ..m]` when `n` is at most `m`.
- `Memory::read(region, address)`, `read_array(region, address)`, `write(region, address, value)`
  and `fill_after(region, address)` take the region first.

**Item 11, function arguments.** Reference 7.6. A call with a function argument is copied with the
argument put in, before the ranges are worked out, so each copy has its own ranges. Every operation
of the copy keeps the place in the user's file it came from. V0803.

- The parameter of an anonymous function over a range of bare numbers is a `usize` unless the
  function it is passed to gives it a type.
- A `when` block inside a call's brackets ends its lines as usual. The open bracket outside it does
  not join them.

**Item 12, text.** Reference 2.3. A text literal is an array of bytes in the image, shared when two
are equal. A name in braces is worked out by the evaluator and written in decimal. A parameter of
type `text` makes one copy of the function for each length.

### 6.4 Branching and patterns

**Item 13, when.** Reference 10. The checker turns each row into facts about the subject: a tag, a
range, a length, or several of them for a tuple, with the guard as more facts. It asks the prover
whether two rows can both match, and whether some value matches none. The one row made only of bare
names or `_` takes what the others leave, so it is left out of both questions. V0301, V0302.

- Reference 10 counts a guard only "through ranges the build can prove". The guide's `frame_kind`
  has the guards `other != last` and `first != 0x7E`, and the first compares two names. The spec
  counts any guard the prover of section 7 can settle, which accepts everything the reference
  accepts and this block too.
- A guard changes nothing outside itself, does not send, wait or leave, and calls no function that
  does. The checker finds this in the operations of each function, through every call. V0305.

**Item 14, lowering rows.** Rows become a chain of compares. The plan is to choose between that, a
jump table and a table of results in flash by bytes and worst case cycles.

**Item 15, patterns.** Reference 10. One function binds a pattern for rows, assignments, `for` and
anonymous functions. A name bound inside a row carries the facts of the row. `..rest` of an array
binds an array, and `..rest` of a view binds a view that may only be passed on. V0306.

**Item 16, assignments that can fail.** Reference 10. The compiler treats one as a `when` with a
second row that faults. At the Errors level that row must be proven unreachable, or V0306.

**Item 17, library choices.** Reference 6. The three choices are written in Ves in the library and
their case names are reserved. V0308.

### 6.5 Repetition

**Item 18.** Reference 11. A library function over a list is written in Ves with a `for` inside, so
both forms reach the same IR. Every loop has a bound: the length of an array, the most items of a
view, the ends of a range. A tail call with `decreases` becomes a jump, and its bound is the range
of the named parameter where the outer call stands. V0801, V0804.

- The compiler holds these functions as built in.
- `wait` becomes a loop that reads the condition once on each pass, then a counter of cycles, and
  takes the cycles gone by off the limit. It gives `Late` at the first look after the limit, so it
  lasts at most one pass longer. Each pass takes off at least one, so a counter that stands still
  can't make a wait endless.
- `max` and `min` of an empty list have no result. Their parameter carries `? length(list) > 0`.
- The type of a `reduce` total is the first of these that is known: the type of the place the result
  goes to, the type of the first value, the result type of a function called in the body, the type
  of the other operand in the body. The `0` in T2806 takes its type from `wanted ^ got`.

### 6.6 Numbers

**Items 19 and 20, integers and exact ranges.** Reference 4. The checker keeps a range for each
value and facts between values (section 7). Arithmetic is done in the narrowest width that holds the
range, and lowering picks it. A quotient, a remainder and a product have ranges from their operands.
V0501, V0502.

- A range that may need more than 64 bits stops the build with V0501, and the message offers `*%`
  and `*|`.
- The six wrapping and saturating operators are one function with a table: the range of the left
  operand's type, the operation, and what to do at the ends. V0509 stops mixed signs and floats.

**Item 21, shifts.** Reference 4.2. `<<` lowers to a shift in the left operand's width and drops the
bits that leave it. The guide's `crc8_entry` depends on that. A left operand with no type must fit
the type it goes to, or V0501. V0503.

**Item 22, indexes.** Reference 4.2. An index not proven in range has a compare and a fault in front
of it, and at the Errors level it stops the build. The proof compares the interval of the index with
the length first and asks the linear facts only where that does not settle it. V0504.

**Item 23, order of operators.** Reference 4.5. The parser keeps the brackets of the source in the
tree, so it can tell `(flags & 0x80) != 0` from the form without them. V0110, V0505.

**Item 24, fractions, fixed and float.** Reference 4. A fraction or fixed value is an integer with a
scale, and the evaluator and every target give the same bits. A `clamp` rounds to nearest, ties to
even, as `as` does. A float range is an interval whose ends are rounded outward, and it never holds
NaN or infinity. An operation that could give either is one whose result may not fit, so it stops
with V0501 or V0502 and needs `clamp`. A comparison never meets NaN. Where a chip has no unit for a
float type, the compiler calls the library modules `Float` and `Float64`, which give the same bits,
and the report lists their functions.

**Item 25, conversions.** Reference 4.3. A conversion is needed only where the prover can't show a
fit. V0501, V0508.

- `wrap(x, T)` with a range rule on `T` wraps around the rule, as `+%` does in T0419. Otherwise
  `wrap(a + b, Percent)` and `a +% b` would differ, and the rewrite of `ves fmt` would change a
  program.

**Item 26, units, frames and freshness.** Reference 5.5. A unit is a list of exponents in one fixed
order, so `m per s` times `s` gives `m`, and equal units have one number. A frame is a mark, and no
operation turns one into another. The age of a value starts at the reaction that read it from
outside, or at the trigger for a value an input port gives. A `fresh` parameter asks that the age at
the end of the reaction that uses it is within the limit. A value kept in the state of a reactor
counts as too old, whatever its period, since nothing works out how long it has been kept. All marks
are dropped at lowering. V0610, V0611, V0620.

**Item 27, arrays and views.** Reference 5. A view is an address and a count in registers. V0806
stops one that a name, field, case, tuple or list would hold, or that a function would return.

### 6.7 Information flow

**Item 28, untrusted.** Reference 16. Every value carries a mark, and an operation's result has the
marks of its operands. `Layout::view` copies, then tests, then gives a value with no mark. The
copy goes into the caller's frame, so DMA can't reach it. `validate` takes the mark away. V1101,
V1103, V1104, and V1105 for an untrusted value used as an address.

- A value of a type fits that type whether it is trusted or not, since the prover relies on the
  type. So bits are tested where they come in. `Memory::read` and its kin copy the bytes once, test
  the copy and fault with V0906. A register field is tested after its load and faults with V0412.
- Bits that reach a list with no single place to test them stop the build with V0412 when the item's
  type does not take every pattern of bits: a `dma` buffer, a view of raw memory and a value in
  noinit. A choice whose cases carry values stops there too.

**Item 29, secret.** Reference 16. The same marks follow a secret through the IR into the registers
and slots of the machine code. A check after the last optimisation reads the machine code of each
function that touches a secret, against the target's list of instructions whose time does not depend
on their data. V1102.

- `/` and `%` on a secret stop the build on a core whose divider takes a varying time, such as the
  Cortex-M4.
- A secret in the text of a `Log` call stops the build with V1106, and one that goes where a plain
  value is asked for with V1102.

### 6.8 Faults

**Item 30.** Reference 12. A fault is one IR operation with the number of its place. In a reaction
it jumps to the reactor's restart code. In a raw interrupt it runs the project's policy. The table
of places goes into the debug data, and flash holds only the number.

- A register write that already happened stays.
- The faults a reaction can still have at each level: below Errors, any. At Errors, a promise and a
  reactor's rule. At every level, the checks on raw memory, `depth N`, pools, DMA and a full input,
  and a hardware fault. The report lists each check.

### 6.9 Hardware

**Item 31, layouts.** Reference 13.1. A layout is a list of fields with bit positions, widths,
order, access and the links `after`, `length` and `checksum`. The checker sorts the fields and looks
for overlap once for reads and once for writes, and tests that each link names a field of the right
kind. V0901, V0907, V0908, V0910.

- A write takes the bits of its value as they are, so the value must fit the width of the field, or
  V0501. A bit too many would change the field beside it.

- The field that counts an array takes no more than the array has room for, or V0501.
- `big` turns one number, so it stops on a list whose items have more than one byte. V0510.
- A choice field of a device register reads as `untrusted` unless every pattern of its width is a
  case. `PinMode` has four cases in two bits, so it reads as it is. In a packet, `Layout::view`
  tests that the bits are a case.
- `crc8` uses the polynomial 0x07 and the first value 0, as the guide's `crc8_table` does. A
  function of the program may stand in its place.
- A field split into cases on a tag is open.

**Item 32, states.** Reference 13.3. The checker keeps the known value of each field that a state's
rule names, from writes and from states in signatures. A call with `change` that says no state
forgets them. The first values are the reset values in the chip module, which SVD files carry. The
state at the end of `on start` is the state at the start of every other reaction, and each of those
must leave it so. V0905.

**Item 33, register access.** Reference 13.2. A read of a field is one load of its word. A write of
a field that fills its word is one store. A write of a field that shares its word is one load, a
change of its bits and one store, with zeros in every `acknowledge` field so that none is cleared by
accident. Each access is marked as a device access, and no later pass may drop, join, split or move
it. V0902, V0903.

- A shared word that holds a `consume` field would be cleared by that load, and a `write` field
  can't be loaded. Writing a field of such a word stops the build with V0914.
- A device access is always 32 bits wide, whatever the width of its field.
- On the STM32F405 a read of the USART's data register clears the received flag, and a read of the
  status register and then of the data register clears the overrun flag. The layout says it with
  `consume` and `after status.received or status.overrun` on the data field.

**Item 34, placement.** Reference 13.4. A placement is a capability with an address, tested against
the target's device map. A name moves a capability out of the chip module once, so `usart3` can't be
owned after `Board::console` names it. No chip module holds errata by silicon revision yet, so
`silicon` stops the build. V0906, V0909.

**Item 35, addresses.** Reference 13.5. `addr` is a type with no arithmetic. A `Memory` function
asks that the address and size lie inside its region. Where the build knows both it answers.
Otherwise the test stays in the program, at every proof level. V0906.

- A function that wants the test at its caller writes `? Memory::holds(storage, body, size, align)`.
- `Memory::read_bytes(region, address, size)` gives an array, so `size` must be known at build time.
- The guide's `MMU::map(tables, 0xFFFF_8000_0000_0000, ...)` passes an address outside every region.
  V0906 does not apply to a parameter of `MMU::map` that names a virtual address.

**Item 36, chips and boards.** Reference 13.6. A chip module is written by hand. `ves import`, which
is not built, is to read the SVD file and a naming table and write one. The build keeps a list of
the devices a program reaches, and startup turns on their clocks, sets their pins and enables their
lines. The report lists each write. `ves export`, which is not built, is to walk a layout's fields
and write one decoder file for each host language, from the same record `Layout::view` uses.

- SVD files leave out which DMA stream and channel serves which device. `dma1_stream1` with
  `ref usart3.data` is right and `dma1_stream2` is not. The naming table must carry the map, and a
  wrong pair stops the build with V1004.
- Two reactors on the same bus both need `apb1_clock`, and V1503 lets only one own it. A clock is
  read by `Clock::hertz` and never written, so the spec proposes that `owns` of a clock is shared.
  That is not built.
- Nothing names the `Core`, `IOPorts` or `DRAMController` value a reactor would own. The spec uses
  `main_core`, `io_ports` and `dram_controller` from the target. Tests and examples have parameters
  called `core`, so the target can't use that name.
- The build clears the pending bit of a pin's interrupt before the reaction runs, and after turning
  on a device's clock it reads the clock register back before it touches the device. ST's errata
  sheet for the chip asks for that delay.
- A core target such as `CortexM4` has no clock rate, so its `Project` gives one, as
  `clock = 16_000_000`.
- `ves import` must give the same file for the STM32F405 as the one written by hand.

**Item 37, instructions.** Reference 19. Each instruction module is a table: name, parameters,
result with its range, encoding, effect, capability, flags for privilege and data independent time,
and its meaning as a Ves function the evaluator can run. V1202, V1203.

- An instruction in an `asm` block that writes a register `touches` does not name stops the build
  with V1204. The table of instructions says which registers each one writes.
- An `asm` block lists the registers it touches, and `memory` where it changes any.
- The intermediate code of a naked function holds one operation for each function its block names,
  so the passes that follow calls, such as the search for faults and for secrets, see them.
- The table of each processor says of each instruction whether the processor can run on past it. An
  instruction that runs on into data or past the end stops the build with V1202.

**Item 38, reserved registers.** Reference 19. The allocator leaves a reserved register out. Only
registers that a call keeps can be reserved. A C import beside a reserve stops the build, since
nothing reads the machine code of the library yet. The calling convention of each target is a table
in the target library: argument registers, result registers and the registers a call keeps. V1201.

### 6.10 Memory

**Item 39, pools and the allocator.** Reference 14.1. A pool is an array and a bit for each item.
The allocator keeps a list of free blocks inside its region, takes the first that fits and joins
neighbours. Its worst case cycles come from the most blocks it can hold.

- `frames: Pool<Frame, 8> = Pool()` outside a reactor is a fixed value, so nothing can take from it.
  A pool belongs in a `var`.

**Item 40, linear values.** Reference 14.2. The checker follows each linear value along every path:
held, moved, given back. At the end of a path it adds the `release` call or stops. V0701 to V0703.

- Reference 14.2 says "Frames" are linear and defines no such type. A value of any `dma [T; n]` type
  is linear.
- A `DMAToken` is linear, so a buffer can't be lost with it.
- Only the module that declares a linear type builds a value of it, unless the type says `open`.
  V0218.
- `exchange(place, next)` and `Bounded::take_last` are the two ways out of a list.
- A name with a written type and the first value of a total take their value, as a name without a
  type does. A buffer, a pin, a channel and a region are held as a number and follow the same rule.

**Item 41, handles.** Reference 14.2. `Buffer` needs nothing beyond records, rules and regions.

**Item 42, stacks.** Reference 14.3. `Stack::carve` outside a function runs in the image writer,
which gives it a place. Inside `on start` it takes memory from an owned region at run time. The size
of a `Stack` parameter is not known, so the function that `CPU::on_stack` runs must fit on the
smallest stack the program carves. V0424.

**Item 43, virtual memory.** Reference 14.4. `MMU::map` checks the entry layout against the target
and gives a region whose addresses are virtual. No target named in the reference has an MMU that a
bare program can use, so this waits for a bare x86-64 or Cortex-A target.

**Item 44, DMA.** Reference 15. A token holds the channel, the buffer and the count. Starting one
needs the buffer by `take`. V1001 to V1003.

- `DMA::send` sends a buffer to a device (section 1).
- A device asks for a transfer only when its own DMA bit is set. For the USART that is bit 6 of the
  register at byte 20. The map of streams in the chip module names that bit, and `DMA::start`,
  `DMA::send` and `DMA::circular` set it.
- The build answers whether a stream serves a device where it knows both. V1004 and V1005 stay in
  the program otherwise. V1006 and V1007 always do.
- `console_ring: Ring $ { zeroed }` has no `var`, and DMA writes it. Item 1 calls a value without
  `var` deeply immutable. The guide's block, T2704 and T3903 build as written, since only a token
  can reach the bytes. The spec asks whether they should say `var`.

**Item 45, regions.** Reference 24. A region is a start, a size and what the build placed in it. No
target has DRAM, so `phase` stops every build with V0422.

- A reactor that owns `sram` or `flash` could write over the program. The capability covers the part
  of the region the build left free. The linker writes a table of the start and end of everything it
  placed, and `Memory` functions test against that table and the stack.
- Each RAM region that holds something gives the startup code one row of four addresses: where its
  bytes lie in flash, where they go, where the zeros begin and where they end. `noinit` gives none.
  A function in such a region is one more row. A call from one region to another goes through a stub
  of 8 bytes in the region of the caller.
- The chip module says with `MemoryMap::runs_code` and `MemoryMap::takes_stores` what each address
  can do.

**Item 46, journals.** Reference 18. The build gives all journals of a region the same erase sectors
at its end. A record holds the journal, its version, the fields and a CRC, and then a seal, written
after all before it is done. A commit writes the next free place. When the sector is full,
`Journal::prepare` or `recover` copies the last record of each journal into an erased sector and
seals the copies. Until that seal is whole the old sector decides. V0429, V1801 to V1805.

- A record holds a number made from the names, types, ranges and rules of its fields, so a change of
  a field with no new version is found.
- The lifetime comes from the period, the size of a record and the erase cycles of the flash.
- When the last record is one that this program can't read, `recover` gives an earlier value. A copy
  of that record then takes this value along in a record of its own, which never counts as the last.
  The copy keeps the size of its place, also where the places of this program are smaller.
- A commit leaves two places for each journal free, which a start after a loss of power may need.
- A sector with generation 0x00FF_FFFF is erased no more, so `prepare` gives `Worn` and a commit
  `Full` from then on. The lifetime counts no more erases than that.
- `longest_erase` in the module `Flash` of a chip is compared with the period of the watchdog.
- The brownout margin is the energy left when the supply falls to the level that stops the chip. The
  build does not compare it with the energy of a write yet.
- The fields of an older version stand inside the block:

```
migrate from 1 {
    old limit: u8
    limit = clamp(old.limit * 40, Speed)
}
```

**Item 47, stack use.** Reference 14.3. Each function's frame size comes from the machine part. For
each priority level the build takes the deepest path of any reaction at that level. The worst case
is the sum of those paths over the levels, plus one interrupt frame for each level that can
interrupt another. A second pass adds the sums again from the calls. On a chip the stack lies at the
start of its region and grows away from the values, so running over it leaves the memory. V0424,
V1602.

### 6.11 Concurrency

**Item 48, reactors.** Reference 17. A reactor becomes a record of its state, a function for each
reaction, and its row in the schedule. V0207, V0209, V0212, V1501, V1503, V1504, V1506.

- One output may feed several inputs. Two outputs may not feed one input, since the order would
  depend on timing (V1507).
- The guide's `Console` sends 32 bytes in one reaction. The build knows from the loop bounds the
  most values a reaction can send, and each input has room for that many. Its reaction runs once for
  each, in order. A sender that runs again before they are used up is an overrun.
- `on start` of each reactor runs in the order of the entry file.

**Item 49, the schedule.** Reference 17. Each priority level has one interrupt that runs the ready
reactions of that level, as RTIC does.

- A timer interrupt steps at the greatest common divisor of the periods and keeps one counter for
  each period. No table of a whole cycle is stored, since its length can grow without limit.
- An interrupt reaction runs from its own line at its priority.
- A value sent to a port marks the receiving reaction ready when the sender commits. A `dma`
  reaction is made ready by the stream's half and full interrupts.
- Reactions ready at the same logical time run by priority, then in the order of reactors, then in
  the order of the source.
- Reactions of one reactor never overlap. While one runs, the level is raised to the most urgent
  level among them. Shared atomic values use the same ceiling rule where the processor has no atomic
  instruction.
- Response times are the sums of the reaction, everything more urgent that can arrive during it, and
  the longest stretch at a raised level. V0427.

**Item 50, commit and restart.** Reference 12 and 17. A reaction works on a copy of the variables it
writes and copies them back at its end, then sends. A fault drops the copy and does this in order:
abort the reactor's DMA, take back its tokens and frames, bring its output pins to their levels,
reset its devices, count the fault, run `on start`. The `var` values keep what the last commit left,
as T1901 expects.

- `start_usart` takes a `USART in Off`, and after a fault the device is in On. So the reset is
  needed, and the chip module must carry the reset bit of each device beside its clock bit. Some
  bits are shared: on the STM32F405 one resets a whole GPIO port, and one a whole DMA controller. A
  device with a shared bit gets the reset values of its own registers written back.
- The build keeps the times of the last `limit` faults of each reactor, and `limit` is at most 1024
  (V1605). When the oldest lies inside `within`, the policy of `then` runs. A reset of the board
  forgets them.
- A type with `kept` in its `$` block has no copy, so its values stay after a fault. V0220.
- The build leaves the copy out when no fault can follow the first write (item 30).
- A linear value that a fault would bring back or lose, and an atomic value that a fault would leave
  set, stop the build with V1515.

**Item 51, raw interrupts.** Reference 17. V1502.

- A raw interrupt touches atomic values and `Log`. The `owns` and `output` lines of a reactor stop
  the build at the top of its body, since nothing carries them out.
- An atomic value that is read and then written, with a chance of another change between the two,
  stops the build with V1513. So does a write in a later run that rests on the old number.
- A number made from two atomic values that one more urgent run changes together warns with V1516.
- `atomic` takes the types the processor can read and write in one instruction.

**Item 52, watchdog, cores and foreign rtos.** Reference 17 and 24. The build feeds the watchdog
from a reaction of its own that reads one flag for each required reactor. A port between cores is a
ring with one writer and one reader, whose two counters are atomic. With nothing ready the processor
sleeps in the deepest mode that keeps every owned device running, from a table in the chip module.

- A reactor with no periodic reaction, such as `Link` in the guide, may never run in a quiet period,
  and the watchdog would reset the board. The build stops when a required reactor has no `on every`
  (V1606).
- The grammar of `foreign rtos` is open.

### 6.12 Speed

**Item 53, loops and kernels.** Reference 8 and 20. The vectorizer works on the IR of a `for` with a
known step and no fault inside, and gives the operation that stopped it in V0421. A kernel's build
has three parts: code for the GPU, the copies in and out, and the start and wait on the device.
V1401.

- x86-64 has vector loops of 128, 256 or 512 bits, as `lanes` in `build.ves` says, and Arm64 under
  Linux has loops of 128 bits. Cortex-M4, M7 and M33 have loops of 32 bits, with the DSP instructions
  that work on 4 bytes or 2 halves of a register. T1506 builds there: its sum of 64 `u16` values
  takes 385 cycles, and 722 without them.
- `usable_bytes` in the guide has `vectorized` over `u64` values and `cycles 400` for 128 entries,
  which leaves about three cycles for each entry. The Cortex-M4 can do neither.

**Item 54, lowering rules.** Each backend chooses its instructions in Ves code. The plan is to write
each choice as a pair of IR patterns with a condition that an offline tool proves.

**Item 55, the backend.** There are five: x86-64, Thumb for the Cortex-M4, M7 and M33, small Thumb
for the Cortex-M0 and M0+, RISC-V with 32 and 64 bits, and Arm64. Each reads the same IR and shares
the allocation of registers. Size or speed for one function has no
entry in reference 8.

### 6.13 Limits, proofs and tests

**Item 56, limits.** Reference 21.4. The STM32F405 has a table with the worst case cycles of each
instruction and the wait states of its flash. The chip module names its core in `cortex`, and a core
with no table, such as the Cortex-M33 of the RP2350, stops a limit on cycles with V0420. So does
`target = CortexM4` with no `costs`, since nothing names the chip. Energy is cycles times the power
of the state the core is in, plus a figure for each device access, from the board's energy file.
V0420, V0424 to V0428.

- `gap` is enforced. After an interrupt reaction starts, its line stays off until the gap has
  passed, so the bound does not rest on the outside world. Timing does not ask for a `gap`.
- A deadline counts from the trigger of a reaction to its end. The bound adds the reaction, every
  reaction and interrupt that can run in that time, the interrupt of the clock, the longest stretch
  in which interrupts are held and the start of the program. A line as urgent as the reaction or
  more urgent has no bound without a `gap`, and neither has a program that writes its flash. V0427.

**Item 57, checks.** Reference 21.3. A `check for every` over 1,048,576 combinations or fewer tries
them all. A larger one takes 100,000: the ends of each range in every mix of the names first, then
samples from one fixed seed. The numbers sit in one file. V1703.

**Item 58, proof levels.** Reference 21.4. A question that stays open stops the build with its own
code when the level needs it answered. V1604 is for a level the target can't reach, as Timing on
LinuxX86_64.

**Item 59, build time evaluation.** Reference 21.1. The evaluator runs the IR with the target's
widths. Each value outside a function has a fuel limit of 200,000,000 operations. V0211, V1702,
V1704, V1705.

- A call of a `consteval` function becomes a fixed value of the image, and equal calls share it.
- A `consteval` function stops with V1705 when its operations, or those of a function it calls, hold
  a system call, an access of raw memory, a device or an atomic value, or an instruction with no
  `meaning`. A trace call, such as `Log::info`, does nothing at build time.

**Item 60, generators.** Reference 21.2. Types and functions that no generator declares are settled
first. Then each generator call runs in the evaluator, its expansion is written to `build/gen` as
Ves text and read again by the parser, so the file on disk is what was built. The names it declares
are arguments of the call, so other code can use them before the expansion exists. V1701.

**Item 61, signed bounds.** Not built. The image writer is to put the bounds in the protected TLV
area of an MCUboot image or in a SUIT parameter, inside the signed part. The Ves bootloader is to
compare them with the limits of its own `build.ves` and refuse a larger image.
`Image { signed = true }` names no key. The spec proposes a field `key` that holds the path of the
public key, with the private key given to `ves build` from outside the project.

### 6.14 Firmware support and C

**Item 62, logs.** Reference 25. A `Log` call writes its text and its values in decimal, on Linux to
standard error and on a chip through the module `LogPort`, which semihosting, a UART or USB can
carry. The planned form gives each call a number, keeps the text in a section of the ELF file that
the image leaves out, and sends the number and the raw bytes.

**Item 63, crash records.** Reference 12. A record has a fixed layout in the last 64 bytes of
`noinit` with a CRC. It holds no general register, since one could hold part of a key.
`Crashlog::send` takes a port that is in the state On.

**Item 64, bootloaders.** Reference 24. Startup is made from `build.ves`: vector table, clocks,
pins, first values, zeroed memory, `on start`. `Boot::entry` and `Boot::jump` start another image,
and `Crypto::BootManifest` checks a signed description of one. The slots for two images and the
choice between them are not built.

**Item 65, C.** Reference 22. `ves/archives` reads the archives, on x86-64 and Thumb, and each
section that a called function reaches becomes a value of the image. The numbers in an archive are
untrusted: each one is checked before it is used, and a wrong one stops the build with V0807. A
record passed to C is laid out by the target's C rules, with the padding written out by `ves show
layout`. The build is to open an MPU region for the C code, its stack and the buffers lent to that
call, and close it after. No parameter of a C function may be a capability. V0802, V0805, V0807,
V1201.

- A C import gives a stack figure and no cycles. At the Timing level a reaction that reaches a C
  function has no bound, so the spec proposes `cycles N` beside `stack N`.
- The field is `unprotected = [vendor_crc]`.

### 6.15 The project file and the commands

**Item 66, build.ves.** Reference 24. V0210, V1601 to V1605.

- `Project` has fields that may be left out, and reference 5.2 stops a record with a field missing.
  Its `regions` and `reactors` hold lists of any length, which no field type allows. So `Project`,
  `Image`, `Watchdog` and `CoreAssignment` are built in, with their own table of required fields for
  each kind of target.
- A field that nothing carries out stops the build with V1605: `silicon`, a format other than `ELF`,
  `signed = true` and a core other than 0.
- An MCUboot image begins with its header, where the chip reads its vector table after a reset. Such
  an image runs only behind a bootloader, and nothing says where the bootloader lies.
- `public` on an item of the entry file has nothing to leave. It counts as having an effect, since
  three blocks of the guide write it.
- `ELF` is the only format a project may name. The build writes a UF2 file beside it for a chip
  whose module names a family. The ESP32-C6 needs a format of its own.

**Item 67, commands.** Reference 25. Every command prints plain text, and `ves report` and
`ves value` also JSON. Two builds of one source give equal files: nothing in an image depends on
time, path or the order of a hash.

**Item 68, ves show.** Reference 25 and section 8. The command has five forms: `ir` prints the IR of
a function, `ast` its tree, `rows` the tests of each row, `stack` the deepest way down and `layout`
where each field lies. The machine code is not printed.

**Item 69, debugging.** Reference 25.1 and 25.2. `tools/debug` holds a program of this computer
through ptrace, and `ves debug` and `ves live` share it. A build with `keeps_values` leaves out the
optimizer, gives every name a fixed place in the frame and writes the section `.ves.debug` with the
files, types, values, functions, names, lines and statements. A step sets a trap on the first
address of each statement of the function, and on the return address. For a board in QEMU the same
engine speaks the protocol of GDB over a socket, and for a Pico 2 with the server that the person
names. That was tried with the simulated Pico 2 only. A watched value is read from the memory of the
running program, and from an emulator in a short hold. A new value goes in between two reactions,
and so does a new build: `tools/debug/data/carrying.ves` copies the values of the reactors from the old
program to the new one. On the USB cable of a Pico 2 the program answers by itself:
`targets/FollowingRP2/host_link.ves` runs in the interrupt of the port, reads and changes memory
for the host and holds the program there. Its requests stand between the lines of the log, each
behind the byte 2 with a sum at its end.

**Items 70 and 71, traces and replay.** Reference 25.5. `tools/trace` holds the program at each of
its system calls through ptrace. A Ves program on Linux has no shared library and does not read the
clock page of the kernel, so these calls are all that it learns from outside. `ves trace` writes
their answers as text. `ves replay` skips the call and puts the answer of the trace in its place.
The engine of `ves debug` runs on the same calls, so a replay stops at lines too. A program for a
board has no trace, and `ves test` does not run reactors from one.

**Items 72 and 73, errors and the editor.** Section 9. The LSP runs the same front end and checker
on each change, and reads generated code from `build/gen`.

**Item 74, the report.** Reference 25. The report is one record written by the build. `ves report`
and the language service read it.

**Item 75, names.** Reference 2.1. A name is lower case with full words, and a type name has no
underscore between letters. V0112.

**Item 76, what the compiler trusts.** Section 11.

**Item 77, documentation.** Reference 23. The parser hangs a doc on the item below it and tests the
kind. V1301.

- The tag and the opening quotes stand on one line, as in `@type """`.

## 7. The prover

One part answers every question about values: does this fit, is this divisor zero, do these rows
overlap, does this rule hold.

**Facts.** The prover knows, at each place in a function:

- an interval for each value, whole numbers for integers and scaled whole numbers for fractions and
  fixed values;
- linear facts between values, such as `low <= high`, from rules, promises, guards and rows;
- for `q = a / c` with a known `c` above 0 and `a` shown to be at least 0, the facts `c * q <= a`
  and `a <= c * q + c - 1`;
- for a product `x * y`, a bound on `x` multiplied by `y` once the sign of `y` is shown, and the
  same the other way round;
- for a remainder, a mask or a shift by a known amount, its interval.

A fact about a `var` ends at an assignment to it. A fact is built in steps: `high - low` is shown to
be at least 0 from `low <= high` first, and only then may the facts about `(high - low) / 2` be
used.

**Why intervals are not enough.** These blocks build only with the linear facts:

- `midpoint` in T1206: `low + ((high - low) / 2)` fits a `u32` because `low <= high`.
- `rise` in T0404: `later - earlier` fits a `u8` because the row says `later >= earlier`.
- `scale` in the guide: `(full * level) / 100` is at most `full` because `level` is at most 100.
- `centre` in T1607 and in the guide, from the rule of `Window`.
- `fields_end` in T1706: `bytes[start]` is in range because the row says `start < length(bytes)`.

**The procedure.** The prover adds the opposite of the question to the facts and looks for a sum of
the facts, each times a positive whole number, that gives a contradiction. When a fact is one of
two, as `other != last`, an `or`, or "this row does not match", it splits: each half must give a
contradiction. It splits three deep and works with at most 600 facts for one question. Past that the
answer is "not proven".

**Rows.** A row is a list of facts about the parts of the subject. Two rows overlap when both lists
can hold at once. The rows cover every value when "no row matches" gives a contradiction in every
branch. The tags are split first and a part that a branch no longer mentions is dropped, which keeps
the tree for the six rows of the guide's `frame_kind` small. The row of bare names or `_` takes part
in neither question.

When the answer is no, the message needs a value, as `(Idle, Locked)`. The search looks for whole
numbers that satisfy the facts, starting from the ends of each interval, and runs the rows on them
in the evaluator before it prints them. When it finds none, the message names the facts that were
left.

**What it leaves out.** Loops give no facts of their own beyond the range of their total and their
index. A promise about the total of a loop is proven only when the interval of the total shows it.
Facts that need two products multiplied together are not found. What the prover can't show, it
refuses.

## 8. The IR

One list of operations for each function, on numbered values, in blocks with a frame for what lies
in memory. Each value has one place that makes it and carries its range. Each operation carries the
node of the source it came from. A load or store of a device is marked, and no pass drops, joins or
moves it.

`IR::Verify` reads each function after the checker and after `improve`, and stops the build with
V9002 when a block has no end, a value is read before it is made or two values share a register.

`ves show ir FOLDER --function NAME` prints the checker's code with the names, types and ranges of
the source, one operation on each line. A check that stays in the program starts with `!`, and the
last line counts the checks proven and kept. The machine code and the result of each pass are not
printed.

## 9. Errors

A message has the parts of reference 25: code, place, the line, a caret, one line for each value it
names with its range, the origin of the range and that line, then help lines with code below them. A range record inside
the compiler carries its origin: a type, a rule, an operator with its operands, a row or a literal.
So the message is printed from the record, and no message is written by hand twice. `ves explain`
prints a longer text kept in one file for each code.

A build goes on after an error where the next item does not depend on it, and prints at most twenty
errors, ordered by file and line.

### 9.1 Three messages written again

The first was `fault: -1 does not fit in u32, when the checks call area with shape = box(Point { x =
-1, y = 0 })`. The compiler had run the function on small values. The new one works from ranges:

```
error[V0501]: x * y may not fit in u32
at src/main.ves:14
        Box(Point { x, y }) -> x * y
                               ^^^^^
x * y can be anything from -4611686016279904256 to 4611686018427387904.
The result of area is a u32, which goes from 0 to 4294967295.
help: area stays a u32, and stops at 0 and at 4294967295
    clamp(x * y, u32)
help: area gives a type with room for -4611686016279904256 to 4611686018427387904
    area(shape: Shape) = i64
```

The second was `error: the board has no request, so it takes no stream`. A DMA channel is a name the
chip module gives, so a target without one says so:

```
error[V0201]: dma1_stream1 is declared nowhere
at src/main.ves:2
    owns channel: DMAChannel = dma1_stream1
                               ^^^^^^^^^^^^
build.ves names target = LinuxX86_64 on line 3, and that target has no DMA channels.
help: a board whose chip has DMA has such channels
    board = FeatherF405,
```

The third was `error: only rules joined with and, or and not stand in holds`. A rule in the new
language is any expression that gives a `bool`, so most of the code that caused it builds. The case
that is left is a rule that names something other than a parameter:

```
error[V0415]: the rule of raise names limit, which is not a parameter
at src/main.ves:3
raise(level: u16) = u16 ? level < limit -> level + 1
                                  ^^^^^
limit is a value outside the function, declared on line 1.
help: raise takes the limit as a parameter
    raise(level: u16, limit: u16) = u16 ? level < limit
help: a type gives the range a name
    type Level: u16 ? 0..999
```

### 9.2 The list of codes

Reference 26 lists every code the compiler prints. V9001, V9002 and V9003 mark a fault
in the compiler itself.

## 10. The evaluator

The evaluator reads the IR and runs it inside the compiler, with the widths of the target. It works
out the values built at build time, `check` lines, generators and the plan of the wiring. The random
programs of `tests/programs/random` compare a model of each program with the machine code of each
target.

## 11. The trusted core

These checks read the compiler's own output on each build: `IR::Verify` the IR and the registers,
the second pass over the stack figures, and the time check the finished code of each function that
holds a secret. Random programs test the rest, among them a hunt for claims that the prover accepts
and that do not hold.

The five parts below are the plan for a trusted core, and none of them is built. A wrong answer from
one of them could make a false claim look proven. They are to be small, and not to use the parts
they check.

1. **The core type checker.** It reads the core program: generics copied out, patterns turned into
   plain tests, every mode, type and state written down. It works out the facts at each place
   itself, so the prover can't hand it a fact that an assignment had ended. To prove: a program it
   accepts has no operation without a result, uses each linear value once on each path, and reads no
   value before it is written.
2. **The certificate checker**, with the evaluator it runs for checks that try every value. It takes
   the facts from the core type checker and the tree of numbers from the prover. For stack, cycles
   and deadlines it takes the machine code's own frame sizes, calls and loops, and adds the figures
   again. To prove: a claim it accepts holds for every value the facts allow.
3. **The instruction meanings.** For each target, what each instruction does to registers and
   memory, which take a time that depends on data, and the worst case cycles of each. To prove by
   test: they agree with the Sail model where one exists and with silicon.
4. **The translation validator.** It compares in two steps: the core program with the IR as it was
   lowered, and that IR with the final machine code. The optimiser lies inside the second step. To
   prove: when it accepts, the machine code gives the same results, the same device accesses in the
   same order and the same faults.
5. **The layout and link checker.** It reads the finished image. To prove: every address, vector,
   region, stack limit and signed bound in it is the one the build worked out, and nothing overlaps.

The lexer, the parser, the names, the generators and the copying of generics stay outside, and
nothing in this list reads the source again. A mistake there builds a correct image of another
program. `ves show ast` and the files in `build/gen` are there for a person to compare, and tests
cover the rest. This limit is accepted, and the report states it.

The check of secrets reads the final machine code after every optimisation, and nothing checks it.
The plan makes it a job of the translation validator.

The cycle and energy figures rest on tables, and no chip has been measured against them.

**DO-178C.** The compiler's output is part of the software, so DO-330 treats it as a tool that could
insert an error, and the tool level follows from the software level. For Level A, table A-7 asks for
more verification where object code can't be traced to source. The certificates and the validator of
the plan would be evidence for that, one function at a time, on each build. Each of the five parts
needs requirements, a review of its code, tests against its requirements with full coverage, and for
the parts proven by argument, the material DO-333 asks for.

**IEC 61508.** Part 3 puts a compiler in class T3, a tool whose output can become part of the
executable. It asks for a specification of the tool, an assessment of how far it is relied on and
how it can fail, and evidence that it conforms to its specification. This document and the reference
are the specification. The five parts are what the assessment covers, and the tests of
`tests/conformance.md` with the random program tests are the evidence of conformance.

What stands here about both standards comes from secondary sources. Ves claims no conformance to
either.

## 12. What is left

Reference 28 lists the parts the compiler does not have. The order is:

1. **Limits.** Power with sleep, cycles and deadlines on processors other than the Cortex-M4, and
   deadlines in a program that writes its flash.
2. **Tools.** `ves show` for machine code, `ves costs`, `ves debug` for a program on a
   board, `ves trace` and `ves replay` for a board, `ves import` and `ves export`.
3. **Support.** Logs whose text stays out of flash, C libraries, signed images and the bootloader,
   reactors on more than one core.
4. **Speed and trust.** Vector loops on RISC-V and on Arm64 without Linux, the core type checker and
   the translation validator, kernels when a target names a GPU.

**Targets.** The compiler has LinuxX86_64, LinuxThumb, LinuxCortexM0, LinuxArm64, LinuxRISCV64,
LinuxRISCV32, CortexM4, CortexM0, RV32IMAC, RV64IMAC, X86_64, the boards FeatherF405 with the
STM32F405, Pico2 with the RP2350 and Pico with the RP2040, and three machines of QEMU: virt as
QemuVirt and QemuVirt64, microbit as QemuMicrobit, and q35 as QemuPC, a PC that starts from UEFI.
Next come the ESP32-C6, then the ESP32-C3, the nRF51, the STM32F100, the MPS2 and MPS3 boards, the
Zynq, the Raspberry Pi 2 and 4, two AVR parts, and the PC under BIOS. After them come the DSP and
vector extensions, Xtensa, the Cadence HiFi cores
behind it and RV32E, TriCore, RX, RH850 and RL78, MSP430, dsPIC, C2000, ARC and Hexagon, the 8051,
8 bit PIC, STM8, Holtek and Padauk, then PTX and SPIR-V.

## 13. Notes on the grammar

The reference leaves these points open, or gives them in two ways. The compiler builds the form
named here.

### 13.1 Reserved words

These four words of the language are names as well:

- `within` is a field of `Restart` in every `build.ves`.
- `reduce` is a library function in reference 11.1.
- `frame` is a common name for a buffer.
- `unit` stands with `frame`.

These four have a fixed meaning in one place: `within` after a `wait` condition, `reduce` after the
comma in a `for`, `frame` and `unit` at the start of a declaration. Reference 2.2 lists the words of
this kind.

### 13.2 Grammar

The examples and tests use these forms, and the grammar has no rule for them.

```
doc_tag = ( "@module" | "@type" | "@function" | "@doc" ) '"""' NL { line NL } '"""'
item = ... | generator
statement = ... | asm
expr = ... | case_value | for | quote | splice
case_value = [ module_path "::" ] TypeName [ "(" [ expr ] ")" ]
pattern = ... | [ "-" ] literal
range = expr ".." expr
type_arg = Type | integer | quantity | name
core_type = ... | name "<" type_arg { "," type_arg } ">"
quote = "quote" "{" NL { ( item | statement ) NL } "}" | "quote" "{" statement "}"
splice = "~" name | "~" "(" expr ")"
c_function = name "(" [ params ] ")" "=" Type [ claims ]
owns = "owns" name [ ":" Type ] "=" expr
```

- A splice may stand for a name, a type, a field after a dot, a statement or an expression, and
  inside the braces of a text, as T3302 uses all of these.
- `c_function` and `owns` must read a line with its part missing, or V0802 and V0207 can never be
  given and T3502 and T2911 would stop with V0110.
- Reference 5 lists `"(" types ")" "->" Type` among all types. It stands only as the type of a
  parameter (item 3).
- After `when`, `in`, `?`, `!` and the first value of a `reduce`, a type name followed by `{` is a
  case followed by a block. A record there needs round brackets. Without this rule
  `reduce best: Maybe<u8> = Nothing {` can be read two ways.
- `LinuxX86_64` holds an underscore, and reference 2.1 allows none in a name that starts with a
  capital letter. The spec lets one stand between two digits, as in a number. A name such as
  `LinuxX64` would keep the rule as it is.
- These names are used and never defined: `place`, `assignment`, `register`, `asm_line`,
  `number_type`, `literal`, `binop`, `field_path` and `entry`. `asm_line` is any text up to the end
  of the line. The others have the meaning the text around them gives.

The compiler reads these forms as well.

```
Type = ... | "[" Type ";" [ ".." ] name "]"
pattern = ... | [ module_path "::" ] TypeName [ "(" pattern ")" ]
statement = ... | "ret" [ expr ]
record = "record" [ "of" Type ] "{" NL { field NL } "}"
field = { doc_tag NL } name [ ":" Type ] [ "?" expr ]
case = TypeName [ "=" integer ] | TypeName ":" Type [ "?" expr ] | TypeName "?" range
migration = "migrate" "from" integer "{" NL { old_field NL } { assignment NL } "}"
old_field = "old" name ":" Type
```

### 13.3 Points the reference settles in one place

- A reaction may assign a name it owns, as `usart = start_usart(usart, clock)` does, as long as the
  name holds a value again when the reaction ends.
- `wrap` keeps the low bits of a type with no rule, and wraps around the rule of a type that has
  one.
- `[T; ..n]` is a parameter type and the type of a layout field that another field counts.
- `Project` may leave fields out, and a record of the program may not.
- An `atomic` value changes and needs no `var`.
- A device is reset before `on start` runs again after a fault.
- `check for every` tries every value or takes samples. The word proven in the report belongs to
  figures.

## 14. Smaller choices

Each sits in one table or function.

Language:

- A dropped result needs `_ =`, and a local that nothing reads stops the build.
- A name in a function can't reuse another name of the same function that is in view.
- The result of an operator has no type until it goes somewhere that gives one.
- `wrap(x, T)` wraps around the rule of `T`.
- A function can't name a `var`, a device or a region outside it.
- A record with a rule is tested after each assignment to a field.
- Any guard the prover can settle counts toward coverage.
- Every `dma [T; n]` value and every `DMAToken` is linear.
- A function that takes a value with `take` is pure when the value is not linear.
- `X86::crc32c` is the 32 bit instruction, and `crc32c_u8`, `crc32c_u16` and `crc32c_u64` are the
  others.
- A secret can't go to a log, a port or an output.
- `crc8` uses the polynomial 0x07 and the first value 0.

Running programs:

- A reaction with no `priority` is the least urgent, and one with no `overrun` keeps one trigger.
- An input has room for as many values as one reaction of the sender can send.
- Two outputs can't feed one input, and one output may feed several inputs.
- `on start` runs in the order of the entry file.
- Reactions ready at the same time run by priority, then reactor order, then source order.
- The build resets a device before `on start` runs again, and `var` values keep what the last commit
  left.
- `gap` is enforced.
- A required reactor of the watchdog has an `on every`.
- An owned region is the part the build left free, and journals stand at the end of their region.
- `DMA` sets the bit that lets a device ask for transfers.
- `Log` is allowed in a raw interrupt.
- `wait` counts a cycle counter where the program may read one, and passes elsewhere.

The compiler:

- `checked` claims count toward a proof level.
- Build time evaluation stops after 200,000,000 operations for one value.
- A check over at most 1,048,576 combinations tries them all, and a larger one tries 100,000.
- A question to the prover uses at most 600 facts and splits three deep.
- A chip with no unit for a float type calls the library.
- A build prints at most twenty errors, and all of them with the word `all`.
