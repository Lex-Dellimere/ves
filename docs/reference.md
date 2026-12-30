# Ves 0.5 language reference

This reference gives every rule of Ves 0.5 and the code of the message that a broken rule brings, as
V0501. To see the language in use first, read [learn-ves.md](learn-ves.md). [spec.md](spec.md) says
how the compiler enforces the rules, and [conformance.md](../tests/conformance.md) holds the
documented tests. Where these documents disagree, this reference holds. A rule marked (may change) is not
settled, and section 27 lists them all. Section 28 lists the open questions, and
nothing in them is part of Ves yet.

These words come up before the section that explains them:

- A reactor is a part of the program with its own state, and a reaction is a piece of its code that
  runs on a timer, an interrupt or a value that arrives (section 17). There is no main and no
  thread.
- A capability is a value that gives the right to use a device, a pin, a region or the core. Code
  without it can't reach the thing (section 7.4).
- A region is a named stretch of memory, such as flash or sram, that build.ves declares (section
  24).
- A layout says where each field lies in a register or a packet, bit by bit (section 13.1).
- The chip module describes the devices and pins of a chip, and the library has it ready (section
  13.6).
- A pure function has no effect besides its result, so it can run while the program is built
  (section 7.4).
- A linear value can't be copied or forgotten: each path has to give it back or pass it on (section
  14.2).
- A fault is a check that fails while the program runs. It restarts the reactor (section 12).
- The proof level in build.ves says which checks have to be proven when the program is built: Flow,
  Errors, Contracts or Timing, from the least to the most (section 21.4).

The grammar uses this notation. A rule is written name = its parts. Text in double quotes is written
as shown. a b means a then b, a | b means either, [ a ] means a or nothing, and { a } means a
repeated zero or more times. NL is the end of a line.

## 1. Files and modules

A project is a folder holding build.ves and a folder src. build.ves holds the regions, the bounded
allocator and the Project value (section 24). Its names are visible in every file. The field folders
of the Project value names other source folders than src.

The entry file is the file that build.ves names as entry, usually src/main.ves. It holds no module
declaration (V0205), so its items sit at the top level, and build.ves names its reactors directly.

Every other file in a source folder holds exactly one module, whose name matches its path from
there: src/format/hex.ves holds Format::Hex, and parts/motor/speed.ves holds Motor::Speed where parts
is a source folder. A path part such as hex becomes Hex, and a part with underscores such as port_io
becomes PortIO.

```
file = { NL } { doc_tag NL } ( module_decl | { item } )
module_decl = "module" module_path "{" NL { use_decl NL } { item } "}" NL
module_path = TypeName { "::" TypeName }
use_decl = "use" module_path
item = { doc_tag NL } ( value_decl | placement | type_decl | function | reactor | raw_interrupt
       | connect | extern_c | reserve | unit_decl | frame_decl | check | generator
       | generator_call | use_decl | pattern_bind ) NL
```

use names a module, never a single item, and is the only import form. After use Format::Hex, a file
writes Hex::digit; without it, Format::Hex::digit. Any end of the path names the module: after use
Net::DHCP::Server a file writes Server::make or DHCP::Server::make. Where two modules of a file end
alike, the end that both share stops with V0201, and a longer one tells them apart. A member leaves
its module only when its $ block holds public. A member of the library without public is open to the
other modules of the library alone, so a project can't write a register or erase flash by its
address (V0203). Every name in a module is unique, so a function never shares a type's name and two
choices in one module never share a case.

The library is modules too: DMA, Memory, Boot, Log, Crashlog, Atomic, CPU, GPIO, Journal, Float,
Float64, Linux, and the instruction modules Arm, RISCV and X86. The modules under Math, such as
Math::Float32 and Math::Fixed32, hold functions on numbers whose results are the nearest ones of the
type, with the same bits on every chip. Nobody outside the project has audited them. The modules
under Random, such as Random::Range and Random::Keys, hold generators of random numbers, draws from
a range and bytes for keys.
[library.md](library.md) lists the functions of every module, and
[crypto_reference.md](crypto_reference.md) those of the cryptography. The basic types and functions
in sections 5, 6 and 11, such as Region, Core, wrap and map, need no module. The names in the chip
module for the target are visible in every file, as the names in build.ves are, and the board module
that build.ves picks is reached as Board in every file (section 13.6).

## 2. Lexical structure

Source is UTF-8 text, and only text literals and doc text may hold characters outside ASCII. A line
ends at a line feed. Ves has no comments; the four doc tags in section 23 are the only notes in
source.

A statement or declaration ends at the end of its line. A line also continues while a parenthesis or
square bracket opened on it is still open, and inside the braces of a record built across lines, as
Project is in build.ves. Indentation carries no meaning, and ves fmt indents by four spaces.

### 2.1 Names

```
name = lower { lower | digit | "_" }
TypeName = upper { letter | digit }
```

Types, choice cases, layout states, reactors and modules start with a capital letter. An underscore
stands in them only between two digits, as in LinuxX86_64. Functions, values, fields, parameters,
ports, interrupts, units, frames and bound names start with a small letter and hold no capital one.
A name that breaks this stops the build with V0112. Built in types such as u8, bool, text and addr
keep small letters.

### 2.2 Keywords

These words are reserved everywhere: type, choice, record, layout, journal, states, reactor,
interrupt, connect, module, use, extern, reserve, check, var, ghost, owns, input, output, on, every,
when, wait, for, in, collect, ret, none, never, true, false, and, or, not, as, if, change, take,
copy, ref, untrusted, secret, atomic, dma, asm, quote, of, per.

Other words have a fixed meaning only in one place and are ordinary names elsewhere: unit and frame
at the start of a declaration; within after a wait; reduce after the comma of a for; value in the
rule of a type and result in a promise; start, half and full after on; the field words at, byte,
bit, width, read, write, acknowledge, consume, after, big, little, length and checksum inside a
layout; version, migrate, from and old inside a journal; touches after asm and memory after touches;
c after extern; cycles after a count; and every $ entry name inside a $ block. So a record may have
a field called start, and a function may take a parameter called stack.

Every keyword is one word with no underscore.

### 2.3 Literals

```
integer = digits | "0x" hexdigits
digits = digit { digit | "_" digit }
decimal = digits "." digits [ power ] | digits power
power = "e" [ "-" ] digits
quantity = ( integer | decimal ) suffix
suffix = "s" | "ms" | "us" | "KiB" | "MiB" | "uJ"
text = '"' { character | "{" [ module_path "::" ] field_path "}" } '"'
field_path = name { "." name }
```

An underscore may stand between digits to group them, as 4_000_000 and 0x4002_0000. A number does
not begin with a 0 before other digits, as 010 or 05ms does, since C reads 010 as 8 (V0102). 0,
0x0A and 0.5 are right. A decimal literal has digits on both sides of the point and may end in a
power of ten, as 1.5e-9 and 2e3. A minus sign before a literal is the negation operator. A quantity
has no space between number and suffix: 500ms, 2KiB, 40uJ. A time is a whole number of nanoseconds
and a size a whole number of bytes, so 0.3KiB stops with V0102. A cycle count is a number followed
by the word cycles, with a space: within 200 cycles, cycles 40.

A bare literal takes its type from where it goes: a typed name, parameter, field, operator, return
value or row. Where nothing gives it one, the build stops with V0506. A decimal literal can take a
fraction, fixed or float type.

Text holds bytes with a length fixed at build time. Braces put in a value known at build time,
written as a name or a field read, as "limit {limit}" does, and anything else there stops the build
with V0201. Release::version names a value of another module there too. Log calls are the one place
braces take a value at run time. These pairs write what a text can't hold as it stands, and any
other letter behind a backslash stops the build with V0101.

```
\n  line feed    \t  tab          \r  carriage return    \0  zero byte
\"  quote        \\  backslash    \{  \}  braces
```

### 2.4 Operators and marks

```
+  -  *  /  %  +%  -%  *%  +|  -|  *|  &  |  ^  <<  >>  ==  !=  <  <=  >  >=
=  ->  ::  ..  .  ,  :  ;  ?  !  $  @  ~  ^name  _
```

? is the rule mark, ! the promise mark and $ the claims mark. +%, -% and *% wrap, and +|, -| and *|
saturate (section 4.4). ~ splices into quoted code, ^ before a name in a pattern matches the value
that name holds, and _ matches anything. There is no ++, --, += or |>.

## 3. Values

```
value_decl = [ "var" ] name ":" Type [ "=" expr ] [ claims ]
local = [ "var" ] name [ ":" Type ] "=" expr
pattern_bind = pattern "=" expr    outside a function: a tuple, record or array pattern only
placement = name ":" Type "at" integer [ claims ]
```

A value is fixed and deeply immutable unless declared with var. A value outside a function always
writes its type. Inside a body a name may leave its type off only when the value already has a fixed
type, and a pattern takes its types from its subject. The result of an operator has a range and no
type, so total = counter needs none and minutes: u32 = seconds / 60 writes it (V0506). A name in a
function never reuses the name of a value of its module or of another name in view (V0202), and a
name that nothing reads stops the build with V0214. That holds for a name given with =, also by a
pattern, and for the names of a for. A parameter, a name in a row of a when and the value of an
input may stay unread.

A value outside a function is built at build time, so its expression must be pure (section 7.4).
Such values may stand in any order, and two that depend on each other stop the build with V0217. An
atomic value changes without var. A function can't name a var outside it (V0216), and a reaction
takes one through the owns of its reactor (V1501). A value may leave off = only when its $ block
holds zeroed, which places it in zero filled RAM at no flash cost, or region noinit, or when it is a
reactor's var that on start sets. A type that zero does not fit can't be zeroed (V0412). Any other
value with no = stops the build with V0208.

A fixed value known at build time takes no storage: the build puts it into each instruction that
uses it, unless ref takes its address or its $ block names a region. limit: u16 = 1000 is how Ves
does what a #define constant does in C. Values that differ from board to board, such as pins and
wiring, belong in the board module, and settings for the whole project in build.ves.

A placement puts a type at an address and creates its capability (section 13). The chip module holds
one for each device, and a project writes its own only for a register the chip module leaves out.

Assignment is place = expr, where place is a var, a change or copy parameter, a field of one or a
field of a placed device. Assigning to a fixed value or a plain parameter stops the build with
V0213. Assignment gives no value and is a statement.

## 4. Numbers

### 4.1 Number types

i8, i16, i32, i64, u8, u16, u32 and u64 are integers of that many bits. usize and isize match the
chip's address width, and every size, count, index and offset is usize, every signed offset isize.
Layout fields keep the hardware's width. bool holds true or false.

fraction16 and fraction32 hold values from -1 up to 1. fixed32 holds 16 integer bits and 16 fraction
bits. f32 and f64 run on the chip's floating point unit, and through the library where the chip has
none, with the same bits either way. NaN and infinity count as values outside a float type's range,
so type Angle: f32 ? -180.0..180.0 rejects them.

### 4.2 Exact ranges

Every value has a range the build knows. A typed name's range is its type's, narrowed by any rule.
Every result of + - * has an exact range worked out from its operands: a u8 plus a u8 is 0..510, and
a u8 minus a u8 is -255..255. / and % have exact ranges too, so the lowest signed value divided
by -1 must be narrowed. Inside a when row, a value that matched a range or a range case has that
range.

Behind the when, a var, a field of a record and an item of a list hold what each row left in them. A
row may set the value right, and code behind it needs no second test:

    when spot.at {
        0..9 -> none
        _ -> spot.at = 0
    }

    table[spot.at]

A write to the record, a call that takes it as a change parameter and a loop that changes it end
what was known. An atomic value and a register are read afresh each time, so nothing is known of
them.

A value must fit where it goes: a typed name, a parameter, a field, a result or an operand of a
narrower operator. The build stops with V0501 at any line where it can't prove the value fits. Exact
ranges cover float maths as they cover integer maths, and % takes no float (V0510). A result that
may need more than 64 bits stops the build with V0501, and code that must stay in 64 bits uses *%
or *|. One product may take 128 bits: a * b with >> N right behind it, where N is known at build
time and the result fits 64 bits, as (value * factor) >> 64.

The operators for numbers, except the comparisons, also take two arrays of numbers with equal
lengths and work on them in pairs, as sums: [u32; 4] = one + two does. One side may be a single
number, which then goes with every item. The result needs a type from where it goes (V0506), each
item must fit it, and wrap and clamp work on each item. Arrays of different lengths stop the build
with V0510.

A quotient is cut toward zero, and the quotient of two scaled numbers, such as two fixed32, has the
scale of the left one. / and % fault on a zero divisor unless the build proves it is not zero; at
the Errors proof level and above, an unproven divisor stops the build with V0502. An index faults
when out of range unless proven in range, with V0504 at Errors and above.

<< drops the bits it shifts out and keeps its left operand's type. A left operand with no type of
its own, such as value + 1, must fit the type it goes to (V0501). A shift by the type's width or
more faults (V0503 where the build sees it). >> on a signed value is arithmetic. A shift right
narrows the range: a u16 shifted right by 8 fits a u8. &, | and ^ give the wider type of their two
sides and also join two bool values, and a literal beside them must fit that type (V0501). So must a
literal or a time that a comparison sets beside a typed value: with ticks as a u16, ticks > 60s
would never change.

### 4.3 Conversions

```
x as T          checks that x fits T, and faults if it does not
wrap(x, T)      wraps x around T's range, which keeps the low bits where T has no rule
clamp(x, T)     limits x to T's range rule
bits(x, T)      reads the same bits as T, which has the same width
```

A value goes into a typed name, parameter, field or result with no conversion whenever the build
proves its range fits there. That holds for a name, a field or a call result of a wider declared
type as much as for an operator's result: a value of type Level, declared as type Level: u16 ?
0..1000, goes into an i16 or a u16 as it is. Where the range may not fit, the build stops with V0501
and the code uses a when that splits the range, or one of the four conversions. At the Errors proof
level and above, an as the build can't prove stops the build with V0508. as and clamp round to
nearest, ties to even.

A whole number goes into a float only with as, unless it is known at build time, and an f32 goes
into an f64 as it is. wrap takes no float (V0509), and bits gives a float only from bits that are
proven to be those of a number (V0508). In the row 0..0x3F80_0000 of when raw & 0x7FFF_FFFF, which
leaves out the sign, bits(raw, f32) is -1.0..1.0. A conversion may give a plain number a unit or a
frame or take one away. It never turns one unit or frame into another (V0610, V0611).

Products of fractions widen, and sum widens its result to fit its length, so a sum of fraction16
values fits a fixed32 and a sum of 7 u32 values fits a u64. Digits count as well as range: the sum
of two fraction32 values does not go into a fixed32 by itself, since 15 of its digits would be lost
(V0501). clamp or as brings a result back.

### 4.4 Wrapping and saturating operators

```
a +% b    a -% b    a *% b    wrap around the type
a +| b    a -| b    a *| b    stop at the type's ends
```

+%, -% and *% wrap and +|, -| and *| saturate, at the type's range rule when it has one and at its
width otherwise. The result has the left operand's type. The right operand must fit that type
without its rule (V0501), so a u8 may raise a Percent, and a bare literal takes it. In a product it
carries no unit of its own. Operands of different signs, or a float operand, stop the build with
V0509. The operators work on integers, on fraction16 and fraction32, and on fixed32. They sit at the
level of + and - or of * in section 4.5.

A result of +%, -% or *% that may wrap can't go into a wider type by itself (V0507), since the bits
that the wider type has room for are gone by then. total: u16 = count + 200 keeps every bit of a u8
count, (count as u16) +% 200 wraps at 16 bits, and (count +% 200) as u16 keeps the wrap at 8. +, -
and * take no such result as a side either, since they keep every bit. A name with the narrow type
does: low: u8 = count +% 200. An index and the end of a range take it, as a ring does in list[head
+% 1].

A type with a range rule wraps at the ends of its range, so its result can't go into a type with a
larger range either. With type Line: usize ? 0..3 the product line *% 16 is always 0, and
(line as usize) *% 16 gives 0, 16, 32 and 48.

They keep a value in its own type, as a counter or a running total needs: hits = hits +% 1 wraps a
u32 back to 0, and level = level +| 10 stops a Percent at 100. wrap and clamp move a value into
another type, and clamp also limits a float, which the operators don't take. ves fmt rewrites
wrap(a + b, T) as a +% b and clamp(a + b, T) as a +| b where a already has type T and T is not a
float, so each job has one form. *% and *| may still change.

Plain + - * never overflow, because their result has an exact range. Code that must find out whether
a sum fits a type splits it with a when, and the guard proves the range for the row:

```
add_reading(total: u16, more: u16) = Maybe<u16> {
    when total + more {
        sum if sum <= 65535 -> Some(sum)
        _ -> Nothing
    }
}
```

### 4.5 Operator precedence

From tightest to loosest:

1. A call f(x), a module or type path A::b, a field read a.b and an index a[i].
2. Negation -x.
3. x as T.
4. The operators *, /, %, *% and *|, left to right.
5. The operators +, -, +%, -%, +| and -|, left to right.
6. The range a..b, which includes both ends.
7. Comparisons == != < <= > >=. A comparison never chains, so a < b < c is a syntax error.
8. not.
9. and.
10. or.

and and or never mix without parentheses. The bitwise operators & | ^ << and >> stand apart from
this order. A bitwise expression applies one bitwise operator left to right, as a | b | c. Mixing a
bitwise operator with a comparison, an arithmetic operator or a different bitwise operator needs
parentheses, or V0505: (flags & 0x80) != 0, (value << 1) ^ 0x07.

### 4.6 Numbers and text

Text::NumberText turns numbers into text and text into numbers. It needs no heap, and the length of
every text is known when the program is built.

```
use Text::NumberText

gain_of(line: [u8; ..32]) = fixed32 {
    when NumberText::to_fixed32(line) {
        Some(gain) -> gain
        Nothing -> 1.0
    }
}
```

from_f32, from_f64, from_fixed32, from_fraction16 and from_fraction32 give the shortest decimal that
reads back as the same number. It is the text that braces in a log line give. from_u64 and from_i64
write base 10. hexadecimal(value, least) and binary(value, least) put zeros in front until the text
has least digits.

to_f32, to_f64, to_fixed32, to_fraction16 and to_fraction32 take a decimal of any length and give the
number nearest to it, the even one at a tie. A decimal holds a sign or none, digits with a point
before, among or behind them or none, and a power of ten or none: -12, 0.5, .5, 3. and 2.5e-7. to_u64
takes digits alone, to_i64 also a sign in front, and to_hexadecimal and to_binary take the digits of
their base with nothing in front.

Each of them gives Nothing for any other text, an empty one or one with a space or an underscore
among them, and for a number outside the type. A decimal too small for its type gives 0.

## 5. Types

```
type_decl = "type" TypeName [ type_params ] ":" type_base [ "?" expr ] [ claims ]
type_params = "<" type_param { "," type_param } ">"
type_param = TypeName [ ":" ( "frame" | "unit" ) ] | name ":" Type
type_base = Type | choice | record | layout | journal
Type = [ "untrusted" | "secret" | "atomic" ] core_type
core_type = [ module_path "::" ] TypeName [ "<" type_arg { "," type_arg } ">" ] [ "in" TypeName ]
          | number_type [ "of" unit_expr ] [ "in" name ]
                    | "[" Type ";" length "]" | "[" Type ";" ".." length "]"
          | "dma" "[" Type ";" length "]"
          | "(" Type "," Type { "," Type } ")"
          | "(" [ Type { "," Type } ] ")" "->" Type
          | "bool" | "text" | "addr" | "none" | "never"
length = integer | name
type_arg = path | Type | integer | quantity | name | unit_expr
unit_expr = name { "per" name }
```

A type or case built on another type keeps that type's rule and adds its own. The ? rule after a
type holds for every value. A bare range means the value lies in it, as type Speed: u16 ? 0..4000;
any other rule names the value as value, as type Even: u16 ? value % 2 == 0 or type Rising: [u8; 2]
? value[0] < value[1]. The rule of a list is tested where the list is built and after each change of
an item (V0412, V0417). The ends of a range must lie in the type (V0501), and the first may not be
above the second (V0110). A field and a case may carry such a rule after their type as well. A
parameter, a result, a port and every other name take it from a named type: with type Place: u8 ?
0..2 write place: Place (V0110). Name::low and Name::high give the lowest and the highest number the
type's range holds, as usize::high does for the target. A bool gives false and true, and a choice
without values the cases with the lowest and the highest number.

[T; n] is an array of length n. [T; ..n] is a view of at most n items, and length(view) gives its
count. A view is only lent to a call: it is a parameter type, and no name, port, total, field, case
or list keeps one and no function gives one back (V0806). text says no size, so it is the type of a
parameter, of a name in a body or of a value outside a function, and nothing else. A function that
gives a text back names its length, as [u8; 4], or gives a Bounded\<u8, 16>. list[a..b] is a part of
a list with both ends, lent the same way. Where b - a is known it is an array, as in [low, high] =
bytes[at..(at + 1)]. (A, B) is a tuple, read only through a pattern. (u8) -> u8 is the type of a
function argument (section 7.6). USART in On is a layout's state (section 13.3).

### 5.1 Choices

```
choice = "choice" [ "?" expr ] "->" Type "{" NL { case NL } "}"
case = TypeName [ "=" integer ] | TypeName ":" Type [ "?" expr ] | TypeName "?" range
```

-> names the type every value resolves to. For a choice of range cases it is a number type and each
case is a range of it: Cold ? -40..-21. The build checks that range cases don't overlap (V0304) and
that together they cover the choice's rule, or every value of the resolved type when there is no
rule (V0303). A value of such a choice stays a plain number, as peak: Celsius = 90.

For any other choice, -> names the type of the tag, the number that says which case a value holds. A
case may fix its tag value, as Usable = 1, and tag values never repeat (V0309) and fit the tag type
(V0501). A case carries at most one value, written like a field with any rule of its own, as Run:
u16 ? 0..4000; a case that needs several values carries a record. Range cases never stand beside
other cases in one choice (V0110).

A case that carries a value is built by its name where the type is fixed: Run(2000). Everywhere else
a case is written by its name, never with a dot (V0113). User choices never reuse the library case
names Fault, Ok, Bad, Some, Nothing, Done or Late (V0308).

### 5.2 Records

```
record = "record" [ "of" Type ] "{" NL { name [ ":" Type ] [ "?" expr ] NL } "}"
record_value = TypeName "{" field_init { "," field_init } [ "," ] "}"
field_init = name "=" expr
```

of names the type of every field that gives none, and a field may still name its own. Where every
field names its own type, of has no taker and stops the build with V0110.

```
type Pixel: record of u8 {
    red
    green
    blue
    depth: u16
}
```

A record is built with its name and every field, as Gains { proportional = 0.5, integral = 0.25 }. A
missing or repeated field stops the build with V0210. ves fmt writes a record that needs several
lines with one field on each, each ending in a comma. It always writes the Project of build.ves that
way.

A record may end with a ? rule over its fields, and a field may carry a rule of its own, as channel:
u8 ? 0..15. Both are checked where a record is built and where a field changes. V0412 is a rule the
build sees broken and V0417 one it can't prove at Errors and above; below that level the check runs
at run time. Fields that belong together change by building the record again, as window = Window {
low = 5, high = 9 }.

== and != compare two lists, tuples or records item by item, and a list, tuple or record written
beside them takes the type of the other side. A choice compares only when none of its cases carries
a value (V0510). A choice never compares with a number (V0510), and bits(mode, u8) == 5 stops the
build when no case of the choice has the number 5 (V0501).

### 5.3 Generics

A type may take type parameters and build time values in angle brackets, as Maybe\<T>, Pool\<Frame,
8> and fresh\<Speed, 5ms>; cases keep round brackets. A parameter with a type is a number that may
stand as a length, as in type Ring\<T, count: usize>. A parameter with : frame or : unit after it
stands for a frame or a unit, as in type Transform\<From: frame, To: frame>, and the type may name it
after in or of. Transform\<body, world> and Transform\<world, body> are two types, and one in the
place of the other stops the build with V0611, or with V0610 where units differ. Each set of
parameters is built into its own copy of the code, with no type information and no choice between
copies at run time.

### 5.4 Qualifiers

untrusted T marks outside data and secret T marks keys (section 16). atomic T is the one form two
reactors may share (section 17). dma [T; n] is a linear buffer DMA may write, whose items take any
bits, as u8 does, or V0412. It is aligned to the cache line. fresh\<T, d> is a T read within d, and
an older one stops the build with V0620. The age of a value starts where the reaction reads it from
outside, or at the trigger for a value that an input port gives, and the limits of all waits between
the read and the use count, also those in calls and in each pass of a loop. A var can't have such a
type, since nothing limits how long it keeps its value, and as makes no old value fresh (V0620). All
of them are checked at build time and erased at run time.

### 5.5 Units and frames

```
unit_decl = "unit" name
frame_decl = "frame" name
```

fixed32 of rpm carries the unit rpm, and vector3 of m per s in body carries a unit and the frame
body. A product and a quotient work out their unit: m per s times s is m, and m divided by m has no
unit. The units after per stand in any order. Adding, comparing or passing on a value of another
unit stops the build with V0610, and of another frame with V0611. A number with a suffix counts
nanoseconds, bytes or picojoules, so beside a value with a unit it needs one of ns, bytes or pJ. For
a u32 of s write running > 2, since running > 2s stops with V0610. One item of a vector has the unit
of the vector and no frame. Units and frames are erased at run time.

A Transform\<From, To> is a rotation from one frame to another, and only the functions of the module
Transform make one:

```
frame sensor
frame body
frame world
unit m
unit s

mount: Transform<sensor, body> = Transform::from_rows([
    [0.0, 1.0, 0.0],
    [-1.0, 0.0, 0.0],
    [0.0, 0.0, 1.0],
])

seen_from_world(
    reading: vector3 of m per s in sensor,
    attitude: Transform<body, world>,
) = vector3 of m per s in world {
    Transform::turn(Transform::join(mount, attitude), reading)
}
```

Transform::turn takes a vector in the first frame and gives it in the second, with the same unit.
Transform::join takes the rotation that comes first and then the next one, and Transform::inverse
swaps the frames. from_rows stops the build with V0410 for rows that are no rotation.

Each join rounds, so the rows drift away from a rotation. Transform::straightened gives the closest
rotation again. A program that joins in a loop calls it at least every 50 joins.

## 6. The library choices and types

Maybe\<T> has Some: T and Nothing. Checked\<T> has Ok: T and Bad: Fault. Waited\<T> has Done: T and
Late. Fault is a record of code: u16 and line: u32. How a user gives their own reasons for Bad is an
open question.

These types need no module: Region, Core, Clock, Pin, DMAChannel, DMAToken, IOPorts, Stack,
Allocator, Pool\<T, n>, Bounded\<T, n>, vector3, Transform\<From, To>, and the build.ves types in section 24. The chip
module gives the layouts of its devices, such as SPI and PWM. vector3 is an array of three fixed32,
and Pool\<T, n> holds n dma buffers of the type T.

Bounded\<T, n> is an array of at most n items with a count. Bounded() is an empty one,
Bounded("ann") and Bounded([4, 5]) hold these first items, and length(list) gives the count.
Bounded::append(list, item) needs room, and an index lies below the count (V0504 at Errors and
above). Bounded::append_all(list, items) copies all items of another list behind the last one, and
needs room for all of them. A test before it proves that: _ = length(list) + length(items) <= 64 or
ret false. Bounded::shorten(list, count), Bounded::clear(list) and Bounded::take_last(list) take
items away, and the last one gives the item back. SPI::transfer(bus, byte) belongs to the type SPI,
as Pool::get belongs to Pool.

## 7. Functions

```
function = fname "(" [ params ] ")" "=" Type [ "?" expr ] [ "!" expr ] body
fname = name | TypeName "::" name
params = param { "," param } [ "," ]
param = [ "change" | "take" | "copy" ] name ":" Type
body = "->" expr | block [ claims ]
block = "{" NL { statement NL } "}"
statement = local | pattern_bind | assignment | expr | when | for | "ret" [ expr ]
```

A function has no keyword. Its result type follows =, then an optional ? rule, an optional ! promise
and its body. none means no value, and is also the expression that does nothing, as in a when row.
never means the function does not return, and a never value fits wherever a value is expected, so a
when row may stop.

When a function has no $ block, its body is one expression and the whole function fits in 100
columns, the body follows -> in place of braces. ves fmt uses -> for every such function and braces
for every other, so a function whose signature spans several lines always has braces. A signature
that does not fit in 100 columns puts one parameter on each line, each ending in a comma.

The last expression of a block is its value. ret leaves early and may stand wherever a value may,
and ves fmt removes a final ret. A result that nothing uses stops the build with V0215, and _ = f(x)
drops one on purpose.

A function named Type::name belongs to that type, layout, journal or pool, and is called the same
way, as Settings::commit(settings, flash). A dot only reads a field; Ves has no methods and no dot
calls.

### 7.1 Modes

A parameter has one of four modes, and the developer writes which. A plain parameter is the read
form: the function reads the caller's value and never gets a copy of its own, whatever the type's
size. copy gives the function its own copy, which it may change while the caller's value stays as it
was. change lets the function update the caller's value in place, and take moves it, ending the
caller's name (may change).

```
type Dial: record {
    level: u8
}

show(dial: Dial) = none -> Log::info("level {dial.level}")

edit(copy dial: Dial) = none {
    dial.level = 0

    show(dial)
}
```

A list whose length the parameter leaves open, as [u8; ..64], is only lent, so copy and take let the
function read it and no more (V0213). When take gets an item, a field or a value that the caller
keeps, the function works on a copy. A linear value can't be passed as copy (V0703). Nothing changes
the value of a plain parameter during the call, so the build passes it in registers or by its
address, whichever is smaller and faster, and the program can't tell which. To keep that promise, a
value passed as change may not appear again in the same call, whole or as a list or record inside it
(V0523), and two change arguments may not name the same value (V0520). Two items of one list pass
when the build proves their indexes differ. A number read out of the value is read before the call.

The parts of an expression run from left to right. A list or record that one part reads may not be
changed by a call in a later part (V0523), also as a side of an operator on lists such as one +%
two, unless the parts go straight into a typed tuple or record, which copies each one as it comes. A
taken name used again stops the build with V0521. A change parameter may be moved out for a while if
it holds a value again when the function ends, or V0522. A value with a ret in it, or of a type with
a rule over its parts, is built apart and put in at the end, so nothing sees half of it. ref keeps
its one meaning, the addr of a value or field (section 13.5), and references exist only as plain and
change parameters, never stored or returned.

### 7.2 Rules and promises

? on a function holds at every call. It names parameters and fixed values, never result (V0415). A
named rule is a pure function returning bool, as ? ordered(earlier, later). The build proves the
rule at each call where it can, or V0410; a call whose known values break it stops the build with
V0413.

A when that tests a named rule knows it in its rows: with ordered(first, last) true, elapsed(first,
last) needs no more proof. The build copies the function to the call for this. It does so when the
function gives a bool, has only plain parameters, no rule, no promise and no claim but public, and
its body is one expression of its parameters, their fields, an item of a list parameter at a fixed
index, constants, + - *, comparisons, and, or, not and other functions of this kind. A record or a
list counts here with at most 16 fields or items. A field inside a field is known there in one
comparison with <, <=, > or >=, and any other test of it belongs in the when itself. Tests joined by
or, or by and behind a not, may stay unknown in the row true, also when they stand in the when. A
row for each test, as in when (first == 3, second == 3), makes them known.

! states a fact the function guarantees about its result, so it names result (V0416):
headroom(level: Percent) = Percent ! result + level == 100. A bare range after ! means the result
lies in it: ! 0..full. A range with fixed ends goes in the result type instead. The build proves a
promise at the Contracts level and above (V0411) and checks it at run time below. Each row of a when
is proven on its own, and the message names the first row that may break the promise. A promise that
names a change parameter speaks of the value it had at the call, for the function and for its
caller.

A public function or type writes every rule its body needs from callers and every promise callers
may rely on, or the build stops with V0414. Inside a module, rules and promises that are not written
are inferred, and a call with known values that breaks an inferred rule stops with V0413 too. A rule
that only one row of a when needs asks its callers for it only where that row can run.
A generic function, and functions that call each other, write the rules their bodies need, since a
call of them is checked before the body is.

### 7.3 Generic functions

A type name of one capital letter in the parameters or the result that is declared nowhere, such as
T, makes the function generic over it, and a small name as the length of a list, as in [T; count],
over the length. A name with a capital letter after in or of, or in the place of a type parameter
that stands for a frame or a unit, makes the function generic over that frame or unit, as in
later(by: Transform\<From, To>, vector: vector3 of U in From) = vector3 of U in To. Such a name may
have several letters, since declared frames and units start with a small one. Where only the result
has the letter or the name, the call takes it from the type its value goes into, as in var level:
Loop\<Level> = make_loop() with make_loop() = Loop\<T>, and stops with V0510 when there is none. A
letter that only the result of a function parameter has, as K in key: (T) -> K, takes the type that
the given function gives. A value with no type of its own, such as 5 or count + 1, settles no T.
Another argument with a type has to, or the call stops with V0506. Each set of types, lengths,
frames and units a function is called with gets its own copy of the code.

### 7.4 Purity

A function with no capability parameter, no change parameter and no atomic value in its body can
have no effect, so it is pure and can run at build time. Calls to Log keep a function pure, because
Log writes only to the debug trace. A value outside a function must be pure to build (V0211).
Stack::carve is the one call with a capability allowed outside a function, because the build carries
it out when it lays out memory.

Capabilities are placed devices, regions, Core, Clock, IOPorts, DMAChannel, Pin, SPI, PWM, Stack,
Allocator, Stdout, Files, Arguments and any type or value with linear in its $ block.

### 7.5 Calls

Every call has parentheses, even with no arguments: f(). There are no named arguments, default
arguments or overloading. A call may take another call as an argument, and a longer chain is written
as named steps, each a value with its type written.

### 7.6 Function arguments

A parameter that takes a function has a function type, as (u8) -> u8. The argument is a named
function or an anonymous one written (a, b) -> expression, whose parameters are patterns and whose
body is no assignment. A function argument is always inlined, may use any name in scope,
capabilities included, and is never stored, returned or called through a variable (V0803). So the
build knows every function that a call can reach. A function whose result holds a linear value goes
only where that result is wanted, so each(list, open) stops with V0215 when open gives one. A reduce
over a linear value wants a function that takes it, as add(take total: Ticket, item: u32) = Ticket,
or V0701. A ret in a function given to each, map, any, all, find, count, keep or reduce leaves the
function where it is written. In one given to a function of your own it stops the build with V0803.

## 8. Claims

```
claims = "$" "{" NL { entry NL } "}"
```

A $ block follows a function body, a reaction or raw interrupt body, a C import, a type, a value or
a placement. It holds every claim and duty about how that declaration is built, placed, reached or
checked, one per line. Deleting an entry never changes what a call with the same arguments computes.
The build carries out or checks each entry and stops if one fails. An entry that has no effect, or
stands twice in one block, stops the build with V0422, and one where it is not allowed with V0423.

On functions:

- public lets the function leave its module.
- vectorized makes the build use vector instructions for the function's loops, or stop with V0421
  and the reason. x86-64 and Arm64 under Linux have them for items of 8 to 64 bits, and a Cortex-M4,
  M7 or M33 for items of 8 and 16 bits. RISC-V and a Cortex-M0+ have none. On a target that has
  them, a function that nothing calls has no code, so the build looks only for a call of Log in its
  loops.
- unroll N and tile N shape the loops. No target acts on them yet, so they stop with V0422.
- kernel builds the function for a GPU (section 20).
- decreases x names the parameter that falls on every recursive call, and depth N allows N calls at
  once (section 11.3).
- cycles N, stack N, bytes N and energy N are limits (section 21.4).
- naked lets the body hold an asm block (section 19).
- consteval makes the function run only at build time (section 21.1).
- region name places the code in that region, as region iram. The build loads it in flash and copies
  it at boot. The region must be one the core runs code from, and may not be the one that holds the
  stack (V0423). The report names the functions and constants in flash that such a function still
  uses.
- phase before_dram marks code that runs before DRAM is ready. No target has DRAM yet, so it stops
  with V0422.

On reactions and raw interrupts: priority N, deadline T, gap T (the least time between two
interrupts), overrun drop, overrun latest or overrun fault, and the limits cycles, stack, bytes and
energy.

On C functions: stack N, the figure of section 22, name "HAL_Delay", the name in C, and public.

On types:

- public lets the type leave its module.
- align N places each value of the type at a multiple of N, which is a power of two (V0423). With N
  above 8 a function can't hold such a value, since its stack keeps multiples of 8 (V0423). A var of
  a reactor, a part of one and a value outside a function can.
- region name places every value of the type in that region. A function keeps its values on the
  stack, so it can't hold a value of a type that lies elsewhere (V0423).
- linear and release f follow each value (section 14.2).
- sealed lets only the module that declares the type build a value of it, as or bits included, or
  write a part of one, such as a field of a layout (V0218). A linear type is sealed in the same way
  unless its block says open.
- kept lets a change to a value of the type stay when the reaction that made it faults (section 12).

On values and placements: public, zeroed, region name, linear, and little, which says that the
value's low byte comes first, as it does on every target. On a value that holds a pin: output,
input, analog, open_drain or two_way for the pin's mode (section 13.6), and interrupt name rising,
falling or both, which names an interrupt line for the pin's edges. An input of the RP2350 or the
RP2040 has the pull up of its pad on. One of the STM32F405 has no pull, so a button there needs a
resistor. On a value that holds a device: pins a, b, which joins those pins to the device (section
13.6).

region name puts the value in that region, and the build copies or clears it at boot. A name that
build.ves does not give stops the build with V0201, a region that is too full with V1602, a var
where no store reaches with V0423, and a dma buffer where no DMA channel reaches with V1005.

A region named noinit is left alone at boot, so its values outlive a reset by the program or the
watchdog. On the RP2350 they are gone after a reset by the RUN pin, which turns the memories off,
and after the USB loader ran, which fills them with zeros. On the RP2040 they outlive the RUN pin
too, and nothing is sure after the USB loader. Such a value takes no first value
(V0422), and its type must hold any bits, since after power on they are random. bool, choices,
floats, lists with a count and types with a rule stop the build with V0412.

On a C import: stack N.

## 9. Expressions

```
expr = literal | name | path | call | expr "." name | expr "[" expr "]"
     | "(" expr "," expr { "," expr } ")" | "[" [ expr { "," expr } ] "]" | record_value
     | "-" expr | "not" expr | expr binop expr | expr "as" Type | expr ".." expr
     | "ref" place | when | wait | "(" expr ")"
path = module_path "::" name | TypeName "::" name
call = ( name | path ) "(" [ arg { "," arg } ] ")"
arg = expr | Type | lambda
lambda = "(" [ pattern { "," pattern } ] ")" "->" expr
```

A type is an argument only to wrap, clamp, bits, the size and range readers, and generators. ref x
gives the addr of a value or field (section 13.5). Name::size gives the bytes a type takes. A bare
case name means the case of the type its place expects, also as an argument of a generic function
where the type of that parameter is settled.

A when in a call may choose between texts and fixed arrays of different lengths. A list that can
change can't stand in such a row (V0806), so each row holds a call of its own.

Where nothing gives a when a type, it takes the type of its first row that has one. A bare number
before that row takes the same type. A case such as Nothing before it does not, so that when needs
its type written (V0506).

## 10. Branching and patterns

```
when = "when" expr "{" NL { row NL } "}"
row = pattern [ "if" expr ] "->" ( expr | assignment | block )
pattern = literal | literal ".." literal | TypeName | TypeName "(" pattern ")"
        | name | "^" name | "_" | "(" pattern "," pattern { "," pattern } ")"
        | TypeName "{" name { "," name } "}" | "[" [ array_items ] "]"
array_items = pattern { "," pattern } [ "," ".." [ name ] ] | ".." [ name ] { "," pattern }
```

when is the only branch, and it always has a subject. Its rows must not overlap (V0301) and must
cover every value (V0302), and the build proves both, so row order means nothing. One row made only
of bare names or _ covers every value no other row covers. A name inside a case takes every value of
that case, so Some(left) overlaps Some(0), and Some(left) if left > 0 does not. A number that the
type of the subject leaves out stops the build with V0501. A text is no pattern, and line == "on"
compares a list with one. When the subject is a choice of range cases, its rows name the cases. A
guard with if counts toward coverage only through ranges the build can prove. if appears nowhere
else in Ves.

A guard asks a question and changes nothing, since rows may be tested in any order. It may read a
var, an atomic value and a device field that a read does not consume. An argument for a change or
take parameter, an assignment to a name from outside the guard, a read of a consume field, send,
wait and ret stop the build with V0305 in a guard, and so does a call of a function that changes an
atomic value, sends or waits.



Patterns are the same in when rows, assignments, for and the parameters of anonymous functions, and
they take their types from the subject. A number or range in a pattern must lie in the subject's
type (V0501), and a range may not start above its end (V0110). A small letter name binds, ^x matches
the value x already holds, and a record or layout matches by field name. Inside a row, the value is
known to match, so a value matching a range row or a range case passes into a type with that range
rule unchecked.

A pattern assignment that can fail faults when it does. At the Errors proof level and above, the
build rejects it unless it is proven to match (V0306).

## 11. Repetition

One form fits each job, and ves fmt picks between equivalent ones. All of them lower to the same
loops, and Ves has no while.

### 11.1 Library functions

A body of one expression that fits on its line uses a library function with a function argument:
reduce, map, each, keep (into a Bounded\<T, n>), find (gives Maybe), any, all, count, sum, min, max,
zip and enumerate. A range a..b is a list of numbers they can take, including both ends; it takes
the type its function argument expects, and a for over a range of bare numbers counts in usize. A
range whose end lies below its start is empty. min and max need a list with an item. enumerate of a
list counts from 0, also for a part such as list[3..5]. A range counts by its own numbers: enumerate
of 3..5 gives 3, 4 and 5, and zip(4..6, list) pairs 4 with list[4].

### 11.2 for

```
for = "for" pattern "in" expr [ "," ( "reduce" name ":" Type "=" expr | "collect" ) ] block
```

A longer body, or one with a when inside, uses for. for item in list { } runs actions. A body that
changes how many items the list holds stops the build with V0523, unless it leaves the loop with ret
right after. for item in list, reduce total: T = init { } gives the value of its last expression as
the next total, and for item in list, collect { } gives an array of its values.

### 11.3 Recursion

Tail recursion with decreases in the $ block covers work where each step consumes a different
amount. The build checks the named parameter falls on every call and the call runs in constant
stack. A recursive call with no decreases stops the build with V0801, and one that is not a tail
call stops it with V0804.

depth N in the $ block allows any recursion up to N calls at once. The calls are counted at run
time, and one more is a fault with V0801. Functions that call each other in a circle need depth N in
one of them (V0801).

### 11.4 wait

```
wait = "wait" expr "within" integer "cycles"
```

wait polls a condition, usually a layout field, and gives Waited: Done as soon as the condition
holds, and Late once the given cycles have gone by. It never gives Late before that, and it looks
once more after them. The condition may change a number, and each look sees what the one before it
changed, but it may not take a linear value (V0521). A wait takes 1 to 2,147,483,647 cycles (V0501).
They are counts of the core's own counter on a Cortex-M3 and larger and on a RISC-V chip, of the
time stamp counter on x86-64 and of cntvct on Arm64. A Linux process on Thumb or RISC-V has none to
read, so the wait counts its passes and may last several times longer. when wait cond within N
cycles { Done(_) -> ..., Late -> ... } is the usual form. wait is the only way to poll hardware.

## 12. Faults

A rule is proven where the build can and checked at run time where a value enters its type
otherwise: through as, outside data, and records built from untrusted fields. A failed check is a
fault and is never silent.

In a reaction, a fault throws away what the reaction changed in the vars of its reactor and what it
would have sent. Memory that a reactor owns through owns, such as the lines of a display, is no var,
and what was written there stays. When its type has a rule, or a part of it has one, that part gets
the value back that it had when the reaction began, so on start never reads a value that breaks the
rule. So two facts that belong together stand in a var. A pool is the exception: the restart fills
it again, whether a var or an owns line holds it. Then the reactor restarts: its DMA transfers stop
and on start runs again, which recovers its journal. build.ves sets the policy as faults = Restart {
limit = 3, within = 1s, then = ResetBoard }, and when a reactor faults more than limit times within
the time given as within, the board does what then says, ResetBoard or Exit. With limit = 0 no
reactor restarts, and the first fault leads to then. A reactor keeps the times of 1024 faults, so a
larger limit stops the build with V1605. The time of a fault is the time its instant began: 0 at
boot, the time a timer was due, or the time the program turned to an interrupt. In a raw interrupt,
a fault resets or halts the board as the policy says.

A fault runs no release function. Before on start runs again, the build brings each output pin the
reactor owns to its boot level, or to the level its $ block names with fault high or fault low,
stops its DMA streams, resets its devices and clears their waiting interrupts. A PWM starts again
with no pulse. Interrupts that the reaction held back come through again. When the board ends by
then, no reaction runs any more, and the build first does the same for the pins and the devices of
every reactor. Bare::exit(code) ends a program in the same way.

A linear value that a fault would bring back stops the build with V1515, and so does one that a
fault would lose when its release function changes something that lasts, such as an atomic value or
the memory of an allocator. It is lost whether a name, a Maybe, a list or a record holds it, whether
it was made for a call whose other argument faults, and also when it has been sent, because a fault
takes back what a reaction sent. A var without a first value loses it too, because on start sets
that var again. The check of overrun fault at the end of a reaction counts here as well. So a region
of an allocator can be held only over accesses that the build proves (section 13.5). With limit = 0
no reactor restarts, and a region can be held over any check. An atomic value that a reaction, or a
function it calls, changes and brings back to its first value before the reaction ends stops the
build with V1515 as well, when a check between the two may fail and on start does not write it in
every row. This holds for a number that add counts up and down again, for a value from before that a
swap or a read gave, and for each bit that set_bits, keep_bits and turn_bits change. An atomic value
may stay different at the end of a reaction, such as a count of events or the step that a job has
reached, and then a fault leaves it as it is.

A change to a value of a type with kept in its $ block stays when the reaction faults. Such a value
is written whole, or V0220. Atomic values, bytes a device has sent, logs and what a commit wrote to
flash stay as well. A linear value of such a type, or one in a place that the reactor owns, would
end twice when a check fails behind its end. So its next value goes into the place before the next
check that may fail, or V1515.

The crash record keeps the address of the fault, the link, the status and the core's fault
registers, and how many faults followed, in the last 64 bytes of the region noinit. The address
leads to the line through the section .ves.faults of the program. The first fault stays until it is
sent, also when a more urgent reactor faults while the record is written. After a reset by the
watchdog of build.ves the record says that the watchdog ran out. The general registers are not in
the record, because they can hold part of a key and the record goes out over a link.

On the next boot, Crashlog::send(records, link) in a reactor's on start sends the record the last
run left over a UART the reactor owns. The port is in the state On, since a record sent into a port
that is off would be lost in silence. The record is cleared once all of it has gone out.

## 13. Hardware

### 13.1 Layouts

```
layout = "layout" "{" NL { lfield NL } "}" [ "states" "{" NL { TypeName "?" expr NL } "}" ]
lfield = { doc_tag NL } name ":" Type [ "big" | "little" ] [ position ] { access }
                  [ "after" flag { "or" flag } ] [ "checksum" name [ "from" name ] ]
                  [ "length" name [ "*" integer ] [ "+" integer ] [ "-" integer ] ]
flag = [ "not" ] field_path
position = "at" ( "byte" | "bit" ) integer [ "width" integer ]
access = "read" | "write" | "acknowledge" [ "0" ] | "consume"
```

A layout describes registers, packets, DMA descriptors and page table entries. A field sits at byte
N or bit N, with an optional width in bits, and a field with no position follows the one before.
Positions may not overlap (V0910), except that a read field and a write field may share one, as a
register that holds the byte received when read and takes the byte to send when written. A width is
no larger than the field's type, and a value written to a field must fit its width (V0501). An
array, a float and a layout always take all of their bits, and any other width stops the build
(V0510). A field
holds a number, a bool, a choice whose cases carry no values and fit its width, another layout, or
an array of these (V0510), also one of a changing length, [T; ..n]. big and little give a wire
field's byte order. A write to a field of a packet that crosses a byte has to cover whole bytes
(V0910). big on a list whose items have more than one byte stops the build (V0510). A bool takes one
bit, also at a byte, and with width 8 it is a byte that holds 0 or 1. Name::size is a layout's
largest size in bytes.

The field that counts an array of a changing length says so with length and the name of the array,
as count: u8 length entries, and an array that no field counts stops the build with V0110. Where the
field counts in another way, the sum says how: size: u8 length payload + 2 counts two bytes more,
count: u8 length registers * 2 counts the bytes of 16 bit numbers, and last: u8 length items - 1 is
the number of the last item. What a program writes to that field may not be more than the array has
room for (V0501).

A field with no position behind such an array lies right behind the items that are there, so it
moves with their count. The counting field then stands in front of the array, and no field behind it
has a position (V0910). A field with a position, as last: u8 at byte 9, stays there, and the array
in front of it keeps its whole room.

checksum names the check computed over the bytes in front of its field, as crc8, or a function of
the program. checksum crc8 from kind begins at the field kind, which has to start at a whole byte in
front of the check (V0910). A frame of a radio receiver:

```
type Frame: layout {
    address: u8
    size: u8 length payload + 2
    kind: u8
    payload: [u8; ..60]
    check_byte: u8 checksum crc8 from kind
}
```

A field is read and written unless it says read (read only, V0907 on a write), write (write only,
V0908 on a read), acknowledge (writing 1 clears it), acknowledge 0 (writing 0 clears it) or consume
(reading clears it). read write says both, and read acknowledge is a flag that code reads and clears. A layout with one of these marks, or with a place of its own, holds registers. In another
layout it starts at a multiple of 4 bytes (V0910), and the items of an array of it do too. after names the
flag a field waits on: data after status.received, or after not status.busy for a flag that falls.
Reading data before a wait on that flag stops the build with V0901. Where or joins several flags,
one of them is enough.

One wait stands for every read that follows it on that path, as for the words of a digest, until a
write to the device or a call that is given the device to change. A loop whose later rounds would
read after such a write waits inside the loop. A consume field takes one wait for each read, since
the read clears it.

### 13.2 Register access

A register of several fields, such as usart.status, is a part of its device, so no name keeps it
(V0703). Code reads its fields one by one, or passes it to a function with a parameter of its type,
which gets the address of the register. A layout without marks and an array of numbers have no such
address to give, so a function or a name that takes them whole from a device stops the build with
V0703. A loop over the array reads each item once.

Every register access happens once, in order, and reaches a whole word of 32 bits. A field that
reads a number its type has no room for, or no case of its choice, is a fault with V0412. A write to
a field that fills its word is one store. A write to a field that shares its word reads the word,
changes the bits of the field and stores it. The other flags of that word get the number that leaves
them as they are, 0 for acknowledge and 1 for acknowledge 0, and a field that is only written gets 0.
A write to a flag stores the word without reading it, unless an ordinary field shares the word and has
to keep its value. Around a flag that a 0 clears, bits that no field covers get a 1 in such a store.
Reading, changing and writing a flag stops the build with V0902, and writing it with the number that
leaves it as it is with V0917. A read of a word holding a consume
field must use that field, or the build warns with V0903. Reading a consume field changes the
device, so it needs the capability through change (V0911). A write to a field that shares its
register with a consume field stops the build with V0914, since it would have to read the register
first. Reserved bits keep their value. On a chip, a reaction that has a check which can fail waits
at its end until its writes to devices have arrived, so a bus fault that one of them causes counts
as a fault of that reaction. port.control = USARTControl { receive = true, ... } with every field
that can be written is one store of the whole register, for a register where each store does
something or where fields belong together. A field that is left out stops the build with V0210, and
bits that no field covers become 0.

### 13.3 States

A layout may end with states, one per line, each a case name and a rule over the fields: Off ?
control.enable == false. USART in On is then a type, and the build proves from the field writes that
a function returns the state its result names. A change parameter with in keeps its state: the
function proves it at its end and at every ret, since its caller goes on in that state. A function
that leaves the device in another state takes it without in. A round of a loop may leave the state
and keeps it for the next round when it later writes the field back in the same block, with a written
value such as true. A placed device starts in the state its reset values give. Passing a device in
the wrong state stops the build with V0905.

### 13.4 Placement

usart1: USART at 0x4001_1000 places a type at an address and creates its capability, for a device or
a single register. A name bound to a placed layout is its capability, and assigning a field writes
the register. Writing needs the capability through change, take or a reactor's owns; a plain
parameter only reads (V0909).

Programs reach devices by name through the chip module (section 13.6). A placement over a device of
the chip module stops the build with V0915. The target library gives the clocks, such as core_clock
and apb1_clock.

### 13.5 Addresses and raw memory

addr is the one address type: a raw machine address with no pointed to type, never a number you do
arithmetic on (V0912). ref x gives the addr of a value or field. The build rejects an addr outside
the regions in build.ves and the target's device map with V0906.

Raw memory is read only through a Region capability. Memory::read(region, address), read_at(region,
address, index), read_bytes(region, address, size) and read_array(region, address) return untrusted
values, and a read takes its type from the typed name it lands in. A value that the type has no room
for, such as 200 for u8 ? 0..100, 9 for a bool or a float that is no number, is a fault with V0906
at the read. A type that is linear or sealed can't come from raw memory (V0510, V0218), nor can a
choice whose cases carry values (V0412), and neither can a field of a layout or a journal be sealed
by another module. Memory::view(region, address, count, function) lends memory to a function
argument as an untrusted view, whose items take any bits, as u8 does, or V0412.
Memory::write(region, address, value) writes through a region, and a value with a secret in it stops
the build with V1102. Memory::write_all(region, address, list) writes the items of a list one behind
the other, several bytes at a time. Memory::fence(region) keeps every access before it ahead of
those behind it on every target, as memory that a device reads at the same time needs. A read or a
view that touches the secret part of a static value, a journal with a secret field or the stack of a
program that holds a secret is a fault with V0906. An access that leaves the region, does not suit
the type, or writes over a value, the code or the stack of the program is a fault with V0906. On
Linux the region ram holds every address, so an access where the process has no memory ends the
program with signal 11 and no message. An access keeps no check when the build can prove it: the
region comes from Allocator::get in the same function, the address is its start and an offset, and the
offset and the value fit the size asked for, as in Memory::write(space, bits(space.start +% 8,
addr), 5 as u32) with a space of 64 bytes. Memory::fill_after(region, address) clears the region
from an address on, up to the first byte the program uses. A field is never read straight through an
addr (V0913).

Boot::entry(region, raw) gives Some(entry) when a vector table lies at the raw address, with a stack
and a first instruction that fit the region. Boot::jump(core, entry) jumps to it with the vector
table and stack reset. It takes no addr (V0510), and only Boot::entry makes an entry (V0218). An
image that begins with a header has its table behind it. Boot::halt(core) stops the core.

Boot::jump stops all DMA transfers first, and a channel that does not stop is a fault with V1006. In
a program that holds secrets it then clears every secret in a value, the stacks and the registers. A
journal, a constant and a value in the region noinit stay.

Layout::view(bytes) checks length, fields and checksum, copies the bytes and gives Checked. The
bytes reach at least to the end of the last field, and an array whose end moves takes only the items
that its field counts. Bytes behind the packet stay unread.

Packet { kind = Run, speed = 90 } makes a value of a layout. It names every field but a checksum and
a field that counts an array, since those follow from the others (V0210). Packet::pack(packet) gives
the value as bytes and fills in each checksum, so Packet::view takes them back. The bytes are [u8;
n] with the size of the layout, or Bounded\<u8, Packet::size> with the bytes that are there when the
end of an array moves. Bits that no field covers are 0 in a value that names its fields, and a value
that came through view keeps those of the bytes it was read from. The bytes are secret when a field
is.

### 13.6 Chips and boards

A chip module holds a layout for each kind of device, with full field names, a placement for each
device, a Pin value for each pin, such as pa5 and pc1, the interrupt lines, each DMA stream as a
DMAChannel, and the clock enable bit that powers each device. The library has the chip modules of
the STM32F405, the RP2350 and the RP2040.

A board module names one board's pins and wiring on top of its chip module, such as the LED, the
console UART and the buttons. Each name moves a pin or device out of the chip module and says in its
$ block how the build sets it up:

```
module Boards::FeatherF405 {
    led: Pin = pc1 $ {
        public
        output
    }

    console: USART = usart3 $ {
        public
        pins pb10, pb11
    }
}
```

build.ves picks the board with board = FeatherF405, and the board names its chip, so the target
follows. Code reaches the picked board as Board, as owns led: Pin = Board::led, so a program builds
for any board that names the same things. A program may declare more wiring of its own the same way,
as radio: USART = usart1 $ { pins pb6, pb7 }.

The build turns on the clock of every chip module device a program uses, sets every pin mode, joins
every pin a pins entry names to its device, and enables every interrupt line a pin names, all at
boot before any on start runs. So no program writes clock or pin registers. A pin that can't serve
its device, or a pin or device with two uses that can't both hold, stops the build with V0915. A
project for a chip with no chip module names a core target in place of a board, such as target =
CortexM4, which gives the CPU's instructions and no chip module. It writes its own layouts and
placements and turns on its own clocks and pins, and its device map is the peripheral and system
address ranges of the core's architecture. A name a program declares never reuses a name from
build.ves or the chip module (V0202).

A line of Log is put together first and goes into the port as a whole, so the line of a more urgent
reaction comes before or behind it. Lines that are not whole yet share 512 bytes on the Pico 2 and
128 on the Feather, and one that finds no room leaves in pieces. On the Pico 2 up to 4096 bytes wait
until a program on the host opens the port. When there are more, the oldest lines give way, and the
host reads lines lost: 12 and then whole lines. A line that is on its way when the host reads too
slowly can end early, and it counts as lost. So does a line that a fault cuts while it is written,
and all lines before it still leave.

Bare::time_now() gives the nanoseconds since the start as a u64 on every board, and
Linux::time_now() for a process. The RP2350 and the RP2040 count whole microseconds.

An output pin may name its level at boot, as output high, and its level after a fault, as fault high
or fault low. GPIO::high(pin), low(pin) and toggle(pin) set an output, and GPIO::read(pin) reads a
pin.

Two entries are for a line that another device drives too. A pin with open_drain never drives the
line high: GPIO::low(pin) pulls it low, GPIO::high(pin) lets it go, and GPIO::read(pin) says what is
on it. It is let go at boot and after a fault. A DHT22, 1-Wire and MDIO work with it, and the line
needs a resistor to the supply. The RP2350 and the RP2040 turn on the weak one of the pad.

A pin with two_way listens at boot and after a fault. wire = GPIO::drive(data, true) takes the pin
and drives it, GPIO::set_level(wire, false) sets its level, and it listens again where wire ends or
where GPIO::listen(wire) takes it. The name data is away meanwhile, so no line can read the answer
while the program still drives (V0521). Setting the level of a pin that listens stops the build with
V0915, and so does driving a pin without two_way. Where a function hands on a pin that the build
does not know there, the program tests it and faults with V0915. Both kinds of pin may name an
interrupt.

The STM32F405 has a type Encoder for the steps of a wheel: Encoder::start(encoder) starts one and
Encoder::moved(before, after) gives the steps between two readings.

PWM::start(servo, 20ms) starts one pulse every 20 ms on a PWM, and PWM::set_pulse(servo, 20ms,
1500us) sets how long each one is. A pulse longer than its period stops the build. Every whole
microsecond comes out exact in periods of up to 65 ms, and PWM::pulse_reached(20ms, high) tells the
nearest length for any other time. On the RP2350 and the RP2040 a PWM is a pair of pins, set_pulse
sets the even one and PWM::set_second_pulse the odd one.

A device that is cut off in a transfer can hold the data line of an I2C bus low. I2C::start(bus,
clock) then frees the bus with up to nine pulses of the clock and a stop, and I2C::free_lines(bus)
does it later and says whether both lines are high again. A device may hold the clock line for 20 ms
in front of each byte, and I2C::set_longest_wait(bus, 5ms) chooses another limit from 100 us to 100
ms.

An SPI bus starts at 1 MHz. SPI::set_speed(bus, 400_000) sets the fastest speed that is not above
the one asked for, at any time, and SPI::speed_reached(400_000) tells it. It starts in mode 0, where
the clock rests low and its first edge reads a bit. SPI::set_mode(bus, 1) sets one of the modes 0 to
3, and the data sheet of a device names the one it needs.

The library has the boards Adafruit Feather STM32F405 Express, as FeatherF405, Raspberry Pi Pico 2,
as Pico2, and Raspberry Pi Pico, as Pico. It also has three machines of the emulator QEMU: virt with
a RISC-V core, as QemuVirt with 32 bits and as QemuVirt64 with 64, microbit with a Cortex-M0, as
QemuMicrobit, and q35, a PC with an x86-64 processor, as QemuPC. Section 13.8 tells what is
different on a Pico.

A build for a PC leaves two files: build/program, which QEMU starts with -kernel, and
build/program.efi, which UEFI starts. The module Boards::QemuPC tells how both begin.

A project may describe a board of its own. With board = Rover the build looks for a board of the
library first, and then for the module Boards::Rover in src/boards/rover.ves. That module names its
chip with use Chips::RP2350, and holds pins and devices as a board of the library does. last_pin: u32
= 29 gives the number of the last pin that the package has, and a higher one stops the build with
V0915.

left_edge and right_edge give the print beside the contacts on the edges of the board, with a space
between two of them, for a drawing of the board (section 25). A contact leads to the pin of the chip
with the same name, as GP0 to gp0, and where the print differs the pin stands behind an equals sign:

```
left_edge: [Bounded<u8, 64>; 2] = [Bounded("TX=gp0 RX=gp1 GND"), Bounded("GP2 GP3")] $ {
    public
}
```

The Pico 2 lights its LED on pin 25 while the clocks start, and flashes it for ever after a fault
that ends the program. A program that names gp25 anywhere has that pin for itself, so the light stays
away from it. A board of a project has no such light.

### 13.7 The Linux target

target = LinuxX86_64 builds an x86-64 Linux program that runs as a process. It has no board, no chip
module and no interrupt lines, so on interrupt and raw interrupts stop the build with V1506. The
target gives stdout, a Stdout capability for the process's standard output, and the Linux module:
Linux::write(out, byte) writes one byte, and Linux::exit(code) ends the process with that exit code
and never returns. A process may run X86::crc32c, and X86::outb stops the build (section 19, not yet
confirmed).

The entrance is the on start of the reactors, first those of the entry file and then those of the
modules in the order of their paths, as on every target, and on every runs on the process clock. A
program that should end calls Linux::exit; without it the process waits for the next timer, as a
board does. Log writes its lines to standard error. The target gives one region, ram, the process's
memory, so build.ves declares none (V1605), and the bounded allocator takes ram. That region spans
every address, so a program that names ram and reads raw memory gets one more system call at its
start. An access where the process has no memory then faults with V0906, prints the address and ends
the process with exit code 1. The image is an ELF program, ves run starts it, and a fault policy of
then = Exit ends the process with exit code 1 (may change).

```
hex_digit(nibble: u8) = u8 ? nibble <= 15 {
    when nibble {
        0..9 -> 0x30 + nibble
        10..15 -> 0x57 + nibble
    }
}

nibble_at(value: u64, index: u8) = u8 ? index <= 15 -> wrap(value >> (index * 4), u8) & 0x0F

send_hex(change out: Stdout, value: u64) = none {
    each(0..15, (index) -> Linux::write(out, hex_digit(nibble_at(value, 15 - index))))
}

reactor Main {
    owns out: Stdout = stdout

    on start {
        send_hex(out, 0x1234)

        Linux::exit(0)
    }
}
```

That file is src/main.ves, and it prints 0000000000001234 and ends. Its build.ves:

```
build: Project = Project {
    entry = "src/main.ves",
    target = LinuxX86_64,
    image = Image { format = ELF },
    proof = Contracts,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
```

The kernel can stop a process at any time, so Timing can't be reached on LinuxX86_64 (V1604), and
fields that only a chip uses, such as energy, power and watchdog, stop the build with V1605.

LinuxThumb, LinuxCortexM0, LinuxArm64, LinuxRISCV64 and LinuxRISCV32 build the same programs for
other processors. LinuxCortexM0 uses no instruction outside of ARMv6-M. Beside stdout a process has
stderr, stdin, files and arguments. Linux::argument_count(arguments) gives the number of arguments.
Linux::read_file(files, path, list) adds the bytes of a file to a list and gives false when it can't
or when they don't fit, and Linux::write_file(files, path, contents, runs) writes one, where runs
says whether it is a program.

### 13.8 The Cortex-M0+ and the RP2040

target = CortexM0 builds for a Cortex-M0 or M0+, and board = Pico for the RP2040 on a Raspberry Pi
Pico. [pico.md](pico.md) tells how a program gets onto that board. Every rule of the language holds
there. The core has fewer instructions, so some things cost more:

- The library calculates floats, products of 64 bits and divisions. The RP2040 divides 32 bit
  numbers with the divider beside its core, and interrupts wait some 20 cycles meanwhile.
- An atomic add, set, clear or swap holds every interrupt back for a few instructions.
- The core has 4 priorities. The build ranks the numbers that the interrupts and the timers of a
  program use onto them, and a fifth stops the build with V1514. The log leaves below all of them.
  In a program with three or four priorities it shares the least urgent one, so it waits for the
  reactions there. While a reaction runs that less urgent ones must wait for, the program turns
  their lines off one by one, since the core has no register for it.
- An access to an address that is no multiple of its size faults on this core. So a layout with a
  field at an odd place is read and written byte by byte. A list of such a field can't go to a
  change parameter and stops the build with V0916. Copy it into a name first.
- An asm block with an instruction that the core does not have stops the build with V1203. An
  archive of C code has to be built for ARMv6-M or ARMv6S-M, or it stops the build with V0807.
- No table of cycles is known for the core, so limits on cycles, energy and deadlines stop the build
  with V0420, V0426 and V0427. Limits on stack and size work.

On the RP2040 a wait of N cycles counts with the timer SysTick, so a program there has no use of
SysTick for itself. The first 256 bytes of the flash hold the boot stage that the chip's ROM loads,
and the vector table of the program stands behind it at 0x1000_0100. Boot::entry wants that address
for a program in its own region.

The USB port of the RP2040 has two errata, and both cures are part of the log and of the network
card. A packet of data that is ready in the last 200 us of a frame waits for the next frame, so it
leaves up to 0.2 ms later. After a pause in the log the port first counts up to three frames. The
revisions B0 and B1 take pin gp15 for about 0.8 ms after each reset of the bus. A program or a board
that names gp15 keeps the pin, and then such a chip may not show up beside a busy device at the same
hub.

DMA has the channels dma0 to dma7. The other four keep circular transfers going, one for each two
channels whose numbers are 4 apart. When both of them run a circular transfer, the second faults
with V1006.

## 14. Memory and capabilities

### 14.1 Static memory, pools and the allocator

Memory is the stack, static values and Pool\<T, n>, whose T is a dma type. Pool::get(pool) gives
Maybe\<T>, and Pool::give(pool, item) returns an item. Giving an item to another pool is a fault
with V0704. A pool never moves: nothing assigns it after its first value, takes it or exchanges it
(V0703). There is no heap and no arena, except one bounded allocator for sizes known only at run
time, declared in build.ves with its total size: scratch: Allocator = Allocator { region = sram,
size = 16KiB }. Allocator::get(store, size) gives Maybe\<Region>, and the Region must go back
through Allocator::give(store, space) on every path.

A buffer from a pool has a fixed name. A var takes it over, and the program changes the var:

```
type Frame: dma [u8; 32]

frames: Pool<Frame, 4> $ {
    zeroed
}

reactor Main {
    owns store: Pool<Frame, 4> = frames

    on every 100ms {
        when Pool::get(store) {
            Some(frame) -> {
                var filled: Frame = frame
                filled[0] = 1
                Pool::give(store, filled)
            }
            Nothing -> Log::warn("no frame left")
        }
    }
}
```

A reactor may hold a buffer in its state between two reactions, and exchange(held, Pool::get(store))
puts the next one in and gives back what was there. After a fault each owns line holds its own
buffer again, a var goes back to its first value, and each pool of the reactor is full. With kept in
the $ block of Frame, a var held: Maybe\<Frame> = Nothing keeps its buffer over the fault, and any
other name that would keep one stops the build with V1515. So does a buffer in the state of a
reactor that has a port for buffers and may fault.

### 14.2 Linear values and release

Frames, devices, DMA channels, clocks, pins and any type or value with linear in its $ block can't
be copied (V0703), move by take, and must be given back or moved on along every path; one still held
when its path ends stops the build with V0701. A type with release f in its $ block has f called at
the end of every path that still holds it, and the report lists each call. f takes the value and
returns the linear values it held, which go back to the names they came from; where those names are
out of scope the build asks for an explicit call with V0702.

Owned memory has one owner. A list and one of its items, a record and one of its fields, or one
value under two names count as one capability and stop the build with V1503, in two reactors and in
one. A pin, a channel and a device keep their name, so an assignment that would give one another
stops with V0213.

A linear value made for a call, a tuple, a list or a record is held until the whole is made. A ret
in a later part runs its release, or stops the build with V0701 where the type has none.

A linear value in a list leaves it only through exchange(place, next), which puts next in its place
and gives back what was there, or through Bounded::take_last(list). An output that sends linear
values joins one input.

A pointer that knows its length is a record of start: addr and length: usize with the rule ?
length > 0, read through a Region.

### 14.3 Stacks

Stack::carve(region, size) carves a Stack capability from a region of build.ves or ram on Linux,
outside a function or once in on start. CPU::on_stack(core, stack, function) runs a function that
takes and gives nothing on it, and the build proves that function's stack fits, or V0424. Stack use
is the sum over the longest chain of calls and over the interrupts that can stand on top of each
other. On a chip the stack lies below the values of the program and grows away from them, and the
build stops with V1602 where the two do not fit their region.

### 14.4 Virtual memory

No target has page tables yet, so the MMU module does not exist.

## 15. DMA

DMA::start(channel, buffer, source, count) moves the buffer into a token after the cache clean. when
wait token within N cycles gives Done with the buffer after the cache invalidate, or Late with the
token still held, and DMA::abort(token) stops the transfer and returns the buffer. DMA::halt(token)
stops it as well and returns the buffer with the number of items that moved. DMA::send(channel,
buffer, target, count) moves a buffer to a device the same way. A token is linear, so one that is
still held when its path ends stops the build with V0701. Touching a buffer while a token holds it
stops the build with V1001. That also holds in every other reaction for a buffer that on start gave
to DMA, and no other reaction may end with a buffer away. DMA controller registers are reachable
only through DMA (V1002), and a DMAChannel has no fields.

A reactor may hold a DMA token as state, so a transfer begins in one reaction and ends in a later
one while the core sleeps in between:

```
type Block: dma [u8; 64] $ {
    region sram
}

block_memory: Block $ {
    zeroed
}

reactor Listener {
    owns port: USART = port_line
    owns channel: DMAChannel = dma1_stream1
    owns block: Block = block_memory
    var receiving: DMAToken<Block>

    on start {
        receiving = DMA::start(channel, block, ref port.data, 64)
    }

    on every 10ms {
        came = DMA::abort(receiving)
        first = validate(came[0])
        Log::info("the first byte is {first}")
        receiving = DMA::start(channel, came, ref port.data, 64)
    }
}

port_line: USART = usart3 $ {
    pins pb10, pb11
}
```

abort gives the channel back as well, and the reaction fills the var again before it ends. A reactor
with several such vars, as SPI needs to send and receive at once, keeps each var on the channel that
on start gave it. A reaction that leaves another one there stops the build with V1001.

DMA::send(channel, frame, ref line.compare, 18) gives each of 18 periods of a PWM a pulse of its
own, as DShot, infrared and strips of lights need it. An item is a compare value, which
PWM::compare_for(period, high) works out, and it counts from the end of the period in which DMA
wrote it. The last item stays, so a frame ends with 0. On the RP2350 and the RP2040 any channel
serves any PWM. An item of 2 bytes goes to both pins of the pair, and one of 4 bytes holds the value
of the odd pin in its upper half. On the STM32F405 pwm1 takes dma2_stream5, pwm3 dma1_stream2, pwm4
dma1_stream6 and pwm8 dma2_stream1, all with items of 2 bytes. pwm2 takes dma1_stream1 or 7 and pwm5
dma1_stream0 or 6, with items of 4 bytes.

DMA::circular(channel, buffer, source) starts a transfer that never stops: each time DMA finishes
half the buffer, the reactor's on dma half or on dma full reaction runs with that half lent as a
view, while DMA fills the other half. A dma reaction whose token no DMA::circular sets stops the
build with V1003.

The chip module knows which channel serves which device. A channel with no wire to the device, or
items of another width, stops the build with V1004, and a buffer in a region that no channel reaches
with V1005. At run time a start on a channel that still runs is a fault with V1006, and a transfer
the controller stopped with an error one with V1007.

## 16. Information flow

untrusted T marks outside data: register data fields, received bytes, values from C and raw memory
reads. It can't index (V1101), size (V1103), point or branch (V1104) until a layout view or validate
accepts it, and validation copies the bytes first so DMA can't change them. It is no address either
(V1105). A result worked out from it is untrusted too, also one that an instruction gives.
validate(value) accepts an untrusted value as it is.

secret T marks keys. No branch (V1102), index, early exit or fault may depend on it, and the check
runs on the final machine code against a table of data independent instructions for each core.
declassify(value) is the one way out of secret. A secret never goes where a plain value is asked for
(V1102) nor into the text of a Log call (V1106), and arithmetic on a secret float stops the build
with V1102. == on two secret lists reads every item. A generic function takes secret and untrusted
values as well: its type T carries the mark, and a line in it that branches on such a value stops
with V1102 or V1104. A change parameter has to agree with its argument on both marks. A length, the
end of a range, a tag, the cycles of a wait, align, a text and a row ^name take no secret (V1102). A
number the build fixes, such as a length, is not from outside (V1103), and it is no var and no
atomic value (V0201). The report lists every validate and declassify.

When a function that touches a secret returns to one that does not, the build clears the registers
and the stack it used. Where that stack has no known size, the build stops with V0424. A value that
moves leaves no secret in its old place. A var of a function that has ended may stay on the stack
until the reaction ends or the call that brought in the secret returns.

## 17. Reactors and interrupts

```
reactor = "reactor" TypeName "{" NL { member NL } { reaction NL } "}"
member = { doc_tag NL } ( "owns" name ":" Type "=" expr
       | [ "ghost" ] "var" name ":" Type [ "=" expr ]
       | ( "input" | "output" ) name ":" Type
       | "?" expr )
reaction = { doc_tag NL } "on" trigger block [ claims ]
trigger = "start" | "every" quantity | "interrupt" name | "input" name "(" pattern ")"
        | "dma" ( "half" | "full" ) name "(" name ")"
raw_interrupt = "interrupt" name block [ claims ]
connect = "connect" TypeName "." name "->" TypeName "." name
```

Reactors and raw interrupts are the only concurrency. A reactor owns its capabilities and state, its
reactions never overlap, and reactors share nothing but atomic values and talk only through ports.
Two reactors owning one capability stop the build with V1503, and so do two that own parts of one
device whose reset would reach both. A reaction that touches another reactor's state stops it with
V1501.

owns usart: USART = usart1 takes a capability for the reactor and writes its type, as every value
does, and a reaction uses what its reactor owns without passing it. A var's first value may not use
the reactor's capabilities, or V0212; a var that needs them leaves off = and on start sets it. A var
with no = must be set by on start on every path, or V0209. One that nothing changes warns with
V0223, and the help names a new name that takes its first value from it, since a slip of one letter
makes one. A ghost var exists only for proofs and costs no bytes. Only rules and other ghost values
read it, or V0219. A ? rule on the reactor holds after every reaction, and the build tests it on the
first values. At the Contracts proof level and above the build stops with V1505, at the closing
brace of the reaction, where it can't prove that; below Contracts the rule is checked at the end of
each reaction, and a broken one is a fault.

Interrupt line names form their own set, used only after interrupt, so usart3 names both a device
and its line. on start runs when the reactor starts and after every restart, and the state a device
is left in there is the state every other reaction sees. on every 1ms runs on a timer, on interrupt
name runs on that interrupt line, on input port(value) runs when a value arrives, and on dma half
and on dma full run for a circular transfer. send(port, value) puts a value on an output port.
connect Link.commands -> Motor.commands joins an output to an input of the same type, or V1504; in a
connect line a dot names a reactor's port.

An output may feed several inputs. An input takes one output, or V1507, and has a reaction, or
V1509. A value sent on an output joined to nothing is dropped, and a linear one stops the build with
V0701. A reactor has one on start and one reaction for each input, or V1512. Reactions that can send
to each other in a circle within one instant stop the build with V1510.

An input holds as many values as its sender can send in one instant, and its reaction runs once for
each, in order. When an interrupt sends, the reaction that reads says with overrun what happens to a
value that finds the input full, or V1508. A send never faults its sender.

A reaction works on a copy of the state and writes it back at its end, so a fault leaves the state
as it was. The build works out the order of the reactions, so the program keeps no queue of events.
Reactions that are ready at the same instant run by priority, then in the order of the reactors,
then in the order of the source. All that one reaction sends arrives at the same instant, when the
reaction ends.

Priority 0 is the most urgent. An interrupt reaction with a smaller priority number interrupts one
with a larger number, unless both belong to one reactor. Then it waits. A timer or an input with a
smaller number than an interrupt, a timer or an input of another reactor preempts it in the same
way, and one without a number is less urgent than all with one. Reactions with the same number
never interrupt each other, whatever triggers them. A timer or an input that is less urgent than
every interrupt runs below them all. Each level that preempts, or that a timer or an input shares
with an interrupt, takes a spare interrupt line of the chip. A program has at most
four such levels, and one more stops the build with V1514. Under Linux there are no such lines, and
the numbers only put the timers and inputs in order. On the Pico and the Pico 2 the log goes out over
USB, and the interrupt of that port is less urgent than every one of the program.

A timer that preempts costs more at each beat. On the Pico and the Pico 2 the first three levels
with timers take alarms 1 to 3 of the first timer, which come at the exact time. A beat takes about
120 cycles on the Pico 2, and about 80 for a timer without a number. An alarm whose line the program
uses itself stays with the program. On a chip without such alarms, and for a fourth level, the line
comes up to 9 microseconds early and waits for the exact time, and what is less urgent stands still
meanwhile.

deadline T is a limit on the time from the trigger of a reaction to its end. A timer is triggered
when it is due, an interrupt when its line starts to wait, and an input when its sender commits the
value. The build works out the longest time and stops with V0427 when it is over T or has no limit.
Every interrupt that is as urgent as the reaction or more urgent needs a gap, and a timer or an
input below the interrupts needs one on all of them. A trigger inside the gap of its own line waits
for the end of the gap, so that deadline has to be longer than the gap, unless overrun drop forgets
such a trigger. gap T keeps an interrupt line off when a trigger comes sooner than T allows. That
trigger waits, and later ones in the same time join it.

overrun says what happens to a trigger that arrives while its reaction still runs: drop skips it,
latest keeps the newest, and fault restarts the reactor of that reaction with V1511. A reaction with
overrun fault sends its values once it has ended in time, and a restart drops the turns its timer
has missed. With no entry a late timer runs once for each period it missed.

The same inputs at the same times give the same run.

The build makes the vector table from the reactors and raw interrupts and enables each interrupt
line they use. With nothing ready, the core sleeps until the next interrupt.

A raw interrupt is for hard timing. It runs outside the order of the reactions, owns nothing, has no
ports, and touches only atomic values and Log, or V1502.

An atomic value is a number the processor reads and writes in one step (V0510). The Atomic module
reads and changes it. read(value) gives it and write(value, next) sets it. swap(value, next) and
read_and_add(value, amount) change it and give the value from before. add, set_bits, keep_bits and
turn_bits change it and give nothing. A value that is read and then written while another reaction
may change it in between stops the build with V1513, and Atomic::swap(pulses, 0) does both in one
step. Within one run a read followed by write stops wherever another reactor changes the value, also
where nothing can come between, since a more urgent reaction may call the function later. A swap
whose result is dropped counts as a write where something more urgent changes the value, as do
keep_bits with a mask of 0 and set_bits with a mask of all ones.

A later write that rests on an old number stops with V1513 too. The number comes from a read, a swap
or a read_and_add of the same value, and the write puts in what is worked out from it, or what a
when over it picks. A number from a plain read or a read_and_add counts also when it only decides
whether the write runs, alone or beside a fresh read, as in last > 5 and Atomic::read(hits) > 5.
Where a read_and_add is tested for the very number that the write puts back, it is a lock and
passes. A var may keep the number for the next run of its reaction or for another reaction, or a
message may carry it through a port, and the rule still holds. The change between may then also come from a reaction of the same
reactor that neither keeps the number nor writes it back.

An add by the reaction that keeps the number, or by the one that writes it back, is not looked at.
Atomic::read_and_add gives the number from before the add and makes both one step.

The result of a C function and what it puts into a change parameter count as made from every
argument the function got.

turn_bits with a number that rests on an old read stops too, unless the other reactions only set or
turn bits. keep_bits stops where its mask lacks a bit only because an old read lacked it, and another
reaction may set that bit, as in Atomic::keep_bits(flags, seen & 0xFFFF_FFFE). set_bits stops where
its mask has a bit only because an old read had it, and another reaction may clear that bit. The mask
seen ^ 0xFFFF_FFFF clears the bits that were seen and no others, so it builds. After a read, a mask
that a when picks counts as a write if one of its rows gives 0 to keep_bits or all ones to set_bits,
and something more urgent changes the value. A mask worked out in any other way builds, also if it
turns out to be 0 when the program runs.

Where something more urgent changes the value, a write behind a swap stops if the swap may have
given the very number it put in, since another then holds the value, and so does a second write
behind the one that gave the value back.

Programs of these five kinds lose nothing and build:

- A swap takes a lock, and a write in the row where it was free gives the lock back.
- The result of a swap is used, so the program holds the number it replaced.
- A var keeps the result of a swap and the same run writes it back, where nothing more urgent
  changes the value.
- A swap puts in a kept number that a when has just compared with a fresh read of the value, where
  nothing more urgent changes it. A clock that only goes on works in this way.
- A var keeps a number for the next run, and other reactors change the value in on start alone.

Two atomic values are read one after the other. When one more urgent reaction or interrupt changes
both in the same run, it can come between the two reads, and a number made from both then fits no
moment. The build warns with V1516 at the place where the two come together in one number or
comparison, also through names, vars and functions. A port that takes a record gives both from one
moment. One atomic value that holds both is read in one step. The program may also read the first
one again behind the second and use them only when it has not changed, or do the same with a value
that the interrupt changes each time.

These stay quiet: two values that go to the log or to different places, a test of each joined with
and or or, a value that only decides whether the other is read, values taken with swap or
read_and_add, and two reads in one stretch between CPU instructions that hold interrupts back, as
Arm::cpsid(core) and Arm::cpsie(core) do. A reaction on a Cortex-M that can end while they are held
back stops the build with V1517, since no reaction would run after it.

Every reactor runs on core 0. The watchdog in build.ves is fed only when every reactor it requires
ran in its period. A required reactor needs an on every that is shorter than the period (V1606). The
longest period is 22 seconds on the STM32F405, 16.7 seconds on the RP2350 and 8.3 seconds on the
RP2040.

## 18. Journals

```
journal = "journal" "in" name "version" integer "{" NL { jfield NL } { migration NL } "}"
jfield = name ":" Type "=" expr
migration = "migrate" "from" integer "{" NL { "old" name ":" Type NL } { assignment NL } "}"
```

A journal keeps a record through power loss. All journals of a region write one after the other into
the last sectors of that region, each record with a CRC, and a new record never touches an earlier
one. Every field has a default and is a number, a bool, a choice without values or an array of them,
and its type has no rule but a range (V1801). A secret field goes to flash as it is, and an old
value stays readable there until its sector is erased. Journals that do not fit the sectors of their
region stop the build with V1802, and so does a journal whose record takes more than 4096 bytes of
flash.

Name::recover(region) at boot gives the last record that was kept, or the defaults.
Name::condition(region) says where that value comes from, as Journal::Found: NeverWritten, Current,
Migrated, Newer, Older or Lost. Name::commit(value, region) writes one at an explicit point and
gives Kept, Full or Failed. A commit whose result nothing reads faults with V1805 when it kept
nothing. Journal::prepare(region) erases a sector ahead of time, so a later commit finds room. Each
takes the region that the journal names. The build follows a region through the functions it is
passed to and stops with V1804 at the call that gives another one.

When the power fails, recover in a later start gives the last value whose commit had returned, or
the one that was being written. Once it gave one of the two, it gives the same one until the next
commit. An older program that starts on the record of a later one gives its own last value, and says
Newer. The later program finds its record again as long as the older one commits nothing to it.

migrate from N runs at boot on a record that version N stored, and old names that record. The block
says how the two versions differ, and a field without a line in it keeps its value:

- old limit: u8 gives a field the type it had then, or names a field that is gone.
- _ = old.limit says that the value of a field that is gone goes with it.
- limit = old.limit * 40 gives a field its value from the old record.
- fan = 20 says that the field is new, where the block reads no old fan.

The order of the fields does not matter. A block without a line stops the build with V1803, and so
does a field without a line where the old lines spell out the other fields as they are today.

A field that is gone and that no old line names makes each record of the earlier version Lost, and
the device starts with its defaults. The source of today does not say which fields an earlier
version had, so journals.txt beside build.ves keeps them. ves journals FOLDER writes the fields of
each journal at its version of today into that file, and leaves the versions that are there already:

```
Settings 1 fan: u16 = whole16 0 0..65535
Settings 1 limit: Level = whole8 0 0..100
```

Each line names the journal, the version, the field, its type in the source, and what that type
holds. The file belongs to the sources, and version 1 is written when the first device gets it. The
build then stops with V1806 where migrate from 1 names no field that version 1 had, takes one for
another type, or reads one that it did not have. It stops with V1806 too when a journal differs from
its own lines, since a version that a device holds stays as it is and the next number says how to
read it. A migrate from 1 without lines of version 1 in the file gives a warning, V0229.

period 60s in the $ block says how often a commit comes at most, and lifetime 10 for how many years
the flash must last. A journal that would wear it out sooner stops the build with V0429. So does a
reaction on every that commits in each of its runs and comes sooner than the period. The report
gives the commits and the years of each region.

commit never erases. prepare does, and so may the first recover of a start. The STM32F405 and the
Pico 2 have a driver for their flash, and Linux keeps journals in memory for tests. On the STM32F405
code in flash stands still while a word is written, up to 100 microseconds, and while a sector is
erased, up to 500 milliseconds for 16 KiB and 2 seconds for 128 KiB. On the Pico 2 every interrupt
waits while the flash works, up to 2 milliseconds for 16 bytes and 240 for a sector of 4 KiB. A
watchdog that is too short for an erase stops the build with V1606 when prepare is called outside
on start.

### 18.1 Tests that cut the power

On Linux the flash is a model in memory, and a test decides when its power goes. Each step is a
write of one unit or an erase of one sector.

```
use Journal

type Limits: journal in flash version 1 {
    lowest: i16 = -40
    highest: i16 = 125
}

earlier: Limits = Limits { lowest = -10, highest = 60 }
later: Limits = Limits { lowest = -20, highest = 90 }

survives(change space: Region, step: usize) = bool {
    Flash::renew()
    _ = Limits::recover(space)
    is_begun = Limits::commit(earlier, space) == Kept
    Flash::cut_after(step)
    is_kept = Limits::commit(later, space) == Kept
    Flash::power_on(wrap(step, u32))
    found = Limits::recover(space)

    is_begun and (found == later or (found == earlier and not is_kept))
}
```

Call it with each step from 1 to the last one that a commit takes, and the test covers every moment
at which the power can go. In a module named Tests, such as Store::Tests, ves test draws the step and
gives the region.

- Flash::cut_after(steps) lets the power go in the middle of that step, and every later write is
  lost. 0 takes the order back.
- Flash::is_cut() says whether the power is gone, and Flash::step_count() how many steps were taken.
- Flash::power_on(seed) gives the power back and begins another start: each journal reads the flash
  again in its next recover, and a commit before that gives Failed. Bits that the cut left between
  two states may read differently each time, and the seed decides how.
- Flash::renew() makes the flash as it comes from the maker, and begins another start too.
- Flash::use_sectors(size) makes the sectors smaller, so that a test fills them soon.
- Flash::flip(address, mask) turns bits around, and Flash::wear(address, mask) lets bits stay
  programmed through every erase.

## 19. The CPU

Every instruction is a typed function in the target's instruction module, such as Arm::rbit(word),
X86::crc32c(crc, word), Arm::wfi(core) and X86::outb(ports, port, byte), and the compiler emits
exactly that instruction. One with no effect is pure; one with an effect takes the capability it
touches, such as Core or IOPorts.

```
reserve = "reserve" register [ "as" name ":" Type ]
asm = "asm" "touches" touched { "," touched } "{" NL { asm_line NL } "}"
touched = register | "memory"
```

reserve r10 keeps the compiler off r10 in the whole program. A program may reserve r4 to r11 on
Thumb, s0 to s11 on RISC-V, x19 to x28 on Arm64, and rbx, rbp and r12 to r15 on x86-64. Any other
register stops the build with V1201, and so does a C import beside a reserve. reserve r9 as
frame_base: addr also gives the register a name. Only an asm block reaches it, and naming it
elsewhere stops the build with V0510. After a fault a reserved register holds what it held when the
reaction began. On LinuxThumb the kernel takes the number of a system call in r7, so a system call
saves r4 to r7 and puts them back, reserved or not.

An asm block stands only in a function with naked in its $ block, which holds nothing else, takes
nothing and gives never (V1202). The build adds nothing to its instructions: it saves no register,
moves no stack and writes no return. A naked function whose instructions run on past its end, or
into its data, stops the build with V1202 too.

A block lists the registers it touches, and memory where it stores. An instruction that writes
another register, or stores where touches does not name memory, stops the build with V1204. Inside a
block a name refers to a Ves value, a function or a label of the same function, as stack_top does,
and Boot::startup names the startup code the build writes from build.ves. The name of a secret stops
the build with V1102.

A Ves function that a block jumps to or calls takes its first numbers in r0 to r3 on Thumb, a0 to a7
on RISC-V, x0 to x7 on Arm64, and rdi, rsi, r8, r9, r10 and r11 on x86-64. Each number is extended
to the whole register, and one of 64 bits takes two registers on a processor of 32 bits, the lower
half first.

An instruction the target does not allow, such as X86::outb in a Linux process, stops the build with
V1203, and so do operands an instruction does not take and a number that does not fit its place.
.byte, .hword, .word and .quad write numbers of 1, 2, 4 and 8 bytes, and .balign N goes on at the
next address that N divides.

## 20. The GPU

kernel in a $ block asks for a function on a GPU that Ves drives with no operating system. No target
names such a GPU, so kernel stops the build with V1401, and nothing runs on the CPU in its place.

## 21. Build time

### 21.1 Pure evaluation

A pure function called with values known at build time runs at build time in the target's
arithmetic, for at most 200,000,000 steps (V1702), and needs no mark. Every value outside a function
is built this way.

consteval in a function's $ block makes it run only at build time. Each call leaves a fixed value in
the image, equal calls share one, and the function leaves no code. A call of Log in it is dropped. A
call whose arguments are not all known at build time stops the build with V1704. A consteval
function that changes something, or reads the clock, an atomic value or anything else outside
itself, stops it with V1705, also when a function it calls does so. It suits lookup tables, baud
divisors and clock settings, where a call at run time would be a mistake.

### 21.2 Generators

```
generator = name "(" gparam { "," gparam } ")" "=" "code" block
gparam = name ":" ( "name" | "type" | Type )
generator_call = "~" name "(" arg { "," arg } ")"
```

A generator is a pure function that takes names, types and values and returns code: quote { } with ~
splices. fields(shape) lists a record's or layout's fields; it is the only reflection Ves has, and
it runs only at build time. Every name a generator declares comes from its caller (V1701). It reads
layouts but changes no declaration, and each expansion is written to build/gen as a source file that
messages name. Ves has no textual macros, reader macros or new syntax.

### 21.3 Checks

```
check = "check" expr | "check" "for" "every" name ":" Type { "," name ":" Type } "{" expr "}"
```

The check lines of a project and those of the library modules it uses run before every build, and a
false one stops it with V1703. A check for every in the library runs only with ves check FOLDER
library. check for every tries every value where there are at most 1,048,576 of them. Of more it
tries 100,000, the lowest and the highest of each name among them, and the same ones on every build.
Only a value that its type holds counts. One that breaks a rule and a tag that no case has are
passed over. Where a rule lets few values through, it looks at 1,048,576 and tries those that fit. A
check that finds no value to try stops with V1703.

### 21.4 Limits and proof levels

cycles, stack, bytes and energy limits sit in $ blocks and are inferred where not written. A
function or reaction over its limit stops the build: V0420 for cycles, V0424 for stack, V0425 for
bytes, V0426 for energy, and V0427 for a deadline. Cycles add the longest time of each instruction
on the longest way. The report labels them proven, untested where the function reaches a device,
whose time no manual gives, or unknown. Energy comes from the board's energy file. The project power
limit is compared with a core that never sleeps (V0428). Limits add up over the call graph.

A limit the compiler can't work out on a target stops the build with the code of that limit, and the
message says so. A Linux process gets 8 MB of stack, and a program that is known to need more stops
with V0424 unless it calls Linux::raise_stack(). Stack and bytes are worked out on every target,
cycles and energy on Cortex-M4 chips. For target = CortexM4 the field costs has to name the chip,
since its flash sets the time. A deadline counts the reaction and everything that can run before it
ends, as often as it can come in that time: other reactions, interrupts, the interrupt of the clock,
the stretches in which interrupts are held, and the start of the program. The report lists each
part. Every deadline rests on the times of device registers, so at the level Timing it needs costs =
STM32F405. It leaves out the time a failed check takes, and it ends when a reaction calls a function
that never returns, such as Bare::exit. A program that writes its flash can have no deadline yet.

proof in build.ves sets the level the build must reach: Flow (no read before write, information
flow), Errors (every index, divisor, shift, conversion and rule of a call proven), Contracts (every
promise and every rule of a reactor proven as well) and Timing (every limit proven), each including
the ones before.

These checks stay in the program at every level, and the report lists each one: an access to raw
memory (V0906), the count of depth N (V0801), a buffer given to a pool (V0704), what a DMA transfer
finds when it starts (V1004 to V1006) and ends (V1007), and an input that is full where overrun says
fault (V1511). A build that can't reach its level stops with V1604. Tested never counts toward a
level. The report labels each figure of a stack proven, checked or unknown. It is checked where it
rests on the figure of a C function, on that of a library function that calls an address, or on a
count of depth N that a fault in another reaction can set back to 0.

## 22. C

```
extern_c = "extern" "c" text "{" NL { c_function NL } "}"
c_function = name "(" [ params ] ")" "=" Type claims
```

extern c declares C functions, each with a $ block giving its stack figure; one with no stack figure
stops the build with V0802. Values from C are untrusted. On a target that has nothing to keep C away
from the rest of memory, each C function stands in the list unprotected in build.ves, or V0805. No
MPU compartment is built yet, so on every target a C function that the program calls stands there.

A C function has a small name in Ves, as every function has. Where its name in C holds a capital
letter or is a keyword of Ves, name in the $ block gives that name. unprotected lists the name in
Ves.

```
extern c "libhal.a" {
    hal_delay(count: u32) = none $ {
        name "HAL_Delay"
        stack 64
    }
}
```

The text after c is the path of an archive, from the folder of build.ves. The compiler reads the
archive itself, for LinuxX86_64 and for Thumb. It takes the sections that the called functions
reach, from this archive and from the others that the project names, and gives them their addresses.
A block with no functions names one more archive to search. V0807 stops the build where an archive
is missing, broken or for another processor, where nothing defines a name, and where a member keeps
code to run at the start or values for each thread.

On a board, code in the sections .text lies in flash. Code in .data, .ramfunc, .RamFunc and
.time_critical, and in any section whose name starts so, lies in RAM, and startup copies it there. A
call from one memory to the other goes through a jump of 8 bytes. Values lie in flash or RAM by what
may write them. V0807 stops the build at code in a section of any other name and at a value in
.noinit, since only a linker script would tell their places.

Each name has one definition in the whole program, for C and for calls from Ves. The compiler first
brings in members, as GNU ld does. An extern c block brings the first member of its archive that
defines the function. A name that a member uses and nothing defines yet brings the first member that
defines it. A name with no first value under -fcommon brings a member that holds a value for it. A
weak reference brings nothing. Archives are searched in the order of their blocks, those of the
entry file first, and once more while a name is undefined.

Then the strong definition among those members counts, then one with no first value, then the first
weak one that came in. A weak reference to a name that no member defines is address 0. Two strong
definitions among those members stop the build with V0807. A strong definition in a member that
nothing brings has no effect, so of two archives that both define a name the first one gives it, as
libm.a does before the libc.a of newlib. A static name belongs to its own member.

A whole number, a bool, an addr and a choice with no fields cross as they are, up to the size of a
register, and only a whole number with its full range, a bool or none comes back. A list, a record
and a parameter with change cross as their address, a record with the padding of C. A view crosses
as the address of its first item, without its length. C may write any bits, so what a change
parameter holds takes every one. Any other type stops the build with V0807, a float among them.

No part of what crosses may hold a secret, an atomic value or a value with one owner, however deep
it lies in a list, a record or a view, and a change parameter holds no sealed type. An untrusted
value crosses only in a change parameter that is untrusted in every part. For any other, the
parameter takes the plain type and validate stands at the call. V0807 stops the rest, and V0510 a
parameter that is a capability itself.

A text, a list and a view end where their length ends, and no 0 stands behind them. For C that reads
up to a 0, as a const char * is read, the text holds one at its end, as in vendor_open("config\0").

An address that C gets is good until the call returns. A reaction works on a copy of its state, so C
that keeps the address of a var and writes there later changes nothing that a reaction sees. A
program that lends memory for longer takes it from its allocator and hands C the start as an addr.
Memory::read and Memory::write reach what lies there:

```
extern c "libvendor.a" {
    vendor_keep(place: addr) = none $ {
        stack 128
    }
}

lend(change store: Allocator) = u32 {
    when Allocator::get(store, 8) {
        Some(taken) -> {
            var space: Region = taken
            place: addr = bits(space.start, addr)
            vendor_keep(place)
            last: untrusted u32 = Memory::read(space, place)
            Allocator::give(store, space)
            validate(last)
        }
        Nothing -> 0
    }
}
```

The compiler can't read what C code does. A stack figure that rests on a C function is checked, a
cycle figure is unknown, and the report lists each call. On x86-64 each figure of a C function
counts 128 bytes more than its $ block says, since C code there may use that many below its stack.

Reactions at different interrupt levels may call C, also the same function. The build counts the
stack of a call that stands on top of another, and proves nothing more about the two. Values that C
keeps are its own, so a function that changes some has to be written for a call that interrupts it.
Where it is not, one level calls it and the others send that one their work through a port.

In a program that holds a secret, each call of a C function clears every register that carries no
argument, and gives the kept ones back after it. C still reaches the memory of the program, as long
as no MPU compartment is built.

## 23. Documentation

```
doc_tag = ( "@module" | "@type" | "@function" | "@doc" ) [ NL ] '"""' [ NL ] { line NL } '"""'
```

@module sits above a module declaration, @type above a type, @function above a function, and @doc
above anything else, such as a value, a placement, a reactor, a reaction, a region or a layout
field. A tag above the wrong kind of item stops the build with V1301. Docs hold prose, never tests.
The text of a module may end with lines of code that show its use, each four spaces in.

## 24. build.ves

build.ves is written in Ves and replaces the linker script and startup code. It declares each region
as a Region value, as sram: Region = Region { start = 0x2000_0000, size = 112KiB }, the bounded
allocator, and one Project value named build with these fields:

- entry, the first file, a .ves file in a source folder (V1609), and proof, the level to reach. Both
  are needed (V0210).
- folders, the source folders, as folders = ["app", "parts"]. Without the field src is the only one.
  Each is a path inside the project (V0510) and has to be there (V1609). Where one folder lies inside
  another, its files belong to the inner one. Two files for one module stop the build with V0202.
- board, or target for LinuxX86_64 (section 13.7) and for a chip with no board module. One of them
  is needed, and both together stop the build with V1605.
- clock, the speed of the core in hertz, for a core target such as CortexM4, CortexM0, RV32IMAC,
  RV64IMAC or X86_64. A board gives its own.
- regions, the list of the regions. It names every region build.ves declares, or V1605.
- image, as Image { format = ELF, region = flash }. The region holds the code, and flash does where
  the field is left out.
- faults, the policy of section 12, which needs limit, within and then (V0210). ResetBoard needs a
  board (V1605).
- energy, the energy file of the board, and power, the limit of section 21.4.
- watchdog, as Watchdog { period = 50ms, requires = [Link] }. Without it the watchdog stays off.
- cores, whose assignments may only name core 0.
- costs, the chip whose table of cycles a core target uses, as costs = STM32F405.
- lanes, the bits of a vector: 0 for no vector loops. On x86-64 it is 128 where it is left out, and
  256 or 512 for a processor that has them. On Arm64 under Linux it is 128 where it is left out. On
  a Cortex-M4, M7 or M33 it is 32 where it is left out: the DSP instructions work on the 4 bytes or
  2 halves of one register. A chip module says has_dsp = false for a Cortex-M33 without them.
- code, Fast or Small, and Fast where it is left out. Fast spends bytes on speed: it repeats short
  loops and the ends of others, puts small functions in place of their calls, reads bytes as words
  behind a test and makes vector loops. Small leaves all of that out, and makes vector loops only
  in functions that claim vectorized. Both keep every promise of the language, and the figures of
  ves report belong to the code that was built.
- unprotected, the C functions that run with nothing to keep them away from the rest of memory.

A field the build can't carry out stops it with V1605: silicon, a format other than ELF, signed =
true, a core other than 0 and lanes on a target with no vector loops. An unknown field stops the
build with V0210, a field with the wrong kind of value, such as size = 112ms, with V0510, and a
second Project with V0202. build.ves holds no module (V0205).

A region starts at a multiple of 8, holds at least one byte and ends within the addresses of the
target. The code needs a memory the core runs code from, and the values and the allocator one that
takes stores. A project has one Allocator, and its size is above 0. Each of these stops the build
with V1605. Regions must not overlap (V1601), the image and everything a region holds must fit it
(V1602), and the allocator must fit its region (V1603). A region that starts in a memory of the chip
may not reach past its end (V1611). One that starts elsewhere, such as in memory outside the chip,
is taken as written. A region is a capability, and region name in a $ block names one.

The build.ves types are Region, Allocator, Project, Image, Power, Watchdog, CoreAssignment and
Restart, with the cases ELF, ResetBoard, Exit, Flow, Errors, Contracts and Timing, and the board and
target names the library gives, such as FeatherF405, Pico2, Pico, QemuVirt, CortexM4, CortexM0,
RV32IMAC and LinuxX86_64.

The image is an ELF file. For a chip that starts from a USB drive the build writes a UF2 file beside
it.

## 25. Toolchain

A build never runs the program, and builds are reproducible bit for bit. Where a command takes a
folder, leaving it out means the current one, or the nearest one above it that holds a build.ves. A
file of a project stands for its project.

- ves check FOLDER checks types and proofs and makes no code. Limits on time, stack and size need the
  code, so it ends with their number, and ves build tests them. With library behind it, it also
  reads every file of the library and tries every check line of the library modules in use.
- ves build FOLDER makes FOLDER/build/program.
- ves run FOLDER WORDS makes the program and runs it with these words. A program for the Feather
  runs in the emulator QEMU, is built for its clock of 168 MHz and goes to build/emulated. A
  program for the Pico or the Pico 2 goes onto the board as with ves put, and its log is shown as
  with ves listen. A board that the project describes itself (section 13.6) runs as the board of the
  library with its chip: one with Chips::RP2040 as the Pico, one with Chips::RP2350 as the Pico 2,
  and one with Chips::STM32F405 as the Feather, whose log comes from usart3. ves
  test treats it alike. When Linux refuses to start the program, the message says why, as: The
  system did not start the program, since the file is still being written.
- A check that failed inside the library names the line of the program that called it, as called at
  src/main.ves:9, in a program for Linux. A program started by hand leaves it out where two callers
  share one copy of the function, and ves run on x86-64 finds it there too. ves run also shows the
  line that used an address without memory. The program is the same as that of ves build.
- ves run FOLDER --disk FILE gives a PC in QEMU the disk image FILE, which keeps what the program
  writes. The disk answers at the old ports of the first channel, from 0x1F0, where ATADisk looks for
  it. --uefi starts build/program.efi through the firmware OVMF, from a disk with the files of
  build/boot, where ves puts it as EFI/BOOT/BOOTX64.EFI. Without --uefi QEMU loads build/program
  itself. All other words behind the folder go to QEMU as they are. truncate -s 64M disk.img makes
  an empty image. FILE may be a folder as well: the program finds its files on a FAT volume of 504 MiB, and
  what it writes there is gone when it ends, so the folder stays as it is. OVMF is the package ovmf
  on Debian and Ubuntu, and edk2-ovmf on Fedora and Arch.
- ves test FOLDER WORD runs the tests of a project, or those with WORD in their name or in the
  name of their module. A test is a function that gives a bool, in a module whose name ends in
  Tests, such as Store::Tests in src/store/tests.ves, and that no other function of the module
  calls. It is right when it gives true. It is wrong when it gives false, when a check in it
  fails, when a signal ends it, and when it runs longer than 10 s. Each test is a process of its
  own, and the lines a wrong one wrote to its log are shown. The exit code is 0 when no test is
  wrong, 1 when one is, and 2 when the tests don't build.

  A test gets what it asks for. A change parameter gets zeroed memory of its type, and one of the
  type Stdout, Stdin, Files or Arguments gets that of the process. One of the type Region gets the
  region of build.ves that has its name, or else the one that the first journal names. Any other
  parameter gets a new value in each try, drawn from a seed, and the test runs again and again for
  one second, and for 100 tries when the computer is slow, but at most for 4 s. The first tries draw
  small numbers. Where a test reaches an atomic value or another one that lasts between calls, each
  of the first 100 tries starts as a program of its own, so a mistake in a first call is found too.
  A try whose values break the rule that the test writes behind its result, as in half(n: u16) =
  bool ? n > 1, is left out, and a test none of whose tries keeps its rule is wrong. After a wrong
  try the command draws small numbers only, and shows the values of the smallest wrong try that it
  meets. Where a test ends in a comparison that is false, the two sides are shown as well, if a log
  can show them. The seed stands in the last line: --seed 4821 runs the same tries again. --time 60
  gives such a test 60 s, and every other one as long before it is stopped. Numbers, bool, choices,
  records, Maybe, arrays and lists with a count are drawn, and a type with a range as its rule. A
  type with any other rule stops the build with V0510.

  --plant behind the command looks for what the tests miss. When all of them are right, it changes
  one thing at a time in the functions that they reach, builds and runs them again. An operator
  becomes another one, a number grows by 1, and true and false change places. An assignment, a
  call on a line of its own and a line such as _ = at < 8 or ret Nothing are left out. Some(value)
  becomes Nothing, and the result of a row or a ret becomes that of another row or ret of the
  function. Where that one does not build, the next is tried, six at most. It names each change
  that no test noticed, with its line, and counts those that a test noticed and those that stopped
  the build. The exit code is 1 when a change was missed. --in Alph::Command takes the modules
  with this word in their name, of the library too, in place of those of the project. Such a run
  takes one build and one run for each change.

  The reactors of the project take no part. The tests of a project for a board run on this
  computer, so they reach nothing of the board. Tests are checked at the level Flow, so a place in
  a list needs no proof there. ves build and ves report leave the modules with tests out, and ves
  check checks them. Store::Tests may use what the module Store does not make public, and no other
  module may (V0203). Only a test may use a module of tests, or V0203, so an ordinary module that
  got such a name by accident is told so as soon as the program uses it.
- ves put FOLDER makes the program and copies it to a Pico 2 or a Pico, and ends with 0 once the
  board has taken it. The Pico 2 shows the drive RP2350 while BOOTSEL is held at the moment it is
  plugged in, and the Pico shows RPI-RP2. A board that runs a Ves program with a log goes there by
  itself. ves put writes only to a drive whose INFO_UF2.TXT names the chip of the program, as
  Board-ID: RP2350 or Board-ID: RPI-RP2. A FILE.uf2 in place of FOLDER is copied as it is, and
  listen behind it goes on as ves listen does.
- ves listen shows what a Ves program on the board writes to its log, sends the board what is typed,
  and waits when the board goes away.
- ves put, ves listen, and ves run for a program of a board end when the program or shell that called
  them ends.
- ves version prints the version of the language and the CRC-32 of the compiler's own file, so a
  report can name the compiler it is about.
- ves journals FOLDER checks a project and writes the fields of its journals into journals.txt, as
  section 18 says.
- ves report FOLDER prints the figures, and JSON with --json. For a project with an error that
  JSON is one object, whose list errors gives the code, file, line, message, notes and help of
  each error. The text goes to standard error as well, and the exit code is 1. For a board whose
  cycles are known, each function has a list loops with the line of each loop and the most rounds
  that it runs, or null where the build knows no bound. target names the board or the target, and
  clock gives the hertz of the core of a board. pins holds one entry for each pin that the build
  sets up, with its name, mode (output, input, analog or device), owner, file and line, and with
  level, edges, after_fault and device where the pin has them. owner_file and owner_line name the
  line where the reactor owns the pin, which may stand in another file than the pin. number is there
  on a chip that numbers its pins. header lists the contacts of the board as they lie on it, where
  the board module names them, each with side, position from 1 on, print, which is the word beside
  it, and pin where it leads to a pin of the chip. The build often puts a reaction or a function
  into the code that calls it. Such a function of the project has a row too, with a list inside that
  names the functions that hold it. Its in_image is false when it has no code of its own, and its
  bytes, stack and cycles are then those of the function compiled alone. ves report leaves the
  program of the last build as it is.
  The page ends with the places worth a look: checks that stay in the program, declassify, validate,
  calls to C, and each clamp of a whole number that can lose a value, with the values it loses.
- --board NAME behind ves check, ves build or ves report FOLDER takes this board or Linux target in
  place of the one in build.ves. For another board the regions flash and sram are those of ves new.
- ves show ir FOLDER --function NAME prints the code of a function between source and machine code,
  with the type and range of each value. With --passes it prints the operations that the build makes
  machine code from, block by block, after all that shortens them, and with no name those of every
  function.
- ves show ast FOLDER --function NAME prints the tree that the parser makes of a function, each node
  in plain words with its text and its line.
- ves show rows FOLDER --function NAME prints each when of a function with the tests of its rows,
  and the values that the last row takes. A when on a wait prints no tests.
- ves show stack FOLDER --function NAME prints the deepest way down from a function, with the bytes
  that each function on it holds.
- ves show layout FOLDER --function NAME prints where every field lies of each record, choice and
  layout that the function works with, and the bytes and bits that hold nothing. Each of the five
  forms of ves show takes --reaction NAME in place of --function NAME.
- ves fmt FOLDER lays out every file, or the files and folders that are named, and ves fmt - standard
  input. It leaves out folders named build and those whose name begins with a dot. ves fmt --check
  FOLDER changes nothing, names each file that ves fmt would change, and ends with 1 when there is
  one.
- ves explain CODE says what an error code means, with a program that has it and the same one put
  right.
- ves new NAME BOARD makes a project that builds at once, for LinuxX86_64 where BOARD is left out.
  Its .gitignore leaves the folder build out.

ves fmt applies every formatting rule in this reference: one statement per line, four spaces of
indent, lines of 100 columns or less, -> or braces by section 7, a library function or for by
section 11, and no final ret.

Log::info("speed {speed}"), Log::warn and Log::error are allowed anywhere. On Linux a line goes to
standard error. On a chip it goes to a debugger or an emulator that listens (semihosting), or to the
port the chip module names for the log.

The report lists bytes per function, value and module, stack and cycles per function with a label,
the stack of the schedule and of the interrupts, energy with an unknown for each reaction whose
cycles are unknown, what code in RAM still takes from flash,
the checks left to run time, and every release call inserted, declassify, validate and C call.

Every error gives its code, the file and line, the cause in one sentence, a caret, and what each
value it names can be. Where the range of a value comes from a type, a rule, an operator or a when
row on another line, it names that line. Each help line says what the code could become, and the
lines below it hold that code. Where there is a choice they show two opposites: one keeps the
function or type as it is, and the other changes it:

```
error[V0501]: reading may not fit in small
at src/main.ves:4
        small: u8 = reading
                    ^^^^^^^
reading can be anything from 0 to 65535, from its type u16 on line 3.
small is a u8, which goes from 0 to 255.
help: small stays a u8, and stops at 255
    clamp(reading, u8)
help: small has a type with room for 65535
    small: u16 = reading
```

An installed ves is the program in a folder bin, with the folders boards, chips, core, explanations,
stdlib, targets and templates beside bin. It needs no other place, writes nothing there and may be
started through a symbolic link. The programs of QEMU are separate: a build needs none of them, and
a run says which one is missing.

## 26. Error codes

Every code below stops the build, except V0221, V0222, V0223, V0224, V0903 and V1516, which warn, and
the codes that say at run time. An error about the end of a path, such as V0522, V0701 or V0702, points
at the line where that path ends: the closing brace of the body, or the ret or row that ends it.

Syntax and names:

- V0101 a character Ves does not use, or a text literal not closed on its line.
- V0102 a number literal in the wrong form.
- V0110 a line that matches no grammar rule; the message names what was expected.
- V0111 a keyword used as a name.
- V0112 a name that breaks the capital letter rule.
- V0113 a choice case written with a dot.
- V0114 a function called with a dot after a value.
- V0116 an expression, a type or a block nested too deeply to read, or a chain of more than 3,900
  calls, one inside another.
- V0117 a program with more of one thing than the build can hold: 512 reactions, 65,000 functions
  and 250,000 names besides those of the library, 16,000 fields, cases or names in one function,
  4,000 rows in a when, 1,000 parameters, arguments or parts of a tuple, or 700,000 names kept over
  loops. There each loop that gives a result counts every name before it that holds the result of
  another loop.
- V0201 a name declared nowhere, a var or an atomic value where the build needs a fixed number, or
  braces in a text that hold no name.
- V0202 a name declared twice in one module, two files for one module, or a second Project in
  build.ves.
- V0203 a member used outside its module without public.
- V0204 use naming a single item.
- V0205 a module whose name does not match its file's path, or a module in build.ves.
- V0206 a second module in one file.
- V0207 a value outside a function, or an owns line, with no type written.
- V0208 a value with no = that is not zeroed, not in region noinit and not a reactor var set by on
  start.
- V0209 a reactor var read before on start sets it.
- V0210 a record built with a field missing, repeated or unknown, or a region listed twice.
- V0211 a value outside a function built from a call that is not pure.
- V0212 a reactor var whose first value uses the reactor's capabilities.
- V0213 an assignment to a fixed value, also one that a reactor owns, or to a plain parameter, and
  one that gives a device, a pin or a channel another name.
- V0214 a name inside a function that nothing reads.
- V0215 a result that nothing uses; _ = drops one on purpose.
- V0216 a function that names a var of the module, which it takes as a parameter.
- V0217 a value or a type that depends on itself.
- V0218 a linear or sealed type built outside the module that declares it.
- V0219 a ghost value read by code that runs, or a check on one that is not proven.
- V0220 a part of a value changed whose changes stay after a fault, so it is written whole.
- V0221 (warning) a function written for any type, or one that takes functions, that nothing calls.
  Its body is not checked. Also a function main in a program with no reactor.
- V0222 (warning) a range 0..(n -| 1), which still holds 0 when n is 0, and first..(n -| 1), where
  first may be 0 as well. With - in place of -| the range is empty then.
- V0223 (warning) a var of a reactor that nothing changes.
- V0224 (warning) two calls in the subject of one when that change the same value, where a row has _
  for the later one. Both run before the first row is looked at.
- V0225 a gap, which marks a part of the program that is still to be written, with its reason.
- V0226 (warning) a clamp of a value whose whole range the type holds, so it never changes one. as
  says the same and stops the build once a value no longer fits. A clamp of or into usize or isize
  gives no warning where it may act on a processor with addresses of another width.
- V0227 (warning) a sum with +| or a difference with -| that stops at the end of its own type, where
  the place it goes to holds more. as on the left side gives it the wider type. A sum of more than
  16 bits and a place in a list give no warning.
- V0228 (warning) a line that copies a value of 1 MB or more under Linux, or of 16 KB or more for a
  board, each time it runs. A part of the value, and a parameter of a function, are read in place.
- V0229 (warning) a migrate block for a version whose fields are not in journals.txt.

Branching and choices:

- V0301 two rows match one value.
- V0302 a value no row matches.
- V0303 a value the choice's cases don't cover.
- V0304 two cases of a choice hold one value.
- V0305 a guard that changes something, sends, waits or leaves.
- V0306 a pattern assignment not proven to match, at Errors and above.
- V0308 a user choice using a library case name.
- V0309 two cases with one tag value.

Rules, promises and claims:

- V0410 a ? rule not proven at a call.
- V0411 a ! promise not proven.
- V0412 a record or value known at build time that breaks its type's ? rule.
- V0413 a call whose known values break a ? rule.
- V0414 a public function or type whose body needs a rule or promise it does not write.
- V0415 a ? on a function naming something other than a parameter.
- V0416 a ! that does not name result.
- V0417 a type's or record's rule not proven to hold, at Errors and above.
- V0420 cycles over the limit, or a limit the target can't work out, as for V0426 and V0427.
- V0421 vectorized where a loop gets no vector instructions.
- V0422 a $ entry with no effect.
- V0423 a $ entry where it is not allowed.
- V0424 stack over the limit.
- V0425 bytes over the limit.
- V0426 energy over the limit.
- V0427 a deadline not met.
- V0428 the project's power limit exceeded.
- V0429 a journal that wears out its flash within its lifetime.

Numbers and modes:

- V0501 a value whose range may not fit where it goes; the message gives each range, where it came
  from and its line. Also a comparison with a written number that the type settles, as count < 0 for
  a u8 or level < 100 for a level of 0..99, and a remainder that changes nothing, as count % 256.
  A rule, a promise, a check line, a module of tests and a copy of a function over types may say it.
- V0502 a divisor that may be zero, at Errors and above.
- V0503 a shift by the type's width or more.
- V0504 an index that may be out of range, at Errors and above.
- V0505 operators mixed without parentheses.
- V0506 a bare literal with no type to take.
- V0507 the result of +%, -% or *% that may wrap and goes into a wider type, or into one with a
  larger range. A value whose range is proven to fit needs no conversion.
- V0508 an as not proven, at Errors and above.
- V0509 a wrapping or saturating operator on operands of different signs, or on a float.
- V0510 a value of the wrong type, or none, never, type or code as the type of a field, a case, a
  port or a var.
- V0511 a call with too few or too many arguments, a case with a value too many or missing, or a
  type with type arguments it does not take.
- V0520 one value passed as change twice in a call.
- V0521 a name used after take moved it.
- V0522 a change parameter that holds no value when the function ends.
- V0523 a value that changes while it is in use: passed as change and again as another argument of
  the call, read in one part of an expression and changed in a later one, or a list whose count
  changes in a loop over it.

Units, frames and freshness:

- V0610 values of different units added, compared or passed on.
- V0611 values of different frames mixed without a transform, or a transform between other frames
  than the place wants.
- V0620 a fresh value older than its limit.

Linear values:

- V0701 a linear value still held when its path ends.
- V0702 a release that can't give its parts back.
- V0703 a linear value copied, or a part of a device kept in a name.
- V0704 at run time, a buffer given back to a pool it did not come from.

Recursion, function arguments and C:

- V0801 recursion with no decreases.
- V0802 a C function with no stack figure.
- V0803 a function argument stored, returned or called through a variable, or a ret in one that a
  function of your own runs.
- V0804 a recursive call that is not a tail call.
- V0805 a C function that unprotected in build.ves does not list, on a target with no known MPU or
  called by the program.
- V0806 a view kept in a name or a port or given back, text as the type of a field, a list or a
  result, or a list that changes in a row of a when inside a call.
- V0807 a call to a C function whose archive the build can't link, or whose types do not all cross.

Hardware:

- V0901 a field read before a wait on the flag it names with after.
- V0902 an acknowledge field read, changed and written.
- V0903 (warning) a read that clears a consume field and never uses it.
- V0905 a device passed in the wrong state.
- V0906 an addr outside every region and device.
- V0907 a write to a read field.
- V0908 a read of a write field.
- V0909 a device written through a plain parameter.
- V0910 two layout fields that overlap, or a write to a packet field that crosses a byte and covers
  no whole bytes.
- V0911 a read that changes the device, as of a consume field, through a plain parameter.
- V0912 arithmetic on an addr.
- V0913 a field read straight through an addr.
- V0914 a write to a field that shares its register with a flag a read clears.
- V0915 a pin or a device with two uses that can't both hold, a pin with no mode, or a UART, I2C, SPI
  or PWM that a reactor owns without pins.
- V0916 a field of a layout handed to a change parameter, to exchange or to a function of Atomic.
- V0917 a flag written with the number that leaves it as it is.

DMA and information flow:

- V1001 a buffer used while a DMA token holds it.
- V1002 DMA controller registers used outside DMA.
- V1003 on interrupt with the line of a DMA channel, which no program gets, or a dma reaction with no circular token.
- V1004 a DMA channel with no wire to the device.
- V1005 a buffer in a region that no DMA channel reaches.
- V1006 at run time, a DMA channel started while it still runs, or one that does not stop for
  Boot::jump.
- V1007 at run time, a transfer that the DMA controller stopped with an error.
- V1101 an untrusted value used as an index.
- V1102 a branch, index, early exit or fault that depends on a secret.
- V1103 an untrusted value used as a size or count.
- V1104 a branch on an untrusted value.
- V1105 an untrusted value used as an address.
- V1106 a secret in the text of a Log call.

Registers, docs, GPU, reactors, project and build time:

- V1201 a register that can't be kept free, or a C import beside a reserved one.
- V1202 an asm block outside a naked function, a call to a naked function that takes or gives
  something, or a naked function the processor runs out of.
- V1203 an instruction the target does not allow, such as X86::outb in a Linux process.
- V1204 an instruction of an asm block that writes a register, or memory, touches does not name.
- V1301 a doc tag above the wrong kind of item.
- V1401 kernel on a target with no GPU.
- V1501 a reaction that touches another reactor's state.
- V1502 a raw interrupt that owns something, has a port, or touches more than atomic values and Log.
- V1503 two owners of one capability or of one piece of memory, or of parts of one device that a
  fault resets as a whole.
- V1504 a connect between ports of different types.
- V1505 a reactor rule not proven after a reaction.
- V1506 on interrupt or a raw interrupt on a target with no interrupt lines.
- V1507 two outputs joined to one input.
- V1508 more values sent in one instant than an input holds.
- V1509 a value sent to an input that no reaction reads.
- V1510 a value that comes back to its sender in the same instant.
- V1511 at run time, a trigger that arrives while its reaction still runs, under overrun fault.
- V1512 two reactions of one reactor on the same trigger.
- V1513 an atomic value read and then written, in one run or in a later one, where a change by
  another reaction or an add by the same one between is lost.
- V1514 a fifth level of timers and inputs above an interrupt, or a chip with no spare line for one.
- V1515 a linear value that a fault would bring back, or lose where its release changes something
  that lasts, an atomic value that a fault would leave set, or a place that can't keep a buffer of a
  kept type over a fault.
- V1516 (warning) a value that rests on reads of two atomic values which one more urgent reaction or
  interrupt changes in the same run.
- V1517 a reaction that can end while interrupts are held back.
- V1601 two regions that overlap.
- V1602 an image that does not fit its region.
- V1603 an allocator that does not fit its region.
- V1604 a build that does not reach its proof level.
- V1605 a build.ves field the target does not take, such as board on LinuxX86_64, a region or an
  allocator that can't do what it is there for, or a limit in faults above 1024.
- V1606 a watchdog that would reset the board, because a reactor it needs may not run in time or
  because an erase of flash takes longer.
- V1609 a folder with no build.ves, a build.ves with no Project named build, a source folder that is
  not there, or an entry that is no .ves file in a source folder.
- V1610 a flash region that starts where the vector table can't stand.
- V1611 a region that reaches past the memory of the chip.
- V1701 a generator declaring a name its caller did not give.
- V1702 a value that takes more than 200,000,000 steps at build time.
- V1703 a check line that is false.
- V1704 a call to a consteval function with an argument not known at build time.
- V1705 a consteval function that changes or reads something outside itself.
- V1801 a journal field of a type that flash can't keep, or of one whose rule is no range.
- V1802 a journal that does not fit the sectors of its region.
- V1803 a claim, a version or a migrate line of a journal in the wrong form.
- V1804 a journal used with another region than its own. For a region from an allocator it is a
  fault at run time.
- V1805 at run time, a commit that kept nothing and whose result nothing reads.
- V1806 a journal, or a migrate block, that differs from the fields in journals.txt.
- V9001 to V9003 a fault of the compiler itself, which no program should reach.

## 27. Rules that may change

These rules hold in this version and may still change:

- *% and *| wrap and saturate as +%, -%, +| and -| do.
- The left operand sets the result type of a wrapping or saturating operator, and operands of
  different signs stop the build.
- A plain parameter is the read form, and copy is a mode beside change and take.
- The Linux target is named LinuxX86_64 and gives stdout, Stdout, Linux::write, Linux::exit, the
  region ram, the image format ELF and the fault case Exit; Log goes to standard error, and Timing
  is not reached on it.
- The error codes V0212, V0213, V0509, V0523, V1203, V1506 and V1605.
- A result that may need more than 64 bits stops the build, << drops the bits it shifts out of a
  typed number, and range cases never stand beside other cases.
- The escapes in a text, and the powers of ten in a decimal.
- == on lists, tuples and records, parts of lists as list[a..b], and the operators on whole arrays
  of numbers.
- A product of up to 128 bits where >> follows it.
- lanes in build.ves, which sets how wide vector loops are on x86-64, Arm64, Cortex-M4, M7 and M33.
- A when between texts of different lengths in a call.
- A name in a function can't reuse the name of a value of its module, a name nothing reads and a
  result nothing uses stop the build, and _ = drops a result.
- A record or list read in one part of an expression and changed by a call in a later part stops the
  build.
- Rules on record fields, tested where a field changes.
- sealed, open and kept in the $ block of a type, and a linear type built only in its own module.
- depth N for recursion that is no tail call.
- The types noinit memory takes, and where a region may hold code or values.
- fault high and fault low on a pin, and that a fault runs no release function.
- open_drain and two_way on a pin, and that a pin is away while the program drives it.
- The rules on ports, ghost values, priorities and atomic values that give V0219, V0220 and V1507 to
  V1515.
- What wait promises, and what the crash record keeps.
- The form of a journal: its records, its six conditions, period and lifetime.
- Which registers a program may reserve, and that a naked function takes nothing and gives never.
- Timers and inputs above an interrupt, with at most four such levels.
- A limit nobody can work out, and a field or an entry the build can't carry out, stop the build.

## 28. Open questions

- when as the only branch, to be settled with a small comprehension test.
- How a user gives their own reasons for Bad, since Bad carries only the library's Fault.
- Whether an addr stored in a value, as buffer.start = ref samples, needs rules for how long the
  value it points at lives.
- Whether Ves has SIMD vector types; vector3 is a type for physical vectors.
- Whether records, choices, layouts and $ blocks separate entries with commas; until settled, one
  entry per line with nothing between.
- Whether release giving parts back to their names covers real drivers, settled with the chip select
  example.
- The exact grammar of a layout field split into cases on a tag with when.
- The exact grammar of validate on records and of foreign rtos, which runs ESP-IDF, Zephyr or lwIP
  behind a port.
- Whether a file may hold more than one module, or a module hold another in its braces; until
  settled, one module per file, nested only by name.
- Whether a type's own Type::name functions move into a module of the same name.
- How build.ves names a reactor of a module, where two modules have one of the same name.
- Pin settings beyond the mode, such as pull resistors and drive speed.
- Clock tree settings, such as running the core from the crystal at full speed, and where they go.
- Proposals that are not part of Ves: a standing DMA move such as samples = adc.data every timer,
  build fences, and how DMA buffers meet the data cache beyond the clean and invalidate in section
  15.

These parts are planned, and the compiler does not have them:

- Vector loops on RISC-V and on Arm64 without Linux, unroll, tile, GPU kernels, DRAM and page tables
  with the MMU module.
- Jump tables for the rows of a when, and in the report the cycles of each row and the effects of
  each function.
- ves import for SVD files, ves export and ves costs. Of ves test, the tests of reactors under simulated time and tests on a board.
- MCUboot and SUIT images, signatures, signed bounds and the Ves bootloader.
- Silicon revisions with their errata, and reactors on more than one core.
- An MPU compartment for C, C archives on RISC-V and Arm64, floats and records by value in a call to
  C, and functions of Ves that C calls.
- Power with sleep, and cycles and deadlines on processors other than the Cortex-M4.
- The reaction, the rule and its value, the reset reason and the last inputs in the crash record,
  and sending it over BLE or MQTT.
- Log texts that stay out of flash.
- The ESP32-C6.
