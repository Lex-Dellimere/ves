# Encoding

Encoding writes bytes in the forms that lines, links and other programs ask for, and reads them
back. Its modules are in `stdlib/encoding`.

```
use Encoding::Base64
use Encoding::CBOR

@doc """
Writes a measurement in 21 bytes, as letters that fit into a link, and reads the number back.
"""
reactor Main {
    owns out: Stdout = stdout

    on start {
        var report: CBOR::Writer<32> = CBOR::make_empty()
        CBOR::begin_map(report, 2)
        CBOR::write_text(report, "name")
        CBOR::write_text(report, "tank")
        CBOR::write_text(report, "litres")
        CBOR::write_number(report, 850)

        var line: Bounded<u8, 44> = Bounded()
        _ = Base64::write(line, report.bytes, Address)
        Linux::write_bytes(out, line)
        Linux::write(out, 0x0A)

        var place: usize = 0

        for _ in 1..5 {
            when CBOR::read(report.bytes, place) {
                Number(litres) -> Log::info("{litres} litres")
                _ -> none
            }
        }

        Linux::exit(0)
    }
}
```

## Texts

### Encoding::Hexadecimal

Writes bytes as pairs of the digits 0 to 9 and a to f, and reads them back (RFC 4648).

```
write(change line: Bounded<u8, room>, bytes: [u8; ..32_768]) = bool
```

Adds two digits for each byte. Gives false, and adds nothing, when the line has no room.

```
read(change bytes: Bounded<u8, room>, text: [u8; ..65_536]) = bool
```

Adds the bytes that a text stands for, in small or large letters. Gives false, and adds nothing, for
any other text and when the list has no room.

### Encoding::Base64

Writes each three bytes as four letters of 64, and reads them back (RFC 4648).

```
type Style: choice -> u8 {
    Plain
    Address
}
```

Plain ends with = signs and uses + and /. Address, for links and names of files, uses - and _ and
has no = signs.

```
count_letters(count: usize, style: Style) = usize
```

How many letters this many bytes take.

```
write(change line: Bounded<u8, room>, bytes: [u8; ..32_768], style: Style) = bool
```

Adds the letters for some bytes. Gives false, and adds nothing, when the line has no room.

```
read(change bytes: Bounded<u8, room>, text: [u8; ..65_536]) = bool
```

Adds the bytes that a text stands for. It takes both styles, with = signs at the end or without.
Gives false for any other text and when the list has no room, and adds nothing then.

## Lines

### Encoding::COBS

Takes the zeros out of a message, so a zero can end it on a line (Cheshire and Baker, 1999).

```
find_most(count: usize) = usize
```

The longest that a message of this many bytes becomes, without the zero behind it.

```
write(change line: Bounded<u8, room>, message: [u8; ..32_768]) = bool
```

Adds the message without its zeros, and no zero behind it. Gives false, and adds nothing, when the
line has no room for the longest that it could become.

```
read(change message: Bounded<u8, room>, line: [u8; ..65_535]) = bool
```

Adds the message that a line without its last zero stands for. Gives false, and adds nothing, when
the line is damaged or the message has no room.

## Values

### Encoding::CBOR

Writes and reads values in a short form that names their kinds (CBOR, RFC 8949).

```
type Writer<room: usize>: record {
    bytes: Bounded<u8, room>
    is_full: bool
}
```

is_full says that an item had no room, and then nothing is written any more.

```
type Span: record {
    first: usize
    count: usize
}
```

Where the bytes of a text or of a run of bytes stand.

```
type Item: choice -> u8 {
    Number: i64
    Bytes: Span
    Text: Span
    List: u32
    Map: u32
    Tag: u64
    Truth: bool
    Null
    Float: f64
    Other
    OpenList
    OpenMap
    OpenBytes
    OpenText
    Close
    End
    Damaged
}
```

Items follow a List, a Map with twice its count, and a Tag. The open ones have no count and end with
Close, and pieces follow OpenBytes and OpenText. Other has no form here.

```
make_empty() = Writer<room>
```

```
write_number(change writer: Writer<room>, value: i64) = none
```

```
write_bytes(change writer: Writer<room>, bytes: [u8; ..65_535]) = none
```

```
write_text(change writer: Writer<room>, text: [u8; ..65_535]) = none
```

The text has to be UTF-8.

```
begin_list(change writer: Writer<room>, count: u32) = none
```

Begins a list. Its items follow, as many as count says.

```
begin_map(change writer: Writer<room>, count: u32) = none
```

Begins a map. A key and its value follow, as often as count says.

```
open_list(change writer: Writer<room>) = none
```

Begins a list whose items are not counted yet. close_open ends it.

```
open_map(change writer: Writer<room>) = none
```

Begins a map whose pairs are not counted yet. close_open ends it.

```
close_open(change writer: Writer<room>) = none
```

```
write_tag(change writer: Writer<room>, tag: u64) = none
```

Says what the next item means, such as 1 for a time in seconds since 1970.

```
write_truth(change writer: Writer<room>, value: bool) = none
```

```
write_null(change writer: Writer<room>) = none
```

```
write_float(change writer: Writer<room>, value: f32) = none
```

```
read(bytes: [u8; ..65_535], change place: usize) = Item
```

Reads the item at place and moves place behind it, or into it for a list, a map and a tag.

```
skip(bytes: [u8; ..65_535], change place: usize) = bool
```

Moves place behind the item there, with all that is inside of it. Gives false when it is damaged or
cut, or nested more than 15 deep.

### Encoding::Protobuf

Writes and reads the messages of Protocol Buffers, whose fields have numbers in place of names.

```
type Field: u32 ? 1..536_870_911
```

The number that a field has in the description of its message.

```
type Writer<room: usize>: record {
    bytes: Bounded<u8, room>
    is_full: bool
}
```

is_full says that a field had no room, and then nothing is written any more.

```
type Span: record {
    first: usize
    count: usize
}
```

The part of a message that is still to be read. A message inside of another one is a Span too.

```
type Value: choice -> u8 {
    Number: u64
    Run: Span
    Fixed32: u32
    Fixed64: u64
    End
    Damaged
}
```

A number of a bool, an enum and every kind of int comes as Number. The low bits of one below 0 are
those of its i64. A float comes as the bits of Fixed32, and a double as those of Fixed64.

```
type Item: record {
    field: u32
    value: Value
}
```

field is 0 at the end and in a damaged message.

```
make_empty() = Writer<room>
```

```
write_number(change writer: Writer<room>, field: Field, value: u64) = none
```

Writes an int32, int64, uint32, uint64, bool or enum. Give a value below 0 as the bits of its i64.

```
write_signed(change writer: Writer<room>, field: Field, value: i64) = none
```

Writes an sint32 or sint64, which takes few bytes for small values below 0.

```
read_signed(number: u64) = i64
```

Gives the value of an sint32 or sint64 from its Number.

```
write_fixed_32(change writer: Writer<room>, field: Field, value: u32) = none
```

Writes a fixed32, or the bits of a float.

```
write_fixed_64(change writer: Writer<room>, field: Field, value: u64) = none
```

Writes a fixed64, or the bits of a double.

```
write_bytes(change writer: Writer<room>, field: Field, bytes: [u8; ..65_535]) = none
```

Writes bytes, or a string in UTF-8.

```
begin_message(change writer: Writer<room>, field: Field) = usize
```

Begins a message inside of this one. Its fields follow, and end_message takes the place that this
gives.

```
end_message(change writer: Writer<room>, first: usize) = none
```

```
take_all(bytes: [u8; ..65_535]) = Span
```

The whole of a message, to read from its beginning.

```
read(bytes: [u8; ..65_535], change span: Span) = Item
```

Reads the next field and makes the span shorter by it. A field may come in any order, and more than
once, and then the last one counts.

```
copy_run(change list: Bounded<u8, room>, bytes: [u8; ..65_535], run: Span) = bool
```

Puts the bytes of a Run into an empty list. Gives false when the list has no room for them.
