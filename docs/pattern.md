# Pattern

Pattern tells whether text has the form of a regular expression, and finds the first part of a text
that has it. The build turns the form into a table, so the board holds no compiler for patterns. A
table takes 131 bytes and one for each cell, and a byte of text about 16 instructions on RISC-V.

A pattern holds letters, sets such as `[0-9a-f]` and `[^,]`, `.` for every byte but the line feed,
groups in `( )`, choices with `|`, and the marks `*`, `+` and `?`. `\d`, `\w` and `\s` stand for
digits, letters of words and spaces, and `\D`, `\W` and `\S` for all others. A backslash in front of
a sign means the sign itself. In a text of Ves it is written twice, as in `"\\d+"`.

`fits` looks at the whole text, so a pattern needs no `^` or `$`. The library refuses both, and also
counts such as `a{3}`, names such as `[:digit:]`, a mark behind a mark, and a `]` that closes
nothing. A pattern has at most 63 letters and sets, 8 groups inside of each other, and 127 states.

```
use Pattern
use Text::NumberText

form: text = "\\+CSQ: [0-9]+,[0-9]+\\r\\nOK\\r\\n"

size: usize = Pattern::count_cells(form)

quality: Pattern::Table<size> = Pattern::make(form)

number: Pattern::Table<6> = Pattern::make("[0-9]+")

@doc """
Checks the whole answer of a modem, and takes the strength of its signal out of it.
"""
reactor Main {
    on start {
        answer: [u8; 17] = "+CSQ: 21,99\r\nOK\r\n"

        part = when (Pattern::fits(quality, answer), Pattern::find(number, answer)) {
            (true, Some(part)) -> part
            _ -> Linux::exit(1)
        }

        when NumberText::to_i64(Pattern::copy_part(answer, part)) {
            Some(strength) -> Log::info("the signal has a strength of {strength}")
            Nothing -> none
        }

        Linux::exit(0)
    }
}
```

Tables are values outside of functions. `count_cells` gives the size of one. The build stops with
V0410 when a pattern is wrong or its table too small, and `check Pattern::find_fault(form) == 0`
tells the number of the wrong letter. A pattern with too many states stops it with `size is outside
Size`.

For bytes that come one at a time, keep a `State`, begin with `table.first`, and call `follow` for
each byte. No buffer is needed.

## Reference

### Pattern

Tells whether text has a form such as "-?[0-9]+", by a table that the build makes.

```
type Size: usize ? 1..8128
```

```
type State: u8
```

What a text has reached in a table. Text goes in byte by byte with follow.

```
type Table<cells: Size>: record {
    groups: [u8; 129]
    width: u8
    first: State
    next: [State; cells]
}
```

groups has the group of each letter, and that of all bytes above 127. next has the state behind each
state and group, and its highest bit says that the text fits.

```
type Part: record {
    first: usize
    count: usize
}
```

A part of a text: count bytes from the place first on.

```
lost: State = 0
```

```
make(pattern: [u8; ..256]) = Table<cells> ? is_pattern(pattern) and has_room(pattern, cells)
```

Makes the table of a pattern. When the build stops here, find_fault gives the number of the wrong
letter, and count_cells the size that the table needs.

```
is_pattern(pattern: [u8; ..256]) = bool
```

```
find_fault(pattern: [u8; ..256]) = usize
```

Gives the number of the first letter that is wrong in a pattern, or 0 for a right one.

```
has_room(pattern: [u8; ..256], cells: usize) = bool
```

```
count_cells(pattern: [u8; ..256]) = usize
```

Gives 65,535 for a pattern with too many states. No table is that large, so the build stops with
"size is outside Size".

```
follow(table: Table<cells>, state: State, byte: u8) = State
```

Gives the state behind one more byte.

```
is_fitting(state: State) = bool
```

Tells whether the bytes so far have the form of the pattern.

```
fits(table: Table<cells>, text: [u8; ..65_535]) = bool
```

Tells whether a whole text has the form of the pattern.

```
measure(table: Table<cells>, text: [u8; ..65_535]) = Maybe<usize>
```

Gives the length of the longest beginning of a text that has the form of the pattern.

```
find(table: Table<cells>, text: [u8; ..65_535]) = Maybe<Part>
```

Finds the first part of a text that has the form, and the longest one from there. A text of 100
bytes takes up to 5,050 looks at a byte.

```
copy_part(text: [u8; ..count], part: Part) = Bounded<u8, count>
```

Gives the bytes of a part that find has found.
