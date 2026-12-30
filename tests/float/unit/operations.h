// The operations of one float type. The file that includes this defines NUMBER, WORD, NOT_A_NUMBER,
// NAMED(name), ROOT, REST and NEAREST for the type.

static NUMBER NAMED(from_bits)(uint64_t bits) {
    WORD word = (WORD)bits;
    NUMBER number;
    memcpy(&number, &word, sizeof(number));

    return number;
}

static uint64_t NAMED(to_bits)(NUMBER number) {
    WORD word = NOT_A_NUMBER;

    if (!isnan(number)) {
        memcpy(&word, &number, sizeof(number));
    }

    return word;
}

// The rounding mode acts while the program runs, so no operand may be known to the compiler.
static uint64_t NAMED(calculate)(char operation, uint64_t first, uint64_t second) {
    volatile NUMBER one = NAMED(from_bits)(first);
    volatile NUMBER two = NAMED(from_bits)(second);
    volatile NUMBER whole;

    switch (operation) {
        case 'a':
            return NAMED(to_bits)(one + two);

        case 's':
            return NAMED(to_bits)(one - two);

        case 'm':
            return NAMED(to_bits)(one * two);

        case 'd':
            return NAMED(to_bits)(one / two);

        case 'q':
            return NAMED(to_bits)(ROOT(one));

        case 'r':
            return NAMED(to_bits)(REST(one, two));

        case 'l':
            return one < two;

        case 't':
            return one <= two;

        case 'e':
            return one == two;

        case 'u':
            whole = (NUMBER)first;

            return NAMED(to_bits)(whole);

        case 'i':
            whole = (NUMBER)(int64_t)first;

            return NAMED(to_bits)(whole);

        case 'f':
            return isfinite(one) != 0;

        default:
            return 0;
    }
}

static Answer NAMED(convert_unsigned)(uint64_t bits, double end) {
    volatile NUMBER number = NAMED(from_bits)(bits);
    volatile NUMBER whole = NEAREST(number);
    bool fits = whole >= 0 && whole < (NUMBER)end;

    return (Answer){fits ? (uint64_t)whole : 0, fits};
}

static Answer NAMED(convert_signed)(uint64_t bits, double end) {
    volatile NUMBER number = NAMED(from_bits)(bits);
    volatile NUMBER whole = NEAREST(number);
    bool fits = whole >= (NUMBER)-end && whole < (NUMBER)end;

    return (Answer){fits ? (uint64_t)(int64_t)whole : 0, fits};
}

static Answer NAMED(answer)(char operation, uint64_t first, uint64_t second) {
    Answer answer;

    switch (operation) {
        case 'x':
            return NAMED(convert_unsigned)(first, 0x1p64);

        case 'X':
            return NAMED(convert_unsigned)(first, 0x1p32);

        case 'y':
            return NAMED(convert_signed)(first, 0x1p63);

        case 'Y':
            answer = NAMED(convert_signed)(first, 0x1p31);
            answer.word &= 0xFFFFFFFFu;

            return answer;

        default:
            return (Answer){NAMED(calculate)(operation, first, second), 0};
    }
}
