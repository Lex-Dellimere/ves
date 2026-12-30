#ifndef VES_BRACKETS_H
#define VES_BRACKETS_H

#include "reading.h"

// Inside the kinds before BLOCK a line end means nothing. From BLOCK on it ends a statement.
enum Kind { ROUND, SQUARE, TYPE_LIST, RECORD, BLOCK, QUOTE, ASSEMBLY };

enum { DEEPEST = 500, WIDEST = 4095 };

// The indent is that of the statement the bracket stands in.
typedef struct {
    uint16_t kind : 4;
    uint16_t indent : 12;
} Bracket;

typedef struct {
    uint16_t count;
    Bracket list[DEEPEST];
} Brackets;

static bool joins_lines(unsigned kind) {
    return kind < BLOCK;
}

static bool is_brace(unsigned kind) {
    return kind >= RECORD;
}

static bool top_joins_lines(const Brackets *brackets) {
    return brackets->count > 0 && joins_lines(brackets->list[brackets->count - 1].kind);
}

static bool top_is(const Brackets *brackets, unsigned kind) {
    return brackets->count > 0 && brackets->list[brackets->count - 1].kind == kind;
}

static bool is_inside(const Brackets *brackets, unsigned kind) {
    unsigned place = brackets->count;
    while (place > 0 && brackets->list[place - 1].kind != kind) {
        place--;
    }
    return place > 0;
}

static void push(Brackets *brackets, unsigned kind, unsigned indent) {
    if (brackets->count < DEEPEST) {
        brackets->list[brackets->count].kind = kind;
        brackets->list[brackets->count].indent = indent;
        brackets->count++;
    }
}

// Closes the nearest bracket of this kind. A round or square one never closes a brace.
static void pop(Brackets *brackets, unsigned kind) {
    unsigned place = brackets->count;
    while (place > 0 && !is_brace(brackets->list[place - 1].kind) &&
           brackets->list[place - 1].kind != kind) {
        place--;
    }
    if (place > 0 && is_brace(brackets->list[place - 1].kind) == is_brace(kind)) {
        brackets->count = place - 1;
    }
}

// Reads on to find which open brackets the file never closes. Of braces it gives the number,
// because the outer ones stay open when an inner one was forgotten.
static unsigned find_unclosed(const Brackets *brackets, Reader *reader, bool to_the_end,
                              bool *lost) {
    uint8_t kinds[DEEPEST];
    unsigned count = brackets->count;
    unsigned kept = brackets->count;
    for (unsigned place = 0; place < count; place++) {
        kinds[place] = brackets->list[place].kind;
        lost[place] = false;
    }
    while (!at_end(reader) && (to_the_end || (kept > 0 && !is_brace(kinds[kept - 1])))) {
        int32_t letter = next(reader);
        if (letter == '"') {
            pass_text(reader);
            continue;
        }
        step(reader);
        unsigned kind = letter == '(' || letter == ')'   ? ROUND
                        : letter == '[' || letter == ']' ? SQUARE
                                                         : RECORD;
        if (opens(letter)) {
            if (count == DEEPEST) {
                return 0;
            }
            kinds[count++] = kind;
        }
        if (!closes(letter)) {
            continue;
        }
        unsigned place = count;
        while (place > 0 && !is_brace(kinds[place - 1]) && kinds[place - 1] != kind) {
            place--;
        }
        if (place == 0 || is_brace(kinds[place - 1]) != is_brace(kind)) {
            continue;
        }
        for (unsigned passed = place; passed < kept; passed++) {
            lost[passed] = true;
        }
        count = place - 1;
        kept = kept < count ? kept : count;
    }
    unsigned braces = 0;
    for (unsigned place = 0; place < count; place++) {
        braces += is_brace(kinds[place]);
    }
    for (unsigned place = 0; place < kept; place++) {
        lost[place] = !is_brace(kinds[place]);
    }
    return braces;
}

// Whether a line that starts with this letter at this column stands outside the bracket, if the
// file is indented the usual way. A list of types is open only when its end was seen.
static bool looks_closed(Bracket bracket, int32_t letter, unsigned column) {
    if (bracket.kind == TYPE_LIST) {
        return false;
    }
    if (!is_brace(bracket.kind)) {
        return letter == '}' || (!closes(letter) && column <= bracket.indent);
    }
    return letter == '}' ? column < bracket.indent : closes(letter) || column <= bracket.indent;
}

// Gives how many brackets are still open at a line that starts here. Only brackets that the rest of
// the file never closes are given up, so the indent of a correct file changes nothing.
static unsigned find_open(const Brackets *brackets, Reader *reader, unsigned column,
                          bool *trusted) {
    unsigned least = brackets->count;
    bool has_brace = false;
    if (at_end(reader)) {
        return 0;
    }
    while (least > 0 && looks_closed(brackets->list[least - 1], next(reader), column)) {
        least--;
        has_brace = has_brace || is_brace(brackets->list[least].kind);
    }
    bool to_the_end = has_brace && !*trusted;
    if (least == brackets->count || (!to_the_end && !top_joins_lines(brackets))) {
        return brackets->count;
    }
    bool lost[DEEPEST];
    unsigned braces = find_unclosed(brackets, reader, to_the_end, lost);
    if (to_the_end) {
        *trusted = braces == 0;
    } else {
        braces = 0;
    }
    unsigned open = brackets->count;
    while (open > least) {
        bool is_lost = is_brace(brackets->list[open - 1].kind) ? braces > 0 : lost[open - 1];
        if (!is_lost) {
            break;
        }
        braces -= is_brace(brackets->list[open - 1].kind);
        open--;
    }
    return open;
}

#endif
