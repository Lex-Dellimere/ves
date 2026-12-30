#ifndef VES_READING_H
#define VES_READING_H

#include <string.h>

#include "reserved_words.h"
#include "tree_sitter/parser.h"

enum { MARK_LENGTH = 24 };

// Reads letters and keeps a sum of the first ones up to a line end.
typedef struct {
    TSLexer *lexer;
    uint8_t mark;
    unsigned taken;
} Reader;

static inline int32_t next(const Reader *reader) {
    return reader->lexer->lookahead;
}

static inline bool at_end(const Reader *reader) {
    return reader->lexer->eof(reader->lexer);
}

static inline void end_token(Reader *reader) {
    reader->lexer->mark_end(reader->lexer);
}

static inline bool is_blank(int32_t letter) {
    return letter == ' ' || letter == '\t' || letter == '\r';
}

static inline bool is_small(int32_t letter) {
    return letter >= 'a' && letter <= 'z';
}

static inline bool is_capital(int32_t letter) {
    return letter >= 'A' && letter <= 'Z';
}

static inline bool is_digit(int32_t letter) {
    return letter >= '0' && letter <= '9';
}

static inline bool is_word(int32_t letter) {
    return is_small(letter) || is_capital(letter) || is_digit(letter) || letter == '_';
}

static inline bool opens(int32_t letter) {
    return letter == '(' || letter == '[' || letter == '{';
}

static inline bool closes(int32_t letter) {
    return letter == ')' || letter == ']' || letter == '}';
}

static void step(Reader *reader) {
    if (reader->taken < MARK_LENGTH) {
        bool is_last = at_end(reader) || next(reader) == '\n';
        reader->mark = (uint8_t)(reader->mark * 31 + next(reader));
        reader->taken = is_last ? MARK_LENGTH : reader->taken + 1;
    }
    if (!at_end(reader)) {
        reader->lexer->advance(reader->lexer, false);
    }
}

static void pass_blanks(Reader *reader) {
    while (is_blank(next(reader))) {
        step(reader);
    }
}

// Gives the place of the word in the list of reserved words, or -1.
static int pass_word(Reader *reader) {
    char word[16] = {0};
    unsigned length = 0;
    while (is_word(next(reader))) {
        if (length < sizeof word) {
            word[length] = (char)next(reader);
        }
        length++;
        step(reader);
    }
    if (length > LONGEST_RESERVED || !is_small(word[0])) {
        return -1;
    }
    for (int place = 0; place < RESERVED_COUNT; place++) {
        if (word[0] == reserved_words[place][0] && strcmp(word, reserved_words[place]) == 0) {
            return place;
        }
    }
    return -1;
}

static void pass_documentation(Reader *reader) {
    unsigned quotes = 0;
    while (quotes < 3 && !at_end(reader)) {
        quotes = next(reader) == '"' ? quotes + 1 : 0;
        step(reader);
    }
}

// Passes a text or a doc text whose first quote is next.
static void pass_text(Reader *reader) {
    step(reader);
    if (next(reader) == '"') {
        step(reader);
        if (next(reader) == '"') {
            step(reader);
            pass_documentation(reader);
        }
        return;
    }
    while (!at_end(reader) && next(reader) != '\n') {
        int32_t letter = next(reader);
        step(reader);
        if (letter == '"') {
            return;
        }
        if (letter == '\\' && next(reader) != '\n') {
            step(reader);
        }
    }
}

// Reads on until this many brackets have closed.
static bool passes_brackets(Reader *reader, unsigned depth) {
    do {
        int32_t letter = next(reader);
        if (at_end(reader)) {
            return false;
        }
        if (letter == '"') {
            pass_text(reader);
            continue;
        }
        depth = opens(letter) ? depth + 1 : closes(letter) ? depth - 1 : depth;
        step(reader);
    } while (depth > 0);
    return true;
}

// Reads the rest of a list of types behind its <. Anything a type can't hold ends it.
static bool passes_type_list(Reader *reader) {
    unsigned depth = 1;
    while (depth > 0) {
        int32_t letter = next(reader);
        if (is_word(letter)) {
            int word = pass_word(reader);
            if (word == RESERVED_and || word == RESERVED_or) {
                return false;
            }
            continue;
        }
        step(reader);
        if (letter == '-' && next(reader) == '>') {
            step(reader);
        } else if (letter == '<') {
            depth++;
        } else if (letter == '>') {
            depth--;
        } else if (letter == 0 || !strchr(" \t\r\n,:;.()[]+-*/%", (int)letter)) {
            return false;
        }
    }
    return true;
}

#endif
