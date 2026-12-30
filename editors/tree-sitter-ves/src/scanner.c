#include <stddef.h>

#include "brackets.h"
#include "operators.h"
#include "tree_sitter/alloc.h"

// The order of externals in grammar.js.
enum Token {
    LINE_END,
    UNCLOSED,
    UNOPENED,
    BLOCK_OPEN,
    RECORD_OPEN,
    QUOTE_OPEN,
    ASSEMBLY_OPEN,
    TYPE_LIST_OPEN,
    TYPE_LIST_CLOSE,
    ROUND_OPEN,
    ROUND_CLOSE,
    SQUARE_OPEN,
    SQUARE_CLOSE,
    BRACE_CLOSE,
    BINDING_START,
    BINDING_ROUND_OPEN,
    BINDING_SQUARE_OPEN,
    FUNCTION_OPEN,
    TEXT_PART,
    VALUE_OPEN,
    VALUE_CLOSE,
    DOCUMENTATION_TEXT,
    SPLICE_MARK,
    QUOTED_SPLICE_MARK,
    CONTINUED_LINE,
    RECOVERING,
    SUM_OPERATOR,
    PRODUCT_OPERATOR,
    COMPARE_OPERATOR,
    BITWISE_OPERATOR,
    RANGE_OPERATOR,
    MIXED_OPERATOR,
    FIRST_RESERVED,
};

// What the next token must be, whatever the next letter is.
enum Phase { NOTHING_DUE, UNCLOSED_DUE, LINE_END_DUE };

typedef struct {
    bool started;
    bool just_opened;
    bool line_is_over;
    bool trusted;
    uint8_t phase;
    uint8_t line_mark;
    uint16_t indent;
    uint16_t still_open;
    Brackets brackets;
} Scanner;

enum { HEAD_SIZE = offsetof(Scanner, brackets) + offsetof(Brackets, list) };

_Static_assert(sizeof(Scanner) <= TREE_SITTER_SERIALIZATION_BUFFER_SIZE, "the state must fit");

static bool give(Reader *reader, enum Token token) {
    reader->lexer->result_symbol = token;
    return true;
}

static void drop_joining(Scanner *scanner, unsigned least) {
    while (scanner->brackets.count > least && top_joins_lines(&scanner->brackets)) {
        scanner->brackets.count--;
    }
}

// Whether a header lacks its brace and a deeper line shows that the block follows all the same. The
// parser asks once before it puts the brace in and once behind it.
static bool lacks_brace(const Scanner *scanner, const Reader *reader, const bool *valid,
                        bool was_opened, unsigned column) {
    bool is_header = valid[BLOCK_OPEN] && !valid[LINE_END];
    bool is_repaired = valid[UNOPENED] && !was_opened;
    return (is_header || is_repaired) && !valid[RECOVERING] && !at_end(reader) &&
           !top_joins_lines(&scanner->brackets) && column > scanner->indent && next(reader) != '{';
}

// Reads the end of a line up to the first word of the next one. Inside round and square brackets
// and records it means nothing.
static bool read_line_end(Scanner *scanner, Reader *reader, const bool *valid, bool was_opened) {
    Brackets *brackets = &scanner->brackets;
    bool in_text = valid[TEXT_PART] && !valid[RECOVERING];
    unsigned column = 0;
    while (is_blank(next(reader)) || next(reader) == '\n') {
        column = next(reader) == '\n' ? 0 : column + 1;
        step(reader);
    }
    if (at_end(reader) && brackets->count == 0 && !in_text) {
        return false;
    }
    end_token(reader);
    reader->mark = 0;
    reader->taken = 0;
    if (lacks_brace(scanner, reader, valid, was_opened, column)) {
        push(brackets, BLOCK, scanner->indent);
        scanner->still_open = brackets->count;
        scanner->phase = LINE_END_DUE;
        scanner->indent = column;
        return give(reader, UNOPENED);
    }
    unsigned open = find_open(brackets, reader, column, &scanner->trusted);
    if (in_text) {
        drop_joining(scanner, 0);
        open = open < brackets->count ? open : brackets->count;
    }
    bool was_over = scanner->line_is_over;
    scanner->line_is_over = false;
    if (open == brackets->count && (was_over || top_joins_lines(brackets))) {
        scanner->indent = was_over ? column : scanner->indent;
        return give(reader, CONTINUED_LINE);
    }
    while (reader->taken < MARK_LENGTH) {
        step(reader);
    }
    drop_joining(scanner, open);
    scanner->still_open = open;
    scanner->phase = brackets->count > open ? UNCLOSED_DUE : NOTHING_DUE;
    scanner->line_mark = reader->mark;
    scanner->indent = column < WIDEST ? column : WIDEST;
    return give(reader, LINE_END);
}

// Gives the tokens that close the blocks end_line gave up, or the line end of a quote on one line.
static bool give_due(Scanner *scanner, Reader *reader) {
    end_token(reader);
    if (scanner->phase == UNCLOSED_DUE) {
        scanner->brackets.count--;
        scanner->phase = LINE_END_DUE;
        return give(reader, UNCLOSED);
    }
    drop_joining(scanner, scanner->still_open);
    scanner->phase = scanner->brackets.count > scanner->still_open ? UNCLOSED_DUE : NOTHING_DUE;
    return give(reader, LINE_END);
}

static bool passes_modules(Reader *reader) {
    while (is_capital(next(reader))) {
        pass_word(reader);

        for (unsigned colons = 0; colons < 2; colons++) {
            if (next(reader) != ':') {
                return false;
            }

            step(reader);
        }
    }

    return true;
}

static bool passes_text_path(Reader *reader, bool is_quoted) {
    if (!passes_modules(reader)) {
        return false;
    }

    for (;;) {
        if (is_quoted && next(reader) == '~') {
            step(reader);
        }
        if (!is_small(next(reader)) || pass_word(reader) >= 0) {
            return false;
        }
        if (next(reader) != '.') {
            return next(reader) == '}';
        }
        step(reader);
    }
}

// A brace in a text holds a value only when a name or a field read fills it.
static bool read_text(const Scanner *scanner, Reader *reader) {
    bool has_part = false;
    bool is_quoted = is_inside(&scanner->brackets, QUOTE);
    while (!at_end(reader) && next(reader) != '\n') {
        int32_t letter = next(reader);
        if (letter == '"' || letter == '\\') {
            break;
        }
        step(reader);
        if (letter == '{' || (letter == '~' && is_quoted)) {
            if (!has_part) {
                end_token(reader);
            }
            if (letter == '{' ? passes_text_path(reader, is_quoted) : is_small(next(reader))) {
                enum Token opening = letter == '{' ? VALUE_OPEN : QUOTED_SPLICE_MARK;
                return give(reader, has_part ? TEXT_PART : opening);
            }
        }
        has_part = true;
        end_token(reader);
    }
    return has_part && give(reader, TEXT_PART);
}

// A doc text runs to the next three quotes. When a tag stands before them they open the next doc,
// so this one was never closed, and its line ends here.
static bool read_documentation(Scanner *scanner, Reader *reader) {
    unsigned quotes = 0;
    unsigned place = 0;
    bool is_empty = true;
    bool is_tag = false;
    bool has_quote = false;
    end_token(reader);
    while (!at_end(reader) && !(is_tag && next(reader) == '"')) {
        int32_t letter = next(reader);
        if (letter == '"') {
            if (quotes == 0) {
                end_token(reader);
            }
            has_quote = true;
            step(reader);
            quotes++;
            if (quotes == 3) {
                return !is_empty && give(reader, DOCUMENTATION_TEXT);
            }
            continue;
        }
        if (letter == '\n') {
            place = 0;
            is_tag = false;
        } else if (!is_blank(letter)) {
            is_tag = place == 0 ? letter == '@' : is_tag && is_small(letter);
            place++;
        }
        quotes = 0;
        is_empty = false;
        step(reader);
    }
    scanner->line_is_over = true;
    return !has_quote && give(reader, LINE_END);
}

static Surrounding look_around(const Scanner *scanner) {
    return (Surrounding){
        .joins_lines = top_joins_lines(&scanner->brackets),
        .in_type_list = top_is(&scanner->brackets, TYPE_LIST),
    };
}

static bool read_word(const Scanner *scanner, Reader *reader) {
    int place = pass_word(reader);
    if (place < 0) {
        return false;
    }
    end_token(reader);
    if (place == RESERVED_and || place == RESERVED_or) {
        Operator held = {.level = place == RESERVED_and ? AND : OR};
        if (is_mixed(reader, held, look_around(scanner))) {
            return give(reader, MIXED_OPERATOR);
        }
    }
    return give(reader, (enum Token)(FIRST_RESERVED + place));
}

// Takes < for the start of a list of types only when the list is closed again.
static bool read_operator(Scanner *scanner, Reader *reader, const bool *valid) {
    Operator held = pass_operator(reader);
    end_token(reader);
    if (held.first == '<' && !held.second && valid[TYPE_LIST_OPEN]) {
        if (passes_type_list(reader)) {
            push(&scanner->brackets, TYPE_LIST, scanner->indent);
            return give(reader, TYPE_LIST_OPEN);
        }
        return valid[COMPARE_OPERATOR] && give(reader, COMPARE_OPERATOR);
    }
    if (held.level == NO_OPERATOR || !valid[SUM_OPERATOR]) {
        return false;
    }
    if (is_mixed(reader, held, look_around(scanner))) {
        return give(reader, MIXED_OPERATOR);
    }
    return give(reader, (enum Token)(SUM_OPERATOR + (held.level - SUM)));
}

static bool passes_assign(Reader *reader) {
    pass_blanks(reader);
    if (next(reader) != '=') {
        return false;
    }
    step(reader);
    return next(reader) != '=';
}

static bool passes_arrow(Reader *reader) {
    while (is_blank(next(reader)) || next(reader) == '\n') {
        step(reader);
    }
    if (next(reader) != '-') {
        return false;
    }
    step(reader);
    return next(reader) == '>';
}

// What follows the closing bracket tells a pattern and the parameters of a function from a value.
static bool read_opening(Scanner *scanner, Reader *reader, const bool *valid) {
    bool is_round = next(reader) == '(';
    enum Token binding = is_round ? BINDING_ROUND_OPEN : BINDING_SQUARE_OPEN;
    step(reader);
    end_token(reader);
    push(&scanner->brackets, is_round ? ROUND : SQUARE, scanner->indent);
    if (valid[binding] && !valid[RECOVERING]) {
        if (passes_brackets(reader, 1) && passes_assign(reader)) {
            return give(reader, binding);
        }
    } else if (is_round && valid[FUNCTION_OPEN] && !valid[RECOVERING]) {
        if (passes_brackets(reader, 1) && passes_arrow(reader)) {
            return give(reader, FUNCTION_OPEN);
        }
    }
    return give(reader, is_round ? ROUND_OPEN : SQUARE_OPEN);
}

static bool starts_binding(Reader *reader) {
    end_token(reader);
    while (is_capital(next(reader))) {
        pass_word(reader);
        pass_blanks(reader);
        if (next(reader) != ':') {
            bool has_bracket = next(reader) == '(' || next(reader) == '{';
            return has_bracket && passes_brackets(reader, 0) && passes_assign(reader) &&
                   give(reader, BINDING_START);
        }
        step(reader);
        if (next(reader) != ':') {
            return false;
        }
        step(reader);
        pass_blanks(reader);
    }
    return false;
}

// Tells a record from a block where the parser can't: each line of a record ends in a comma.
static bool looks_like_record(Reader *reader) {
    int32_t last = 0;
    pass_blanks(reader);
    if (next(reader) != '\n') {
        return true;
    }
    while (is_blank(next(reader)) || next(reader) == '\n') {
        step(reader);
    }
    while (!at_end(reader) && next(reader) != '\n') {
        last = is_blank(next(reader)) ? last : next(reader);
        step(reader);
    }
    return last == ',';
}

static bool read_brace(Scanner *scanner, Reader *reader, const bool *valid) {
    enum Kind kind = RECORD;
    step(reader);
    end_token(reader);
    if (valid[RECOVERING]) {
        kind = looks_like_record(reader) ? RECORD : BLOCK;
    } else if (valid[BLOCK_OPEN]) {
        kind = BLOCK;
    } else if (valid[QUOTE_OPEN]) {
        kind = QUOTE;
        pass_blanks(reader);
        if (next(reader) != '\n') {
            scanner->phase = LINE_END_DUE;
            scanner->still_open = scanner->brackets.count + 1;
        }
    } else if (valid[ASSEMBLY_OPEN]) {
        kind = ASSEMBLY;
    } else if (!valid[RECORD_OPEN]) {
        kind = looks_like_record(reader) ? RECORD : BLOCK;
    }
    push(&scanner->brackets, kind, scanner->indent);
    scanner->just_opened = kind == BLOCK;
    return give(reader, kind == BLOCK      ? BLOCK_OPEN
                        : kind == QUOTE    ? QUOTE_OPEN
                        : kind == ASSEMBLY ? ASSEMBLY_OPEN
                                           : RECORD_OPEN);
}

static bool close(Scanner *scanner, Reader *reader, enum Kind kind, enum Token token) {
    step(reader);
    end_token(reader);
    pop(&scanner->brackets, kind);
    return give(reader, token);
}

static bool read_closing_brace(Scanner *scanner, Reader *reader, const bool *valid) {
    if (!valid[RECOVERING] && valid[VALUE_CLOSE]) {
        step(reader);
        end_token(reader);
        return give(reader, VALUE_CLOSE);
    }
    if (!valid[RECOVERING] && valid[LINE_END] && top_is(&scanner->brackets, QUOTE)) {
        end_token(reader);
        scanner->line_mark ^= 1;
        return give(reader, LINE_END);
    }
    return close(scanner, reader, RECORD, BRACE_CLOSE);
}

static bool read_token(Scanner *scanner, Reader *reader, const bool *valid) {
    bool recovering = valid[RECOVERING];
    int32_t letter = next(reader);
    switch (letter) {
        case '(':
        case '[':
            return read_opening(scanner, reader, valid);
        case '{':
            return read_brace(scanner, reader, valid);
        case ')':
            return close(scanner, reader, ROUND, ROUND_CLOSE);
        case ']':
            return close(scanner, reader, SQUARE, SQUARE_CLOSE);
        case '}':
            return read_closing_brace(scanner, reader, valid);
        case '~':
            if (is_inside(&scanner->brackets, ASSEMBLY)) {
                return false;
            }
            step(reader);
            end_token(reader);
            return give(reader, is_inside(&scanner->brackets, QUOTE) ? QUOTED_SPLICE_MARK
                                                                     : SPLICE_MARK);
        default:
            break;
    }
    if (is_inside(&scanner->brackets, ASSEMBLY)) {
        return false;
    }
    if (is_small(letter)) {
        return read_word(scanner, reader);
    }
    if (recovering) {
        return false;
    }
    if (is_capital(letter)) {
        return valid[BINDING_START] && starts_binding(reader);
    }
    if (letter == '>' && top_is(&scanner->brackets, TYPE_LIST)) {
        return close(scanner, reader, TYPE_LIST, TYPE_LIST_CLOSE);
    }
    return (valid[SUM_OPERATOR] || valid[TYPE_LIST_OPEN]) && read_operator(scanner, reader, valid);
}

static bool scan(Scanner *scanner, Reader *reader, const bool *valid) {
    bool in_text = valid[TEXT_PART] && !valid[RECOVERING];
    bool was_opened = scanner->just_opened;
    scanner->just_opened = false;
    if (scanner->phase != NOTHING_DUE) {
        return give_due(scanner, reader);
    }
    if (in_text && !at_end(reader) && next(reader) != '\n') {
        return read_text(scanner, reader);
    }
    if (valid[DOCUMENTATION_TEXT] && !valid[RECOVERING]) {
        return read_documentation(scanner, reader);
    }
    while (is_blank(next(reader))) {
        reader->lexer->advance(reader->lexer, true);
    }
    if (next(reader) == '\n' || at_end(reader) || !scanner->started) {
        scanner->started = true;
        return read_line_end(scanner, reader, valid, was_opened);
    }
    return read_token(scanner, reader, valid);
}

void *tree_sitter_ves_external_scanner_create(void) {
    return ts_calloc(1, sizeof(Scanner));
}

void tree_sitter_ves_external_scanner_destroy(void *payload) {
    ts_free(payload);
}

unsigned tree_sitter_ves_external_scanner_serialize(void *payload, char *buffer) {
    const Scanner *scanner = payload;
    unsigned size = HEAD_SIZE + scanner->brackets.count * sizeof(Bracket);
    memcpy(buffer, scanner, size);
    return size;
}

void tree_sitter_ves_external_scanner_deserialize(void *payload, const char *buffer,
                                                  unsigned length) {
    memset(payload, 0, HEAD_SIZE);
    if (length > 0) {
        memcpy(payload, buffer, length);
    }
}

bool tree_sitter_ves_external_scanner_scan(void *payload, TSLexer *lexer, const bool *valid) {
    Reader reader = {.lexer = lexer};
    return scan(payload, &reader, valid);
}
