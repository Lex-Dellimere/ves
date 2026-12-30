#ifndef VES_OPERATORS_H
#define VES_OPERATORS_H

#include "reading.h"

enum Level { NO_OPERATOR, SUM, PRODUCT, COMPARE, BITWISE, RANGE, AND, OR };

typedef struct {
    enum Level level;
    int32_t first;
    int32_t second;
} Operator;

static int32_t take_one_of(Reader *reader, const char *letters) {
    int32_t letter = next(reader);
    if (letter == 0 || letter > 127 || !strchr(letters, (int)letter)) {
        return 0;
    }
    step(reader);
    return letter;
}

static Operator pass_operator(Reader *reader) {
    Operator found = {.first = next(reader)};
    if (!strchr("+-*/%&|^<>=!.", (int)found.first) || found.first == 0) {
        return found;
    }
    step(reader);
    switch (found.first) {
        case '+':
        case '-':
        case '*':
            found.second = take_one_of(reader, "%|");
            found.level = found.first == '*' ? PRODUCT : SUM;
            if (found.first == '-' && next(reader) == '>' && !found.second) {
                found.level = NO_OPERATOR;
            }
            break;
        case '/':
        case '%':
            found.level = PRODUCT;
            break;
        case '&':
        case '|':
        case '^':
            found.level = BITWISE;
            break;
        case '<':
        case '>':
            found.second = take_one_of(reader, found.first == '<' ? "<=" : ">=");
            found.level = found.second && found.second != '=' ? BITWISE : COMPARE;
            break;
        case '=':
        case '!':
            found.second = take_one_of(reader, "=");
            found.level = found.second ? COMPARE : NO_OPERATOR;
            break;
        default:
            found.second = take_one_of(reader, ".");
            found.level = found.second ? RANGE : NO_OPERATOR;
            break;
    }
    return found;
}

static bool is_logic(Operator operator) {
    return operator.level == AND || operator.level == OR;
}

// Section 4.5 of the reference: two such operators in one expression need parentheses.
static bool needs_parentheses(Operator held, Operator other) {
    if (is_logic(held)) {
        return false;
    }
    if (held.level == BITWISE || other.level == BITWISE) {
        return held.first != other.first || held.second != other.second;
    }
    return held.level == COMPARE && other.level == COMPARE;
}

// What stands around an operator: brackets in which lines go on, or a list of types, which > ends.
typedef struct {
    bool joins_lines;
    bool in_type_list;
} Surrounding;

// Reads on from an operator to the next one it could clash with in the same expression.
static bool is_mixed(Reader *reader, Operator held, Surrounding around) {
    bool wants_value = true;
    bool in_type = false;
    while (!at_end(reader)) {
        int32_t letter = next(reader);
        if (is_blank(letter) || letter == '~' || (letter == '\n' && around.joins_lines)) {
            step(reader);
        } else if (opens(letter)) {
            if (!passes_brackets(reader, 0)) {
                return false;
            }
            wants_value = false;
        } else if (letter == '"') {
            pass_text(reader);
            wants_value = false;
        } else if (is_word(letter)) {
            int word = pass_word(reader);
            if (word == RESERVED_and || word == RESERVED_or) {
                return is_logic(held) && held.level != (word == RESERVED_and ? AND : OR);
            }
            if (word == RESERVED_as) {
                in_type = true;
                wants_value = true;
            } else if (word == RESERVED_ref || (word == RESERVED_not && is_logic(held))) {
                wants_value = true;
            } else if (in_type && word >= 0) {
                wants_value = word != RESERVED_none && word != RESERVED_never;
            } else if (!wants_value || (word >= 0 && word != RESERVED_true &&
                                        word != RESERVED_false && word != RESERVED_none)) {
                return false;
            } else {
                wants_value = false;
            }
        } else if (letter == ':') {
            step(reader);
            if (next(reader) != ':') {
                return false;
            }
            step(reader);
            wants_value = true;
        } else if (letter == '-' && wants_value) {
            step(reader);
        } else if (letter == '>' && around.in_type_list) {
            return false;
        } else {
            Operator other = pass_operator(reader);
            if (other.level == NO_OPERATOR && other.first == '.') {
                wants_value = !is_digit(next(reader));
                if (wants_value) {
                    continue;
                }
                pass_word(reader);
                continue;
            }
            if (in_type && other.first == '<' && !other.second) {
                if (!passes_type_list(reader)) {
                    return false;
                }
                continue;
            }
            if (other.level == NO_OPERATOR || wants_value) {
                return false;
            }
            if (needs_parentheses(held, other)) {
                return true;
            }
            if (!is_logic(held) && held.level != COMPARE) {
                return false;
            }
            wants_value = true;
            in_type = false;
        }
    }
    return false;
}

#endif
