// Answers requests from trees.lisp on its input. Each request is a line and a source text.
//   tree SIZE           every node: depth, start, end, marks, field, kind
//   time SIZE           milliseconds of processor time that one parse takes
//   walk 0              milliseconds of processor time for a fixed walk through memory
//   first SIZE          the first error: start and kind, or nothing
//   edit SIZE START OLD NEW   the text after an edit of the last tree: whether both parses agree
//   query SIZE          reads a query: nothing, or the place and kind of its mistake
//   captures SIZE       every capture of the query: start, end, pattern, match, name, kind
// A line with a dot ends each answer.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "api.h"

const TSLanguage *tree_sitter_ves(void);

typedef struct {
    char *text;
    uint32_t size;
} Source;

static TSParser *parser;
static TSTree *kept;
static Source kept_source;
static TSQuery *query;

static Source read_source(uint32_t size) {
    Source source = {malloc(size + 1), size};
    if (fread(source.text, 1, size, stdin) != size) {
        exit(1);
    }
    source.text[size] = 0;
    return source;
}

static TSTree *parse(Source source, const TSTree *old) {
    return ts_parser_parse_string(parser, old, source.text, source.size);
}

static void keep(TSTree *tree, Source source) {
    if (kept) {
        ts_tree_delete(kept);
        free(kept_source.text);
    }
    kept = tree;
    kept_source = source;
}

static bool walk(TSTreeCursor *cursor, unsigned *depth) {
    if (ts_tree_cursor_goto_first_child(cursor)) {
        ++*depth;
        return true;
    }
    while (!ts_tree_cursor_goto_next_sibling(cursor)) {
        if (!ts_tree_cursor_goto_parent(cursor)) {
            return false;
        }
        --*depth;
    }
    return true;
}

static const char *kind_of(TSNode node) {
    const char *kind = ts_node_type(node);
    return kind[0] == '\n' ? "\\n" : kind;
}

static void print_tree(const TSTree *tree) {
    TSTreeCursor cursor = ts_tree_cursor_new(ts_tree_root_node(tree));
    unsigned depth = 0;
    do {
        TSNode node = ts_tree_cursor_current_node(&cursor);
        const char *field = ts_tree_cursor_current_field_name(&cursor);
        printf("%u %u %u %c%c%c %s %s\n", depth, ts_node_start_byte(node), ts_node_end_byte(node),
               ts_node_is_named(node) ? 'n' : '-', ts_node_is_missing(node) ? 'm' : '-',
               ts_node_has_error(node) ? 'e' : '-', field ? field : "-", kind_of(node));
    } while (walk(&cursor, &depth));
    ts_tree_cursor_delete(&cursor);
}

static void print_first_error(const TSTree *tree) {
    TSNode root = ts_tree_root_node(tree);
    if (!ts_node_has_error(root)) {
        return;
    }
    TSTreeCursor cursor = ts_tree_cursor_new(root);
    unsigned depth = 0;
    do {
        TSNode node = ts_tree_cursor_current_node(&cursor);
        if (ts_node_is_error(node) || ts_node_is_missing(node)) {
            const char *mark = ts_node_is_missing(node) ? "MISSING " : "";
            printf("%u %s%s\n", ts_node_start_byte(node), mark, kind_of(node));
            break;
        }
    } while (walk(&cursor, &depth));
    ts_tree_cursor_delete(&cursor);
}

static bool same_node(TSNode one, TSNode two) {
    return strcmp(ts_node_type(one), ts_node_type(two)) == 0 &&
           ts_node_start_byte(one) == ts_node_start_byte(two) &&
           ts_node_end_byte(one) == ts_node_end_byte(two) &&
           ts_node_is_missing(one) == ts_node_is_missing(two);
}

static void compare(const TSTree *one, const TSTree *two) {
    TSTreeCursor left = ts_tree_cursor_new(ts_tree_root_node(one));
    TSTreeCursor right = ts_tree_cursor_new(ts_tree_root_node(two));
    unsigned left_depth = 0;
    unsigned right_depth = 0;
    bool goes_on = true;
    while (goes_on) {
        TSNode node = ts_tree_cursor_current_node(&left);
        if (left_depth != right_depth || !same_node(node, ts_tree_cursor_current_node(&right))) {
            printf("%u %s\n", ts_node_start_byte(node), ts_node_type(node));
            break;
        }
        goes_on = walk(&left, &left_depth);
        if (goes_on != walk(&right, &right_depth)) {
            printf("%u one tree ends\n", ts_node_start_byte(node));
            break;
        }
    }
    ts_tree_cursor_delete(&left);
    ts_tree_cursor_delete(&right);
}

static TSPoint point_at(Source source, uint32_t place) {
    TSPoint point = {0, 0};
    for (uint32_t at = 0; at < place; at++) {
        point.column = source.text[at] == '\n' ? 0 : point.column + 1;
        point.row += source.text[at] == '\n';
    }
    return point;
}

static void edit(Source source, uint32_t start, uint32_t old_size, uint32_t new_size) {
    TSInputEdit change = {
        start,
        start + old_size,
        start + new_size,
        point_at(kept_source, start),
        point_at(kept_source, start + old_size),
        point_at(source, start + new_size),
    };
    ts_tree_edit(kept, &change);
    TSTree *again = parse(source, kept);
    TSTree *fresh = parse(source, NULL);
    compare(again, fresh);
    ts_tree_delete(fresh);
    keep(again, source);
}

static void read_query(Source source) {
    uint32_t place = 0;
    uint32_t kind = 0;
    query = ts_query_new(tree_sitter_ves(), source.text, source.size, &place, &kind);
    if (!query) {
        printf("%u %u\n", place, kind);
    }
}

static double milliseconds_since(clock_t start) {
    return (double)(clock() - start) * 1000 / CLOCKS_PER_SEC;
}

// Each step needs the one before it, so the time tells how fast this machine follows pointers.
static void print_walk(void) {
    enum { PLACES = 1 << 17, STEPS = 1 << 24 };
    static uint32_t next[PLACES];
    volatile uint32_t end;

    for (uint32_t place = 0; place < PLACES; place++) {
        next[place] = (place * 40501u + 12345u) % PLACES;
    }

    clock_t start = clock();
    uint32_t place = 0;

    for (uint32_t step = 0; step < STEPS; step++) {
        place = next[place];
    }

    end = place;
    (void)end;
    printf("%.3f\n", milliseconds_since(start));
}

static void print_captures(const TSTree *tree) {
    TSQueryCursor *cursor = ts_query_cursor_new();
    TSQueryMatch match;
    uint32_t place;
    uint32_t length;
    ts_query_cursor_exec(cursor, query, ts_tree_root_node(tree));
    while (ts_query_cursor_next_capture(cursor, &match, &place)) {
        TSQueryCapture capture = match.captures[place];
        printf("%u %u %u %u %s %s\n", ts_node_start_byte(capture.node),
               ts_node_end_byte(capture.node), match.pattern_index, match.id,
               ts_query_capture_name_for_id(query, capture.index, &length), kind_of(capture.node));
    }
}

int main(void) {
    char line[200];
    parser = ts_parser_new();
    if (!ts_parser_set_language(parser, tree_sitter_ves())) {
        fprintf(stderr, "the library does not take this version of the parser\n");
        return 1;
    }
    while (fgets(line, sizeof line, stdin)) {
        char order[20];
        uint32_t size = 0;
        uint32_t start = 0;
        uint32_t old_size = 0;
        uint32_t new_size = 0;
        sscanf(line, "%19s %u %u %u %u", order, &size, &start, &old_size, &new_size);
        Source source = read_source(size);
        if (strcmp(order, "query") == 0) {
            read_query(source);
        } else if (strcmp(order, "walk") == 0) {
            free(source.text);
            print_walk();
        } else if (strcmp(order, "edit") == 0) {
            edit(source, start, old_size, new_size);
        } else {
            clock_t start = clock();
            keep(parse(source, NULL), source);
            double passed = milliseconds_since(start);
            if (strcmp(order, "tree") == 0) {
                print_tree(kept);
            } else if (strcmp(order, "time") == 0) {
                printf("%.3f\n", passed);
            } else if (strcmp(order, "captures") == 0) {
                print_captures(kept);
            } else {
                print_first_error(kept);
            }
        }
        printf(".\n");
        fflush(stdout);
    }
    return 0;
}
