// Lists and finds the functions.
#include "run/catalog.h"
#include <stdio.h>
#include <string.h>

static void print_entries(const Entry *list) {
    for (; list->name; list++) {
        printf("%d %s%s\n", list->number, list->name, list->domain == 32 ? " full" : "");
    }
}

static const Entry *find_entry(const Entry *list, const char *name) {
    for (; list->name; list++) {
        if (!strcmp(list->name, name)) {
            return list;
        }
    }

    return NULL;
}

void print_catalog(void) {
    print_entries(whole_entries);
    print_entries(real_entries);
}

const Entry *find_function(const char *name) {
    const Entry *found = find_entry(whole_entries, name);

    if (found) {
        return found;
    }

    return find_entry(real_entries, name);
}
