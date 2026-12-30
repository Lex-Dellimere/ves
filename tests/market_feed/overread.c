// Puts a packet of each size from 1 to 21 bytes in front of a page that may not be read.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/wait.h>
#include <unistd.h>

#include "feed.c"

int main(void)
{
    long page = sysconf(_SC_PAGESIZE);

    for (int size = 1; size <= 21; size += 1) {
        int access = PROT_READ | PROT_WRITE;
        uint8_t *pages = mmap(NULL, 2 * page, access, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);

        mprotect(pages + page, page, PROT_NONE);

        uint8_t *packet = pages + page - size;

        memset(packet, 0, size);

        pid_t child = fork();

        if (child == 0) {
            Ring *ring = aligned_alloc(64, sizeof(Ring));

            memset(ring, 0, sizeof(Ring));

            Feed feed = { .ring = ring, .next = 1 };

            feed_receive(&feed, packet, packet + size);
            _exit(0);
        }

        int status;

        waitpid(child, &status, 0);
        const char *verdict = WIFSIGNALED(status) ? "reads past the end" : "stays inside";

        printf("%2d bytes: %s\n", size, verdict);
        munmap(pages, 2 * page);
    }

    return 0;
}
