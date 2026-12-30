/* Runs a program and disturbs its getrandom calls: mode 1 shortens, 2 interrupts, 3 fails one call.
 */
#include <stdio.h>
#include <stdlib.h>
#include <sys/ptrace.h>
#include <sys/user.h>
#include <sys/wait.h>
#include <unistd.h>

int main(int count, char **words) {
    int mode = atoi(words[1]);
    int fail_at = atoi(words[2]);
    pid_t child = fork();
    if (child == 0) {
        ptrace(PTRACE_TRACEME, 0, 0, 0);
        execv(words[3], words + 3);
        _exit(99);
    }

    int status;
    waitpid(child, &status, 0);
    ptrace(PTRACE_SETOPTIONS, child, 0, PTRACE_O_TRACESYSGOOD | PTRACE_O_EXITKILL);
    int entering = 1;
    long long forced = 0;
    int is_forced = 0;
    int calls = 0;
    int disturbed = 0;
    unsigned random_state = 12345;
    for (;;) {
        ptrace(PTRACE_SYSCALL, child, 0, 0);
        waitpid(child, &status, 0);
        if (WIFEXITED(status)) {
            fprintf(stderr, "calls %d, disturbed %d\n", calls, disturbed);
            return WEXITSTATUS(status);
        }

        struct user_regs_struct registers;
        ptrace(PTRACE_GETREGS, child, 0, &registers);
        if (entering && registers.orig_rax == 318) {
            calls++;
            if (mode == 1 && registers.rsi > 1) {
                registers.rsi = 1 + rand_r(&random_state) % (registers.rsi - 1);
                disturbed++;
            } else if ((mode == 2 && rand_r(&random_state) % 2) ||
                       (mode == 3 && calls == fail_at)) {
                registers.orig_rax = 9999;
                forced = mode == 2 ? -4 : -14;
                is_forced = 1;
                disturbed++;
            }

            ptrace(PTRACE_SETREGS, child, 0, &registers);
        } else if (!entering && is_forced) {
            registers.rax = forced;
            is_forced = 0;
            ptrace(PTRACE_SETREGS, child, 0, &registers);
        }

        entering = !entering;
    }
}
