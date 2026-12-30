/* A plugin for QEMU 10 that ends the run at the first load or store that is not lined up. */
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

struct qemu_plugin_tb;
struct qemu_plugin_insn;

typedef void (*TranslateCallback)(uint64_t id, struct qemu_plugin_tb *block);
typedef void (*MemoryCallback)(unsigned int core, uint32_t info, uint64_t address, void *place);

extern void qemu_plugin_register_vcpu_tb_trans_cb(uint64_t id, TranslateCallback callback);
extern size_t qemu_plugin_tb_n_insns(const struct qemu_plugin_tb *block);
extern struct qemu_plugin_insn *qemu_plugin_tb_get_insn(
    const struct qemu_plugin_tb *block,
    size_t index
);
extern uint64_t qemu_plugin_insn_vaddr(const struct qemu_plugin_insn *instruction);
extern unsigned int qemu_plugin_mem_size_shift(uint32_t info);
extern bool qemu_plugin_mem_is_store(uint32_t info);
extern void qemu_plugin_register_vcpu_mem_cb(
    struct qemu_plugin_insn *instruction,
    MemoryCallback callback,
    int flags,
    int directions,
    void *place
);

__attribute__((visibility("default"))) int qemu_plugin_version = 4;

static const int no_registers = 0;
static const int reads_and_writes = 3;
static const int found_one = 99;

static void check_access(unsigned int core, uint32_t info, uint64_t address, void *place)
{
    uint64_t size = 1ull << qemu_plugin_mem_size_shift(info);
    const char *kind = qemu_plugin_mem_is_store(info) ? "store" : "load";

    (void)core;

    if (address % size == 0) {
        return;
    }

    fprintf(
        stderr,
        "not lined up: a %s of %llu bytes at 0x%llx, by the code at 0x%llx\n",
        kind,
        (unsigned long long)size,
        (unsigned long long)address,
        (unsigned long long)(uintptr_t)place
    );

    _Exit(found_one);
}

static void watch_block(uint64_t id, struct qemu_plugin_tb *block)
{
    size_t count = qemu_plugin_tb_n_insns(block);

    (void)id;

    for (size_t i = 0; i < count; i += 1) {
        struct qemu_plugin_insn *instruction = qemu_plugin_tb_get_insn(block, i);
        void *place = (void *)(uintptr_t)qemu_plugin_insn_vaddr(instruction);

        qemu_plugin_register_vcpu_mem_cb(
            instruction,
            check_access,
            no_registers,
            reads_and_writes,
            place
        );
    }
}

__attribute__((visibility("default"))) int qemu_plugin_install(
    uint64_t id,
    const void *info,
    int argument_count,
    char **arguments
)
{
    (void)info;
    (void)argument_count;
    (void)arguments;
    qemu_plugin_register_vcpu_tb_trans_cb(id, watch_block);

    return 0;
}
