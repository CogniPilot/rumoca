/* Host-only diagnostic for QEMU's single-core Arm system emulator.
 * Requires the external QEMU plugin API v4 header. No guest code changes. */
#include <qemu-plugin.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

QEMU_PLUGIN_EXPORT int qemu_plugin_version = QEMU_PLUGIN_VERSION;

#ifndef CASES
#define CASES 64
#endif
enum phase { OUTSIDE, AWAIT_ENTRY, INSIDE, FAILED };
static enum phase phase;
static uint64_t call_pc, entry_pc;
static size_t completed;
static struct events {
    uint64_t dispatch, reads, writes, read_bytes, write_bytes;
} steps[CASES];

/* A single direct Thumb BL (4 bytes) in main brackets every step. Count
 * the entry instruction, return instruction and any nested callees. */
static void dispatch(unsigned cpu, void *opaque) {
    uint64_t pc = (uintptr_t)opaque;
    if (cpu != 0 || phase == FAILED) {
        phase = FAILED;
    } else if (phase == AWAIT_ENTRY) {
        phase = pc == entry_pc ? INSIDE : FAILED;
    } else if (pc == call_pc) {
        phase = phase == OUTSIDE && completed < CASES ? AWAIT_ENTRY : FAILED;
    } else if (pc == call_pc + 4) {
        if (phase != INSIDE) {
            phase = FAILED;
            return;
        }
        ++completed;
        phase = OUTSIDE;
    } else if (pc == entry_pc) {
        phase = FAILED;
    }
    if (phase == INSIDE) {
        ++steps[completed].dispatch;
    }
}

static void access_data(unsigned cpu, qemu_plugin_meminfo_t info,
                        uint64_t address, void *opaque) {
    (void)address;
    (void)opaque;
    if (cpu != 0 || phase != INSIDE) {
        return;
    }
    struct events *current = &steps[completed];
    uint64_t bytes = UINT64_C(1) << qemu_plugin_mem_size_shift(info);
    if (qemu_plugin_mem_is_store(info)) {
        ++current->writes;
        current->write_bytes += bytes;
    } else {
        ++current->reads;
        current->read_bytes += bytes;
    }
}

static void instrument(qemu_plugin_id_t id, struct qemu_plugin_tb *block) {
    (void)id;
    size_t length = qemu_plugin_tb_n_insns(block);
    for (size_t i = 0; i < length; ++i) {
        struct qemu_plugin_insn *op = qemu_plugin_tb_get_insn(block, i);
        uintptr_t pc = qemu_plugin_insn_vaddr(op);
        qemu_plugin_register_vcpu_insn_exec_cb(
            op, dispatch, QEMU_PLUGIN_CB_NO_REGS, (void *)pc);
        qemu_plugin_register_vcpu_mem_cb(
            op, access_data, QEMU_PLUGIN_CB_NO_REGS, QEMU_PLUGIN_MEM_RW, NULL);
    }
}

static void report(qemu_plugin_id_t id, void *opaque) {
    (void)id;
    (void)opaque;
    if (phase != OUTSIDE || completed != CASES) {
        fprintf(stderr, "Invalid step boundaries after %zu calls\n", completed);
        return; /* The driver requires exactly CASES complete records. */
    }
    for (size_t i = 0; i < completed; ++i) {
        const struct events *step = &steps[i];
        printf("%zu,%" PRIu64 ",%" PRIu64 ",%" PRIu64 ",%" PRIu64 ",%" PRIu64 "\n",
               i, step->dispatch, step->reads, step->writes,
               step->read_bytes, step->write_bytes);
    }
    fflush(stdout);
}

QEMU_PLUGIN_EXPORT int qemu_plugin_install(qemu_plugin_id_t id,
                                           const qemu_info_t *info,
                                           int argc, char **argv) {
    if (argc != 2 || !info->system_emulation || info->system.smp_vcpus != 1 ||
        strcmp(info->target_name, "arm") != 0) {
        return -1;
    }
    char *site_end, *entry_end;
    if (strncmp(argv[0], "site=", 5) || strncmp(argv[1], "entry=", 6)) {
        return -1;
    }
    call_pc = strtoull(argv[0] + 5, &site_end, 16);
    entry_pc = strtoull(argv[1] + 6, &entry_end, 16);
    if (*site_end || *entry_end || !call_pc || !entry_pc ||
        call_pc > UINT32_MAX - 4 || entry_pc > UINT32_MAX ||
        call_pc == entry_pc || call_pc + 4 == entry_pc) {
        return -1;
    }
    qemu_plugin_register_vcpu_tb_trans_cb(id, instrument);
    qemu_plugin_register_atexit_cb(id, report, NULL);
    return 0;
}
