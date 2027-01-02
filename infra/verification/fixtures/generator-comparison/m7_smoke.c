/* Functional test only. QEMU loads .data and zeroes .bss from the ELF.
 * Compare against the already validated host bytes for this generator. */
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include "GeneratorComparison_DiscreteProcessCovariance.h"

__asm__(".section .rodata.expected,\"a\"\n"
        "expected:\n.incbin \"outputs.bin\"\n.previous");
extern const unsigned char expected[64][900];
static unsigned int checked;

static int check_case(DiscreteProcessCovarianceState *s) {
#ifdef REFERENCE
    collect(s);
#endif
    if (checked >= 64 || sizeof s->P != sizeof expected[0] ||
        memcmp(s->P, expected[checked], sizeof s->P)) {
        return 0;
    }
    ++checked;
    return 1;
}

/* Reuse the exact pinned input stream. No I/O inside the emulated CPU. */
#define fprintf(...) ((void)0)
#define fwrite(...) check_case(&block)
#include "parity.c"

void reset_handler(void) {
    /* Grant Cortex-M7 CP10/CP11 access before any floating-point call. */
    *(volatile uint32_t *)0xe000ed88u |= 0xfu << 20;
    __asm__ volatile ("dsb\nisb" ::: "memory");
    uint32_t status = (main() != 0 || checked != 64u);
    /* Arm semihosting SYS_EXIT_EXTENDED, ADP_Stopped_ApplicationExit. */
    uint32_t args[2] = {0x20026u, status};
    register uint32_t op __asm__("r0") = 0x20u;
    register uint32_t *data __asm__("r1") = args;
    __asm__ volatile ("bkpt 0xab" : : "r"(op), "r"(data) : "memory");
    for (;;) {}
}
