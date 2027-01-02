/* MPS2 AN500 functional replay. The first row is the separate NaN probe. */
#include <float.h>
#include <math.h>
#include <stdint.h>
#include <string.h>

#if FLT_RADIX != 2 || FLT_MANT_DIG != 24 || FLT_MAX_EXP != 128 || FLT_EVAL_METHOD != 0
#error "binary32 evaluation required"
#endif
typedef char FloatWidthCheck[sizeof(float) == 4 ? 1 : -1];

#ifdef RUMOCA
#include "MatchedAD.h"
typedef char LayoutCheck[
    sizeof(((MatchedADState *)0)->x) == 3 * sizeof(float) &&
    sizeof(((MatchedADState *)0)->direction) == 3 * sizeof(float) &&
    sizeof(((MatchedADState *)0)->seed) == 2 * sizeof(float) &&
    sizeof(((MatchedADState *)0)->y) == 2 * sizeof(float) &&
    sizeof(((MatchedADState *)0)->J) == 6 * sizeof(float) &&
    sizeof(((MatchedADState *)0)->tangent) == 2 * sizeof(float) &&
    sizeof(((MatchedADState *)0)->pullback) == 3 * sizeof(float) ? 1 : -1
];
#else
int step(const float *, float *);
#endif

__asm__(".section .rodata.ad_stream,\"a\"\n.balign 4\n"
        "inputs:\n.incbin \"inputs.bin\"\n"
        "expected:\n.incbin \"nan.bin\"\n.incbin \"outputs.bin\"\n.previous");
extern const unsigned char inputs[CASES + 1][32], expected[CASES + 1][52];

int main(void) {
#ifdef RUMOCA
    MatchedADState s = {0};
    MatchedAD_startup(&s);
    if (s.rumoca_galec_error_signal_status != 0u) return 1;
#endif
    for (unsigned i = 0; i <= CASES; ++i) {
        float a[8], z[13], want[13];
        memcpy(a, inputs[i], sizeof a);
#ifdef RUMOCA
        memcpy(s.x, a, sizeof s.x);
        memcpy(s.direction, a + 3, sizeof s.direction);
        memcpy(s.seed, a + 6, sizeof s.seed);
        MatchedAD_dostep(&s);
        if (s.rumoca_galec_error_signal_status != 0u) return 2;
        memcpy(z, s.y, sizeof s.y);
        memcpy(z + 2, s.J, sizeof s.J);
        memcpy(z + 8, s.tangent, sizeof s.tangent);
        memcpy(z + 10, s.pullback, sizeof s.pullback);
#else
        for (unsigned j = 0; j < 13; ++j) z[j] = FLT_MAX;
        if (step(a, z) != 0) return 2;
#endif
        memcpy(want, expected[i], sizeof want);
        for (unsigned j = 0; j < 13; ++j) {
            if (i == 0 && isnan(want[j]) && isnan(z[j])) continue;
            if (memcmp(&z[j], &want[j], sizeof(float))) return 3;
        }
    }
    return 0;
}

void reset_handler(void) {
    *(volatile uint32_t *)0xe000ed88u |= 0xfu << 20;
    __asm__ volatile ("dsb\nisb" ::: "memory");
    /* SYS_EXIT_EXTENDED. The emulator reports a nonzero failed check. */
    uint32_t args[2] = {0x20026u, (uint32_t)main()};
    register uint32_t op __asm__("r0") = 0x20u;
    register uint32_t *data __asm__("r1") = args;
    __asm__ volatile ("bkpt 0xab" : : "r"(op), "r"(data) : "memory");
    for (;;) {}
}
