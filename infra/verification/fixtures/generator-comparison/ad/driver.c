/* Timed calls are in separate translation units. Marshalling is untimed. */
#define _POSIX_C_SOURCE 200809L
#include <float.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#if FLT_RADIX != 2 || FLT_MANT_DIG != 24 || FLT_MAX_EXP != 128 || FLT_EVAL_METHOD != 0
#error "binary32 evaluation required"
#endif

#ifdef RUMOCA
#include "MatchedAD.h"
typedef MatchedADState Instance;
#else
typedef struct { float a[8]; float z[13]; } Instance;
int step(const float *, float *);
#endif

#ifdef MEASURE_STORAGE
char state_bytes[sizeof(Instance)];
#ifdef RUMOCA
char scratch_bytes[RUMOCA_MATCHEDAD_SCRATCH_BYTES];
#endif
#else
static unsigned invoke(Instance *s) {
#ifdef RUMOCA
    MatchedAD_dostep(s);
    return s->rumoca_galec_error_signal_status;
#else
    return (unsigned)step(s->a, s->z);
#endif
}

static void collect(const Instance *s, float *z) {
#ifdef RUMOCA
    memcpy(z, s->y, sizeof s->y);
    memcpy(z+2, s->J, sizeof s->J);
    memcpy(z+8, s->tangent, sizeof s->tangent);
    memcpy(z+10, s->pullback, sizeof s->pullback);
#else
    memcpy(z, s->z, sizeof s->z);
#endif
}

static double now(clockid_t clock) {
    struct timespec t;
    if (clock_gettime(clock, &t) != 0) exit(1);
    return (double)t.tv_sec * 1e9 + t.tv_nsec;
}

int main(void) {
    Instance s = {0};
#ifdef RUMOCA
    MatchedAD_startup(&s);
    if (s.rumoca_galec_error_signal_status != 0u) return 2;
#endif
    for (int k = -1; k < CASES; ++k) {
        float a[8], expected[13], z[13];
        if (fread(a, sizeof *a, 8, stdin) != 8) return 3;
#ifdef RUMOCA
        memcpy(s.x, a, sizeof s.x);
        memcpy(s.direction, a+3, sizeof s.direction);
        memcpy(s.seed, a+6, sizeof s.seed);
#else
        memcpy(s.a, a, sizeof s.a);
#endif
        unsigned status = invoke(&s);
        collect(&s, expected);
        if (k < 0) {
            if (fwrite(expected, sizeof *expected, 13, stdout) != 13) return 6;
            int count = 0;
            for (int j=0; j<13; ++j) count += !isfinite(expected[j]);
            fprintf(stderr, "nan %u %d\n", status, count);
            continue;
        }
        if (status || fwrite(expected, sizeof *expected, 13, stdout) != 13) return 4;
        for (int r = 0; r < REPEATS; ++r) {
            double cpu_start = now(CLOCK_PROCESS_CPUTIME_ID);
            double wall_start = now(CLOCK_MONOTONIC);
            for (int i = 0; i < BATCH; ++i) status |= invoke(&s);
            double wall = now(CLOCK_MONOTONIC) - wall_start;
            double cpu = now(CLOCK_PROCESS_CPUTIME_ID) - cpu_start;
            collect(&s, z);
            if (status || memcmp(z, expected, sizeof z) != 0) return 5;
            fprintf(stderr, "%.8f %.8f\n", wall / BATCH, cpu / BATCH);
        }
    }
    return 0;
}
#endif
