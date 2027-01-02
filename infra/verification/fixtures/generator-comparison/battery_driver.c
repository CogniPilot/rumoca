/* Separate translation units without LTO. Clock reads surround a batch
 * because a single scalar step may cost less than a clock read. */
#define _POSIX_C_SOURCE 200809L
#include <float.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>
#if FLT_RADIX != 2 || FLT_MANT_DIG != 24 || FLT_MAX_EXP != 128 || FLT_EVAL_METHOD != 0
#error "binary32 evaluation required"
#endif
#ifdef RUMOCA
#if WIDTH == 4
#include "BatteryComparison_Current.h"
typedef CurrentState Instance;
#define START Current_startup
#define RUN Current_dostep
#define SCRATCH RUMOCA_CURRENT_SCRATCH_BYTES
#else
#include "BatteryComparison_Voltage.h"
typedef VoltageState Instance;
#define START Voltage_startup
#define RUN Voltage_dostep
#define SCRATCH RUMOCA_VOLTAGE_SCRATCH_BYTES
#endif
#else
typedef struct { float x[WIDTH]; float y; } Instance;
#ifdef CASADI
int step(const float *, float *);
#else
void step(const float *, float *);
#endif
#endif

#ifdef MEASURE_STORAGE
char io_bytes[(WIDTH + 1) * sizeof(float)];
#ifdef RUMOCA
char state_bytes[sizeof(Instance)];
char scratch_bytes[SCRATCH];
#endif
#else
static unsigned invoke(Instance *s) {
#ifdef RUMOCA
    RUN(s);
    return s->rumoca_galec_error_signal_status;
#elif defined(CASADI)
    return (unsigned)step(s->x, &s->y);
#else
    step(s->x, &s->y);
    return 0;
#endif
}

static double now_ns(clockid_t clock) {
    struct timespec t;
    if (clock_gettime(clock, &t) != 0) exit(1);
    return (double)t.tv_sec * 1e9 + (double)t.tv_nsec;
}

int main(void) {
    for (int k = -1; k < 64; ++k) {
        Instance s = {0};
        if (fread(s.x, sizeof(float), WIDTH, stdin) != WIDTH) return 1;
#ifdef RUMOCA
        s.samplePeriod = 0.01f;
        START(&s);
        if (s.rumoca_galec_error_signal_status != 0u) return 2;
#endif
        unsigned status = invoke(&s);
        if (k < 0) {
            fprintf(stderr, "nan %u %d\n", status, !isfinite(s.y));
            continue;
        }
        if (status || fwrite(&s.y, sizeof(float), 1, stdout) != 1) return 3;
        const float expected = s.y;
        for (int repeat = 0; repeat < REPEATS; ++repeat) {
            const double wall = now_ns(CLOCK_MONOTONIC);
            const double cpu = now_ns(CLOCK_PROCESS_CPUTIME_ID);
            for (int n = 0; n < BATCH; ++n) status |= invoke(&s);
            const double elapsed = now_ns(CLOCK_PROCESS_CPUTIME_ID) - cpu;
            const double duration = now_ns(CLOCK_MONOTONIC) - wall;
            if (status || s.y != expected) return 4;
            fprintf(stderr, "%.6f %.6f\n", duration / BATCH, elapsed / BATCH);
        }
    }
    return 0;
}
#endif
