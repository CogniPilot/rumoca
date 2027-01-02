/* Keep parity.c as the sole producer of inputs. Warm up, then time each call
 * on each fixed input. All generated functions are in separate units, no LTO. */
#define _POSIX_C_SOURCE 200809L
#include <float.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include "GeneratorComparison_DiscreteProcessCovariance.h"

#if FLT_RADIX != 2 || FLT_MANT_DIG != 24 || FLT_MAX_EXP != 128 || FLT_EVAL_METHOD != 0
#error "binary32 evaluation required"
#endif

static double now_ns(clockid_t clock) {
    struct timespec t;
    if (clock_gettime(clock, &t) != 0) {
        exit(1);
    }
    return (double)t.tv_sec * 1e9 + (double)t.tv_nsec;
}

/* Characterize one nonfinite input after recording the first valid result.
 * Run this separately, outside the timers and the pinned output stream. */
static void probe_fault(const DiscreteProcessCovarianceState *first) {
    static DiscreteProcessCovarianceState fault;
    memcpy(fault.A, first->A, sizeof fault.A);
    memcpy(fault.G, first->G, sizeof fault.G);
    memcpy(fault.Q, first->Q, sizeof fault.Q);
    fault.dt = first->dt;
    fault.samplePeriod = first->samplePeriod;
    fault.A[0][0] = NAN;
    DiscreteProcessCovariance_startup(&fault);
    if (fault.rumoca_galec_error_signal_status == 0u) {
        DiscreteProcessCovariance_dostep(&fault);
    }
#ifdef REFERENCE
    collect(&fault);
#endif
    int nonfinite = 0;
    for (int i = 0; i < 15; ++i) {
        for (int j = 0; j < 15; ++j) {
            nonfinite += !isfinite(fault.P[i][j]);
        }
    }
    fprintf(stderr, "nan %u %d\n", (unsigned)fault.rumoca_galec_error_signal_status, nonfinite);
}

static void measure(DiscreteProcessCovarianceState *block) {
    float first[15][15];
    if (block->rumoca_galec_error_signal_status != 0u) {
        return;
    }
    DiscreteProcessCovariance_dostep(block);
    if (block->rumoca_galec_error_signal_status != 0u) {
        return;
    }
#ifdef REFERENCE
    collect(block);
#endif
    memcpy(first, block->P, sizeof first);
    double elapsed[REPEATS], cpu[REPEATS];
    for (int repeat = 0; repeat < REPEATS; ++repeat) {
        double start = now_ns(CLOCK_MONOTONIC);
        double cpu_start = now_ns(CLOCK_PROCESS_CPUTIME_ID);
        DiscreteProcessCovariance_dostep(block);
        cpu[repeat] = now_ns(CLOCK_PROCESS_CPUTIME_ID) - cpu_start;
        elapsed[repeat] = now_ns(CLOCK_MONOTONIC) - start;
        if (block->rumoca_galec_error_signal_status != 0u) {
            return;
        }
    }
#ifdef REFERENCE
    collect(block);
#endif
    if (memcmp(first, block->P, sizeof first) != 0) {
        exit(1);
    }
    static int probed = 0;
    if (!probed) {
        probe_fault(block);
        probed = 1;
    }
    for (int repeat = 0; repeat < REPEATS; ++repeat) {
        fprintf(stderr, "%.0f %.0f\n", elapsed[repeat], cpu[repeat]);
    }
}

#define DiscreteProcessCovariance_dostep measure
#include "parity.c"
