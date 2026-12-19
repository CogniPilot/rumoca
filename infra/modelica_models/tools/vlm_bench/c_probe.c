// SPDX-License-Identifier: Apache-2.0
// Time one c-ode refresh of the VLM wing per sample, changing alpha each call.
// The model name must be upper case (it also names the header enum).
// Build with -DMODEL=<name> -DMODEL_HEADER='"<dir>/<name>_ode.h"'.
#include <stdio.h>
#include <stdlib.h>
#include <time.h>
#include MODEL_HEADER
#define CAT2(a, b) a##b
#define CAT(a, b) CAT2(a, b)
#define FN(x) CAT(MODEL, x)

static double now(void) {
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return (double)t.tv_sec + 1e-9 * (double)t.tv_nsec;
}

/* Arguments: warmups min_repeats max_repeats target_s single_s. Prints one JSON line. */
int main(int argc, char** argv) {
    if (argc != 6) { fprintf(stderr, "usage: %s warmups min max target_s single_s\n", argv[0]); return 2; }
    int warmups = atoi(argv[1]), min_repeats = atoi(argv[2]), max_repeats = atoi(argv[3]);
    double target = atof(argv[4]), single_s = atof(argv[5]);
    static double p[sizeof(FN(_default_p)) / sizeof(double)];
    for (size_t i = 0; i < sizeof(p) / sizeof(double); i++) p[i] = FN(_default_p)[i];
    double* y = calloc(CAT(CAT(RUMOCA_, MODEL), _Y_LEN), sizeof(double));
    int ia = FN(_p_slot)("alphaDeg"), icl = FN(_y_slot)("CL"), icd = FN(_y_slot)("CDi");
    if (!y || ia < 0 || icl < 0 || icd < 0) { fputs("missing slot\n", stderr); return 1; }
    double* times = calloc((size_t)max_repeats, sizeof(double));
    int n = 0, call = 0;
    double start = 0;
    for (;;) {
        /* Change alpha by a tiny amount so no evaluation can be skipped as unchanged. */
        p[ia] = 5.0 + 1e-9 * (double)(call % 2);
        double s = now();
        int status = FN(_refresh_algebraics)(0.0, y, p);
        double e = now() - s;
        if (status) { fprintf(stderr, "refresh failed: %d\n", status); return 1; }
        if (++call <= warmups) {
            /* A warm-up longer than single_s leaves time for one sample only. */
            if (e > single_s) max_repeats = 1;
            start = now();
            continue;
        }
        times[n++] = e;
        if (n >= max_repeats || (n >= min_repeats && now() - start >= target)) break;
    }
    p[ia] = 5.0;
    FN(_refresh_algebraics)(0.0, y, p);
    printf("{\"times\": [");
    for (int i = 0; i < n; i++) printf("%s%.9g", i ? ", " : "", times[i]);
    printf("], \"CL\": %.15g, \"CDi\": %.15g}\n", y[icl], y[icd]);
    return 0;
}
