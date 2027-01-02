/* Independent binary32 checks and host batch timing, outside the step ELF. */
#define _POSIX_C_SOURCE 200809L
#include "ProductGraph.h"
#include <float.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

static const ProductGraphState inputs = {
    .U = {{1,-3,2},{4,5,-6},{7,-2,8}},
    .V = {{-2,3,1},{1,-2,4},{5,9,-7}},
    .T = {{3,1,-4},{0,2,6},{-1,2,5}}
};
static const float expected[3][3] = {{40,9,17},{-165,-5,150},{129,104,201}};

static void multiply(float a[][3], float b[][3], float y[][3]) {
    for (int i=0; i<3; ++i) {
        for (int j=0; j<3; ++j) {
            volatile float sum = 0.0f;
            for (int k=0; k<3; ++k) {
                sum = sum + a[i][k] * b[k][j];
            }
            y[i][j] = sum;
        }
    }
}

static void check(ProductGraphState *s) {
    const ProductGraphState before = *s;
    float p[3][3], w[3][3];
    multiply(s->U, s->V, p);
    multiply(p, s->T, w);
    ProductGraph_dostep(s);
    if (s->rumoca_galec_error_signal_status != 0u ||
        memcmp(s->U, before.U, sizeof s->U) ||
        memcmp(s->V, before.V, sizeof s->V) ||
        memcmp(s->T, before.T, sizeof s->T)) {
        exit(2);
    }
    for (int i=0; i<3; ++i) {
        for (int j=0; j<3; ++j) {
            if (isnan(w[i][j]) ? !isnan(s->W[i][j]) :
                    memcmp(&w[i][j], &s->W[i][j], sizeof(float)) != 0) {
                fprintf(stderr, "product mismatch [%d,%d]: %a vs %a\n", i, j,
                        (double)s->W[i][j], (double)w[i][j]);
                exit(3);
            }
        }
    }
}

static uint64_t now_ns(void) {
    struct timespec t;
    if (clock_gettime(CLOCK_MONOTONIC, &t) != 0) {
        exit(4);
    }
    return (uint64_t)t.tv_sec * UINT64_C(1000000000) + (uint64_t)t.tv_nsec;
}

/* One process per observation. Keep startup, input copies, the independent
   reference, warmup, and printing outside the measured batch. */
static int trial(ProductGraphState *s, const char *name) {
    static const ProductGraphState fractional = {
        .U = {{.25f,-.375f,1.25f},{.0625f,2.75f,-4},{8,-.25f,.5f}},
        .V = {{-1,.125f,.75f},{.5f,2,-3.75f},{2.5f,-.875f,.25f}},
        .T = {{.375f,-1,.5f},{-.25f,.25f,.25f},{1.5f,-2.75f,.125f}}
    };
    static const ProductGraphState cancellation = {
        .U = {{0x1p24f,1,-0x1p24f},{3.5f,-4,0x1p-12f},{-12,7,.5f}},
        .V = {{1,1,1},{1,2,-2},{1,-1,.5f}},
        .T = {{1,0,3},{1,-1,1},{1,2,-4}}
    };
    const ProductGraphState *source = &inputs;
    if (strcmp(name, "fractional") == 0) {
        source = &fractional;
    } else if (strcmp(name, "cancellation") == 0) {
        source = &cancellation;
    } else if (strcmp(name, "training") != 0) {
        return 7;
    }
    memcpy(s->U, source->U, sizeof s->U);
    memcpy(s->V, source->V, sizeof s->V);
    memcpy(s->T, source->T, sizeof s->T);
    check(s);
    for (int i=0; i<BATCH; ++i) {
        ProductGraph_dostep(s);
    }
    uint64_t start = now_ns();
    for (int i=0; i<BATCH; ++i) {
        ProductGraph_dostep(s);
    }
    uint64_t elapsed = now_ns() - start;
    if (s->rumoca_galec_error_signal_status != 0u ||
        memcmp(s->U, source->U, sizeof s->U) ||
        memcmp(s->V, source->V, sizeof s->V) ||
        memcmp(s->T, source->T, sizeof s->T)) {
        return 8;
    }
    printf("%llu", (unsigned long long)elapsed);
    for (int i=0; i<3; ++i) {
        for (int j=0; j<3; ++j) {
            printf(" %a", (double)s->W[i][j]);
        }
    }
    putchar('\n');
    return 0;
}

int main(int argc, char **argv) {
    ProductGraphState s = inputs;
    ProductGraph_startup(&s);
    if (s.rumoca_galec_error_signal_status != 0u) {
        return 1;
    }
    if (argc != 1) {
        return argc == 2 ? trial(&s, argv[1]) : 9;
    }
    /* Isolate loss of the low bit at each reduction separately. */
    const float identity[3][3] = {{1,0,0},{0,1,0},{0,0,1}};
    const float ones[3][3] = {{1,1,1},{1,1,1},{1,1,1}};
    s.U[0][0] = 0x1p24f;
    s.U[0][1] = 1.0f;
    s.U[0][2] = -0x1p24f;
    memcpy(s.V, ones, sizeof s.V);
    memcpy(s.T, identity, sizeof s.T);
    check(&s);
    memcpy(s.V, identity, sizeof s.V);
    memcpy(s.T, ones, sizeof s.T);
    check(&s);

    memcpy(s.T, identity, sizeof s.T);
    memcpy(s.U, identity, sizeof s.U);
    s.U[0][0] = FLT_MIN;
    check(&s);
    memcpy(s.V, ones, sizeof s.V);
    memcpy(s.T, ones, sizeof s.T);
    for (int k=0; k<3; ++k) {
        s.U[0][k] = -0.0f;
    }
    check(&s);
    /* Negative-zero products at the second site even if P is correct. */
    for (int k=0; k<3; ++k) {
        s.U[0][k] = -1.0f;
        s.T[k][0] = 0.0f;
    }
    check(&s);

    memcpy(s.T, ones, sizeof s.T);
    const float probes[] = {FLT_MAX, INFINITY, -INFINITY, NAN};
    for (size_t i=0; i<sizeof probes / sizeof probes[0]; ++i) {
        s.U[2][1] = probes[i];
        check(&s);
    }
    memcpy(s.U, inputs.U, sizeof s.U);
    memcpy(s.V, inputs.V, sizeof s.V);
    memcpy(s.T, inputs.T, sizeof s.T);
    check(&s);
    if (memcmp(s.W, expected, sizeof expected) != 0) {
        return 5;
    }
    printf("%zu %zu\n", sizeof s, sizeof s.rumoca_galec_scratch);
    for (int i=0; i<BATCH; ++i) {
        ProductGraph_dostep(&s);
    }
    for (int sample=0; sample<SAMPLES; ++sample) {
        uint64_t start = now_ns();
        for (int i=0; i<BATCH; ++i) {
            ProductGraph_dostep(&s);
        }
        uint64_t elapsed = now_ns() - start;
        if ((s.rumoca_galec_error_signal_status != 0u) ||
                (memcmp(s.W, expected, sizeof expected) != 0)) {
            return 6;
        }
        printf("%llu\n", (unsigned long long)elapsed);
    }
    return 0;
}
