#define _POSIX_C_SOURCE 200809L
#include "model.h"
#include "replay-refs.h"
#include <assert.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

enum { worlds = 64, ticks = 24, nq = 21, nv = 20, motors = 14 };
static struct {
    double q[worlds][nq];
    double v[worlds][nv];
    double effort[worlds][ticks][motors];
    double expected[worlds][nq + nv];
} fixture;

static void check(fmi3Status status, const char *name) {
    if (status > fmi3Warning) {
        fprintf(stderr, "%s returned FMI status %d\n", name, status);
        exit(1);
    }
}

static void read_data(void) {
    FILE *file = fopen("../native-fixture.bin", "rb");
    assert(file && fread(&fixture, sizeof fixture, 1, file) == 1 && fgetc(file) == EOF);
    fclose(file);
}

static void set_inputs(fmi3Instance instance, const double q[nq], const double v[nv],
        const double effort[motors], const double warm[nv]) {
    static const fmi3ValueReference refs[] = {vr_q, vr_v, vr_effort, vr_warm};
    double input[nq + 2 * nv + motors];
    memcpy(input, q, nq * sizeof(double));
    memcpy(input + nq, v, nv * sizeof(double));
    memcpy(input + nq + nv, effort, motors * sizeof(double));
    memcpy(input + nq + nv + motors, warm, nv * sizeof(double));
    check(fmi3SetFloat64(instance, refs, 4, input, sizeof input / sizeof *input), "set state and effort");
}

static void read_outputs(fmi3Instance instance, double value[nq + 2 * nv + 2], bool diagnostics) {
#ifdef RMC_WALK_PACKED_OUTPUT
    const fmi3ValueReference result_ref = vr_result;
    check(fmi3GetFloat64(instance, &result_ref, 1, value, nq + 2 * nv + 2), "read packed step");
    (void)diagnostics;
#else
    static const fmi3ValueReference refs[] = {vr_nextQ, vr_nextV, vr_acceleration};
    check(fmi3GetFloat64(instance, refs, 3, value, nq + 2 * nv), "read step");
    if (diagnostics) {
        const fmi3ValueReference count_ref = vr_count;
        const fmi3ValueReference convergence_ref = vr_converged;
        int64_t count;
        fmi3Boolean converged;
        check(fmi3GetInt64(instance, &count_ref, 1, &count, 1), "read contacts");
        check(fmi3GetBoolean(instance, &convergence_ref, 1, &converged, 1), "read convergence");
        value[nq + 2 * nv] = (double)count;
        value[nq + 2 * nv + 1] = converged;
    }
#endif
}

static double seconds(void) {
    struct timespec now;
    if (clock_gettime(CLOCK_MONOTONIC_RAW, &now)) exit(2);
    return (double)now.tv_sec + (double)now.tv_nsec * 1e-9;
}

int main(int argc, char **argv) {
    assert(argc == 2);
    const int repetitions = atoi(argv[1]);
    read_data();
    fmi3Instance instance = fmi3InstantiateCoSimulation("walking replay", model_token, NULL,
        false, false, false, false, NULL, 0, NULL, NULL, NULL);
    assert(instance);
    double initial_warm[nv] = {0};
    check(fmi3EnterInitializationMode(instance, false, 0, 0, false, 0), "enter initialization");
    set_inputs(instance, fixture.q[0], fixture.v[0], fixture.effort[0][0], initial_warm);
    check(fmi3ExitInitializationMode(instance), "exit initialization");

    double checksum = 0, elapsed = 0;
    int unconverged = 0;
    const int first = repetitions ? -2 : 0;
    const int end = repetitions ? repetitions : 1;
    for (int repetition = first; repetition < end; ++repetition) {
        for (int world = 0; world < worlds; ++world) {
            double q[nq], v[nv], warm[nv] = {0};
            memcpy(q, fixture.q[world], sizeof q);
            memcpy(v, fixture.v[world], sizeof v);
            const double begin = seconds();
            for (int tick = 0; tick < ticks; ++tick) {
                double value[nq + 2 * nv + 2];
                set_inputs(instance, q, v, fixture.effort[world][tick], warm);
                read_outputs(instance, value, repetitions == 0);
                memcpy(q, value, sizeof q);
                memcpy(v, value + nq, sizeof v);
                memcpy(warm, value + nq + nv, sizeof warm);
                if (!repetitions) {
                    unconverged += value[nq + 2 * nv + 1] == 0;
                    const double contact_count = value[nq + 2 * nv];
                    assert(fwrite(&contact_count, sizeof contact_count, 1, stdout) == 1);
                    assert(fwrite(value, sizeof *value, nq + 2 * nv, stdout) == nq + 2 * nv);
                } else {
                    checksum += q[2] + v[0] + warm[5];
                }
            }
            if (repetition >= 0) elapsed += seconds() - begin;
        }
    }
    if (repetitions) {
        printf("{\"steps\":%d,\"usPerStep\":%.9g,\"checksum\":%.17g}\n",
            repetitions * worlds * ticks, 1e6 * elapsed / (repetitions * worlds * ticks), checksum);
    } else {
        fprintf(stderr, "Unconverged steps: %d of %d\n", unconverged, worlds * ticks);
    }
    fmi3FreeInstance(instance);
    return 0;
}
