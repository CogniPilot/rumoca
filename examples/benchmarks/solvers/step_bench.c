// SPDX-License-Identifier: Apache-2.0
#define _POSIX_C_SOURCE 200809L
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "model.h"

#ifndef RUMOCA_BENCH_STEP
#error Define RUMOCA_BENCH_STEP to the compiled advance function from rmc_assign.c
#endif

typedef struct {
    double state[2];
    size_t steps;
    double error;
    double max_order;
} Trial;

static double now(void) {
    struct timespec reading;
    if (clock_gettime(CLOCK_MONOTONIC, &reading) != 0) {
        exit(EXIT_FAILURE);
    }
    return (double)reading.tv_sec + (double)reading.tv_nsec * 1e-9;
}

static Trial solve(double method, double tolerance, int stiff) {
    _Alignas(16) unsigned char workspace[RMC_TYPED_WORKSPACE_BYTES] = {0};
    Trial trial = {{stiff ? 1.1 : 1.0, stiff ? 1.0 : 0.0}, 0, 0, 1};
    double t = 0, h = 0.01, first[2] = {0}, reuse = 0;
    double past_time[5] = {0}, past_state[5][2] = {{0}}, count = 0, order = 1;
    const double checkpoints[] = {0.001, 0.01, 0.1, 1, 5, 10};
    const size_t n = sizeof(checkpoints) / sizeof(checkpoints[0]);
    size_t checkpoint = 0;
    double end = checkpoints[checkpoint];
    while (checkpoint < n && trial.steps < 2000000) {
        if (h >= end - t) {
            h = end - t;
        }
        double result[7];
        const double* inputs[] = {&method, &t, &h, &tolerance, trial.state, first,
                                  &reuse, past_time, past_state[0], &count, &order};
        int status = RUMOCA_BENCH_STEP(inputs, result, NULL, workspace);
        if (status || !(result[2] > 0) || !(result[2] <= h) || !(t + result[2] > t) ||
            !isfinite(result[0]) || !isfinite(result[1])) {
            fprintf(stderr, "method %.0f failed at %.17g, step %zu, h %.17g, status %d\n",
                    method, t, trial.steps, h, status);
            exit(EXIT_FAILURE);
        }
        if (method >= 6) {
            memmove(past_time + 1, past_time, 4 * sizeof(*past_time));
            memmove(past_state + 1, past_state, 4 * sizeof(*past_state));
            past_time[0] = t;
            memcpy(past_state[0], trial.state, sizeof(trial.state));
            count = fmin(5, count + 1);
        }
        memcpy(trial.state, result, sizeof(trial.state));
        t = result[2] == end - t ? end : t + result[2];
        h = result[3];
        first[0] = result[4];
        first[1] = result[5];
        reuse = 1;
        order = result[6];
        trial.max_order = fmax(trial.max_order, order);
        ++trial.steps;
        if (t == end) {
            const double exact1 = cos(t) + (stiff ? 0.1 * exp(-1000*t) : 0);
            const double exact2 = stiff ? exp(-t) * (1 - 0.1/999 * expm1(-999*t)) : -sin(t);
            trial.error = fmax(trial.error, fmax(fabs(trial.state[0] - exact1), fabs(trial.state[1] - exact2)));
            if (++checkpoint < n) {
                end = checkpoints[checkpoint];
            }
        }
    }
    if (checkpoint < n) {
        fprintf(stderr, "method %.0f exhausted the step budget at %.17g\n", method, t);
        exit(EXIT_FAILURE);
    }
    return trial;
}

int main(int argc, char** argv) {
    if (argc != 5) {
        fprintf(stderr, "usage: step_bench PROBLEM METHOD TOLERANCE REPEATS\n");
        return EXIT_FAILURE;
    }
    int stiff = strcmp(argv[1], "stiff") == 0;
    if (!stiff && strcmp(argv[1], "oscillator") != 0) {
        return EXIT_FAILURE;
    }
    double method = strtod(argv[2], NULL), tolerance = strtod(argv[3], NULL);
    size_t repeats = strtoul(argv[4], NULL, 10);
    if (method < 1 || method > 7 || !(tolerance > 0) || repeats == 0) {
        return EXIT_FAILURE;
    }
    Trial warmup = solve(method, tolerance, stiff);
    double best = INFINITY, worst = 0, seconds[5];
    Trial trial = warmup;
    for (size_t sample = 0; sample < 5; ++sample) {
        double start = now(), sum[2] = {0};
        for (size_t run = 0; run < repeats; ++run) {
            trial = solve(method, tolerance, stiff);
            sum[0] += trial.state[0];
            sum[1] += trial.state[1];
        }
        seconds[sample] = now() - start;
        best = fmin(best, seconds[sample]);
        worst = fmax(worst, seconds[sample]);
        trial.state[0] = sum[0] / (double)repeats;
        trial.state[1] = sum[1] / (double)repeats;
    }
    printf("{\"problem\":\"%s\",\"method\":%.0f,\"rtol\":%.17g,\"repeats\":%zu,"
           "\"x\":[%.17g,%.17g],\"steps\":%zu,\"max_error\":%.17g,\"max_order\":%.0f,"
           "\"best_seconds\":%.17g,\"worst_seconds\":%.17g}\n",
           argv[1], method, tolerance, repeats, trial.state[0], trial.state[1],
           trial.steps, trial.error, trial.max_order, best, worst);
    return EXIT_SUCCESS;
}
