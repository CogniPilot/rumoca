#define _POSIX_C_SOURCE 200809L
#include "model.h"
#include "flight-references.h"

#include <assert.h>
#include <math.h>
#include <mujoco/mujoco.h>
#include <stdio.h>
#include <string.h>
#include <time.h>

enum { ticks = 24, samples = 7, repetitions = 50, nq = 22, nv = 21 };
static const fmi3ValueReference inputs[] = {vr_q, vr_v, vr_effort};
static const fmi3ValueReference outputs[] = {vr_qNext, vr_vNext};

static void load_state(double* state) {
    memcpy(state, start_q, sizeof start_q);
    memcpy(state + nq, start_v, sizeof start_v);
    memcpy(state + nq + nv, applied_effort, sizeof applied_effort);
}

static void rumoca_step(fmi3Instance instance, double* state) {
    assert(fmi3SetFloat64(instance, inputs, 3, state, nq + 2 * nv) == fmi3OK);
    assert(fmi3GetFloat64(instance, outputs, 2, state, nq + nv) == fmi3OK);
}

static void mujoco_reset(const mjModel* model, mjData* data) {
    mj_resetData(model, data);
    memcpy(data->qpos, start_q, sizeof start_q);
    memcpy(data->qvel, start_v, sizeof start_v);
    memcpy(data->qfrc_applied, applied_effort, sizeof applied_effort);
}

static double seconds(void) {
    struct timespec now;
    assert(clock_gettime(CLOCK_MONOTONIC_RAW, &now) == 0);
    return now.tv_sec + 1e-9 * now.tv_nsec;
}

static double measure_rumoca(fmi3Instance instance) {
    double elapsed = 0;
    for (int trial = 0; trial < repetitions; ++trial) {
        double state[nq + 2 * nv];
        load_state(state);
        const double start = seconds();
        for (int step = 0; step < ticks; ++step) rumoca_step(instance, state);
        elapsed += seconds() - start;
    }
    return 1e6 * elapsed / (repetitions * ticks);
}

static double measure_mujoco(const mjModel* model, mjData* data) {
    double elapsed = 0;
    for (int trial = 0; trial < repetitions; ++trial) {
        mujoco_reset(model, data);
        const double start = seconds();
        for (int step = 0; step < ticks; ++step) mj_step(model, data);
        elapsed += seconds() - start;
    }
    return 1e6 * elapsed / (repetitions * ticks);
}

static void check_trajectory(fmi3Instance instance, const mjModel* model, mjData* data) {
    double state[nq + 2 * nv], position_error = 0.0, velocity_error = 0.0;
    load_state(state);
    mujoco_reset(model, data);
    for (int step = 0; step < ticks; ++step) {
        rumoca_step(instance, state);
        mj_step(model, data);
        for (int i = 0; i < nq; ++i) {
            assert(isfinite(state[i]));
            position_error = fmax(position_error, fabs(state[i] - data->qpos[i]));
        }
        for (int i = 0; i < nv; ++i) {
            assert(isfinite(state[nq + i]));
            velocity_error = fmax(velocity_error, fabs(state[nq + i] - data->qvel[i]));
        }
    }
    fprintf(stderr, "maximum 24-step position error %.9g, velocity error %.9g\n", position_error, velocity_error);
    assert(position_error <= 1e-5 && velocity_error <= 1e-5);
}

int main(int argc, char** argv) {
    assert(argc == 2 || argc == 3);
    mjModel* model = mj_loadModel(argv[1], NULL);
    assert(model && model->nq == nq && model->nv == nv);
    model->opt.disableflags |= mjDSBL_CONSTRAINT | mjDSBL_ACTUATION;
    if (argc == 3) {
        assert(strcmp(argv[2], "--dynamics-only") == 0);
        model->opt.disableflags |= mjDSBL_SENSOR;
    }
    mjData* data = mj_makeData(model);
    assert(data);

    fmi3Instance instance = fmi3InstantiateCoSimulation("free step", model_token, NULL,
        false, false, false, false, NULL, 0, NULL, NULL, NULL);
    double state[nq + 2 * nv];
    load_state(state);
    assert(instance);
    assert(fmi3EnterInitializationMode(instance, false, 0, 0, false, 0) == fmi3OK);
    assert(fmi3SetFloat64(instance, inputs, 3, state, nq + 2 * nv) == fmi3OK);
    assert(fmi3ExitInitializationMode(instance) == fmi3OK);
    check_trajectory(instance, model, data);

    puts("rumoca_us,mujoco_us");
    for (int sample = 0; sample < samples; ++sample) {
        double rumoca, mujoco;
        if (sample % 2 == 0) {
            rumoca = measure_rumoca(instance);
            mujoco = measure_mujoco(model, data);
        } else {
            mujoco = measure_mujoco(model, data);
            rumoca = measure_rumoca(instance);
        }
        printf("%.8f,%.8f\n", rumoca, mujoco);
    }
    fmi3FreeInstance(instance);
    mj_deleteData(data);
    mj_deleteModel(model);
}
