#define main standalone_replay
#include "replay-fmi.c"
#undef main
#include <mujoco/mujoco.h>

struct Measurement {
    double wall, cpu;
};

static double thread_seconds(void) {
    struct timespec now;
    assert(clock_gettime(CLOCK_THREAD_CPUTIME_ID, &now) == 0);
    return (double)now.tv_sec + (double)now.tv_nsec * 1e-9;
}

static struct Measurement measure_mujoco(const mjModel *model, mjData *data, int rounds) {
    struct Measurement measurement = {0};
    for (int i = 0; i < rounds; ++i) {
        for (int world = 0; world < worlds; ++world) {
            mj_resetData(model, data);
            memcpy(data->qpos, fixture.q[world], sizeof fixture.q[world]);
            memcpy(data->qvel, fixture.v[world], sizeof fixture.v[world]);
            const double wall = seconds(), cpu = thread_seconds();
            for (int tick = 0; tick < ticks; ++tick) {
                memcpy(data->qfrc_applied + 6, fixture.effort[world][tick],
                       sizeof fixture.effort[world][tick]);
                mj_step(model, data);
            }
            measurement.cpu += thread_seconds() - cpu;
            measurement.wall += seconds() - wall;
        }
    }
    return measurement;
}

static struct Measurement measure_rumoca(fmi3Instance instance, int rounds) {
    struct Measurement measurement = {0};
    for (int i = 0; i < rounds; ++i) {
        for (int world = 0; world < worlds; ++world) {
            double q[nq], v[nv], warm[nv] = {0};
            memcpy(q, fixture.q[world], sizeof q);
            memcpy(v, fixture.v[world], sizeof v);
            const double wall = seconds(), cpu = thread_seconds();
            for (int tick = 0; tick < ticks; ++tick) {
                double values[nq + 2 * nv + 2];
                set_inputs(instance, q, v, fixture.effort[world][tick], warm);
                read_outputs(instance, values, false);
                memcpy(q, values, sizeof q);
                memcpy(v, values + nq, sizeof v);
                memcpy(warm, values + nq + nv, sizeof warm);
            }
            measurement.cpu += thread_seconds() - cpu;
            measurement.wall += seconds() - wall;
        }
    }
    return measurement;
}

int main(int argc, char **argv) {
    assert(argc == 4);
    const int trials = atoi(argv[2]), rounds = atoi(argv[3]);
    assert(trials > 0 && rounds > 0);
    read_data();

    char error[512];
    mjModel *native = mj_loadXML(argv[1], NULL, error, sizeof error);
    if (!native) {
        fprintf(stderr, "%s\n", error);
        return 1;
    }
    assert(native->nq == nq && native->nv == nv && native->npair == 8);
    mjData *data = mj_makeData(native);
    assert(data);
    fmi3Instance compiled = fmi3InstantiateCoSimulation("paired walking replay", model_token,
        NULL, false, false, false, false, NULL, 0, NULL, NULL, NULL);
    assert(compiled);
    const double warm[nv] = {0};
    check(fmi3EnterInitializationMode(compiled, false, 0, 0, false, 0), "enter initialization");
    set_inputs(compiled, fixture.q[0], fixture.v[0], fixture.effort[0][0], warm);
    check(fmi3ExitInitializationMode(compiled), "exit initialization");

    measure_mujoco(native, data, 2);
    measure_rumoca(compiled, 2);
    const double scale = 1e6 / (rounds * worlds * ticks);
    puts("trial\tnative_wall_us\trumoca_wall_us\tnative_cpu_us\trumoca_cpu_us");
    for (int i = 0; i < trials; ++i) {
        struct Measurement n, r;
        if (i % 2 == 0) {
            n = measure_mujoco(native, data, rounds);
            r = measure_rumoca(compiled, rounds);
        } else {
            r = measure_rumoca(compiled, rounds);
            n = measure_mujoco(native, data, rounds);
        }
        printf("%d\t%.9f\t%.9f\t%.9f\t%.9f\n",
            i + 1, n.wall * scale, r.wall * scale, n.cpu * scale, r.cpu * scale);
        fflush(stdout);
    }
    fmi3FreeInstance(compiled);
    mj_deleteData(data);
    mj_deleteModel(native);
}
