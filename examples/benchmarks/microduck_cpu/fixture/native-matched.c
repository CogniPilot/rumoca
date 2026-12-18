#define _POSIX_C_SOURCE 200809L
#include <mujoco/mujoco.h>
#include <assert.h>
#include <stdio.h>
#include <string.h>
#include <time.h>

enum { worlds = 64, steps = 24, nq = 21, nv = 20, controlled = 14 };
static struct {
    double q[worlds][nq], v[worlds][nv], action[worlds][steps][controlled];
    double expected[worlds][nq + nv];
} fixture;

static void reset(const mjModel *m, mjData *d, int lane) {
    mj_resetData(m, d);
    memcpy(d->qpos, fixture.q[lane], sizeof fixture.q[lane]);
    memcpy(d->qvel, fixture.v[lane], sizeof fixture.v[lane]);
}

static void step(const mjModel *m, mjData *d, int lane, int tick) {
    memcpy(d->qfrc_applied + 6, fixture.action[lane][tick], sizeof fixture.action[lane][tick]);
    mj_step(m, d);
}

static double seconds(void) {
    struct timespec t;
    assert(clock_gettime(CLOCK_MONOTONIC_RAW, &t) == 0);
    return (double)t.tv_sec + (double)t.tv_nsec * 1e-9;
}

int main(void) {
    char error[512];
    mjModel *m = mj_loadXML("walking-collisions.xml", NULL, error, sizeof error);
    if (!m) {
        fprintf(stderr, "%s\n", error);
        return 1;
    }
    assert(m->nq == nq && m->nv == nv && m->npair == 8);
    FILE *file = fopen("native-fixture.bin", "rb");
    assert(file && fread(&fixture, sizeof fixture, 1, file) == 1 && fgetc(file) == EOF);
    fclose(file);
    mjData *d = mj_makeData(m);
    int histogram[9] = {0};
    for (int lane = 0; lane < worlds; ++lane) {
        reset(m, d, lane);
        for (int tick = 0; tick < steps; ++tick) {
            step(m, d, lane, tick);
            assert(d->ncon <= 8);
            ++histogram[d->ncon];
        }
        assert(memcmp(d->qpos, fixture.expected[lane], nq * sizeof(double)) == 0);
        assert(memcmp(d->qvel, fixture.expected[lane] + nq, nv * sizeof(double)) == 0);
    }
    const int expected_histogram[] = {78,396,546,151,361,4,0,0,0};
    assert(memcmp(histogram, expected_histogram, sizeof histogram) == 0);
    const int repetitions = 60;
    double elapsed = 0;
    for (int repetition = -2; repetition < repetitions; ++repetition) {
        for (int lane = 0; lane < worlds; ++lane) {
            reset(m, d, lane);
            const double begin = seconds();
            for (int tick = 0; tick < steps; ++tick) step(m, d, lane, tick);
            if (repetition >= 0) elapsed += seconds() - begin;
        }
    }
    printf("%.9f\n", elapsed * 1e6 / (repetitions * worlds * steps));
    mj_deleteData(d);
    mj_deleteModel(m);
}
