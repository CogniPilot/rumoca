#include <mujoco/mujoco.h>
#include <stdio.h>
#include <stdlib.h>

int main(int argc, char** argv) {
    if (argc != 3) return 2;
    char error[1024] = {0};
    mjModel* model = mj_loadXML(argv[1], NULL, error, sizeof(error));
    if (!model) {
        fprintf(stderr, "%s\n", error);
        return 1;
    }
    mjData* data = mj_makeData(model);
    if (!data || model->nq != 14 || model->nv != 12) return 1;
    fprintf(stderr, "MuJoCo %s, %zu-bit scalar\n", mj_versionString(), 8*sizeof(mjtNum));
    puts("time,xA[1],xA[2],xA[3],xB[1],xB[2],xB[3],vA[1],vA[2],vA[3],vB[1],vB[2],vB[3]");
    const int steps = atoi(argv[2]);
    for (int step = 0; step <= steps; ++step) {
        printf("%.17g", (double)data->time);
        for (int body = 0; body < 2; ++body)
            for (int axis = 0; axis < 3; ++axis) printf(",%.17g", (double)data->qpos[7*body+axis]);
        for (int body = 0; body < 2; ++body)
            for (int axis = 0; axis < 3; ++axis) printf(",%.17g", (double)data->qvel[6*body+axis]);
        putchar('\n');
        if (step < steps) mj_step(model, data);
    }
    mj_deleteData(data);
    mj_deleteModel(model);
    return 0;
}
