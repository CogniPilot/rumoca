/* Include the pointer tables and generated work arrays in the stack bound. */
#include "joint.h"

int step(const float *a, float *z) {
    const float *args[joint_SZ_ARG] = {a, a + 3, a + 6};
    float *results[joint_SZ_RES] = {z};
    float work[joint_SZ_W ? joint_SZ_W : 1];
    casadi_int indices[joint_SZ_IW ? joint_SZ_IW : 1];
    return joint(args, results, indices, work, 0);
}
