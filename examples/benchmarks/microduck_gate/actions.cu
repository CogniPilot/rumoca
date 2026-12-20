#include "layout.h"

extern "C" __global__ void set_actions(double* p, int worlds, const float* commands, int tick) {
    const int world = blockIdx.x * blockDim.x + threadIdx.x;
    if (world >= worlds) return;
    for (int joint = 0; joint < 15; ++joint)
        p[world * p_stride + action_slot + joint] = commands[tick * 15 + joint];
}
