// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation
// Launch indexing follows MuJoCo Warp 4.1.0, smooth.py.
// Copyright 2025 The Newton Developers.

extern "C" __global__ __launch_bounds__(256)
void RumocaResidentInertialFrame(
    const float* local_center, unsigned center_worlds,
    const float* local_orientation, unsigned orientation_worlds,
    const float* position, const float* orientation, float* center, float* principal_orientation,
    unsigned bodies, unsigned worlds)
{
    const unsigned lane = blockIdx.x * blockDim.x + threadIdx.x;
    if (lane >= worlds * bodies)
        return;

    const unsigned world = lane / bodies;
    const unsigned body = lane % bodies;
    const unsigned center_index = (world % center_worlds) * bodies + body;
    const unsigned orientation_index = (world % orientation_worlds) * bodies + body;
    const float* rotation = orientation + lane * 4;
    const void* center_inputs[] = {position + lane * 3, rotation, local_center + center_index * 3};
    void* center_output[] = {center + lane * 3};
    const void* orientation_inputs[] = {rotation, local_orientation + orientation_index * 4};
    void* orientation_output[] = {principal_orientation + lane * 4};
    if (RMC_FRAME_CENTER(center_inputs, center_output, nullptr RMC_TYPED_SAME) ||
        RMC_FRAME_ORIENTATION(orientation_inputs, orientation_output, nullptr RMC_TYPED_SAME))
        asm volatile("trap;");
}
