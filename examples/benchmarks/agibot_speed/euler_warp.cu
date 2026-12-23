// SPDX-License-Identifier: Apache-2.0
// Layout and overflow handling adapted from MuJoCo Warp 4.1.0, forward.py.
// Copyright 2025 The Newton Developers.

namespace {
constexpr int coordinates = 61;
constexpr int joints = 44;
constexpr int positions = 68;
constexpr int mass_width = 654;
}

extern "C" __global__ __launch_bounds__(256)
void Agibot089EulerDampingDerivative(
    const float* linear, unsigned linear_count, const float* polynomial, unsigned polynomial_count,
    const float* velocity, float* derivative, int* status, unsigned char*, unsigned worlds)
{
    const unsigned lane = blockIdx.x * blockDim.x + threadIdx.x;
    const unsigned world = lane / coordinates;
    if (world >= worlds)
        return;
    const unsigned dof = lane % coordinates;
    const unsigned linear_address = (world % linear_count) * coordinates + dof;
    const unsigned polynomial_address = ((world % polynomial_count) * coordinates + dof) * 2;
    const void* inputs[] = {linear + linear_address, polynomial + polynomial_address, velocity + lane};
    void* outputs[] = {derivative + lane};
    const int failed = RMC_EULER_DAMPING_DERIVATIVE(inputs, outputs, nullptr);
    if (failed)
        atomicExch(status + world, -1);
}

extern "C" __global__ __launch_bounds__(256)
void Agibot089EulerDampingDiagonal(
    const float* step, unsigned timestep_count, const int* row_width, const int* row_start,
    const float* derivative, float* mass, int* status, unsigned char*, unsigned worlds)
{
    const unsigned lane = blockIdx.x * blockDim.x + threadIdx.x;
    const unsigned world = lane / coordinates;
    if (world >= worlds)
        return;
    const unsigned dof = lane % coordinates;
    const unsigned address = world * mass_width + row_start[dof] + row_width[dof] - 1;
    const float values[] = {mass[address], step[world % timestep_count], derivative[lane]};
    const void* inputs[] = {values};
    void* outputs[] = {mass + address};
    const int failed = RMC_EULER_DAMPING_DIAGONAL(inputs, outputs, nullptr);
    if (failed)
        atomicExch(status + world, -1);
}

extern "C" __global__ __launch_bounds__(256)
void Agibot089EulerVelocity(
    const float* step, unsigned timestep_count, const float* velocity, const float* acceleration,
    const float* step_acceleration, float scale, bool warn, float* output, int* overflow, int* status,
    unsigned char*, unsigned worlds)
{
    const unsigned lane = blockIdx.x * blockDim.x + threadIdx.x;
    const unsigned world = lane / coordinates;
    if (world >= worlds)
        return;
    const float check = acceleration[lane];
    if (!isfinite(check) || fabsf(check) > RMC_BADQACC_LIMIT) {
        const int previous = atomicOr(overflow + world, RMC_BADQACC_FLAG);
        if (warn && !(previous & RMC_BADQACC_FLAG)) {
            printf("Nan, Inf or huge value in QACC at world %u DOF %u. The simulation is unstable.\n"
                   "To disable the print warning: m.opt.warn_overflow &= ~mjw.OverflowType.BADQACC (or = 0 for all)\n",
                   world, lane % coordinates);
        }
    }
    const void* inputs[] = {velocity + lane, step_acceleration + lane, step + world % timestep_count, &scale};
    void* outputs[] = {output + lane};
    const int failed = RMC_EULER_VELOCITY(inputs, outputs, nullptr);
    if (failed)
        atomicExch(status + world, -1);
}

extern "C" __global__ __launch_bounds__(256)
void Agibot089EulerPosition(
    const float* step, unsigned timestep_count, const int* joint_type, const int* joint_position,
    const int* joint_velocity, const float* qpos, const float* qvel, float scale, float* output,
    int* status, unsigned char*, unsigned worlds)
{
    const unsigned lane = blockIdx.x * blockDim.x + threadIdx.x;
    const unsigned world = lane / joints;
    if (world >= worlds)
        return;
    const unsigned joint = lane % joints;
    const int64_t type = joint_type[joint];
    const int nq = type == 0 ? 7 : (type == 1 ? 4 : 1);
    const int nv = type == 0 ? 6 : (type == 1 ? 3 : 1);
    const unsigned q = world * positions + joint_position[joint];
    const unsigned v = world * coordinates + joint_velocity[joint];

    float position[7] = {}, velocity[6] = {}, advanced[7];
    for (int i = 0; i < nq; ++i)
        position[i] = qpos[q + i];
    for (int i = 0; i < nv; ++i)
        velocity[i] = qvel[v + i];
    const void* inputs[] = {position, velocity, step + world % timestep_count, &scale, &type};
    void* outputs[] = {advanced};
    const int failed = RMC_EULER_POSITION(inputs, outputs, nullptr);
    if (failed)
        atomicExch(status + world, -1);
    else {
        for (int i = 0; i < nq; ++i)
            output[q + i] = advanced[i];
    }
}

extern "C" __global__ __launch_bounds__(256)
void Agibot089EulerTime(
    const float* step, unsigned timestep_count, const float* time, float* output,
    int* status, unsigned char*, unsigned worlds)
{
    const unsigned world = blockIdx.x * blockDim.x + threadIdx.x;
    if (world >= worlds)
        return;
    const void* inputs[] = {time + world, step + world % timestep_count};
    void* outputs[] = {output + world};
    const int failed = RMC_EULER_TIME(inputs, outputs, nullptr);
    if (failed)
        atomicExch(status + world, -1);
}
