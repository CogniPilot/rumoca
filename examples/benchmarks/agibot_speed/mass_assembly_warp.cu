// SPDX-License-Identifier: Apache-2.0
// Lane ownership and CSR traversal adapted from MuJoCo Warp 4.1.0, smooth.py.
// Copyright 2025 The Newton Developers.

namespace {

constexpr unsigned int bodies = 47;
constexpr unsigned int dofs = 61;
constexpr unsigned int entries = 654;
constexpr unsigned int inertia_width = 10;
constexpr unsigned int motion_width = 6;

#define RMC_MASS_EVAL(owner, result, ...) \
    const void* inputs[] = {__VA_ARGS__}; \
    void* outputs[] = {result}; \
    const int failed = owner(inputs, outputs, nullptr RMC_TYPED_SAME)

__device__ void append_inertia(float* sum, const float* child) {
    RMC_MASS_EVAL(RMC_MASS_APPEND, sum, sum, child);
    if (failed) {
        for (unsigned int i = 0; i < inertia_width; ++i) {
            sum[i] = NAN;
        }
    }
}

__device__ void spatial_momentum(const float* inertia, const float* axis, float* momentum) {
    RMC_MASS_EVAL(RMC_MASS_MOMENTUM, momentum, inertia, axis);
    if (failed) {
        for (unsigned int i = 0; i < motion_width; ++i) {
            momentum[i] = NAN;
        }
    }
}

__device__ float project_momentum(const float* axis, const float* momentum) {
    float value;
    RMC_MASS_EVAL(RMC_MASS_PROJECT, &value, axis, momentum);
    return failed ? NAN : value;
}

__device__ float diagonal_entry(float projection, const float* armature) {
    float value;
    RMC_MASS_EVAL(RMC_MASS_DIAGONAL, &value, &projection, armature);
    return failed ? NAN : value;
}

}  // namespace

extern "C" __global__ void Agibot089CompositeInertia(
    const int* subtree_size, const float* body_inertia, float* composite, unsigned int worlds
) {
    const unsigned int lane = blockIdx.x * blockDim.x + threadIdx.x;
    const unsigned int body = lane % bodies;
    if (lane >= worlds * bodies) {
        return;
    }
    const float* source = body_inertia + lane * inertia_width;
    float sum[inertia_width];
    for (unsigned int i = 0; i < inertia_width; ++i) {
        sum[i] = source[i];
    }
    if (body != 0) {
        for (int offset = 1; offset < subtree_size[body]; ++offset) {
            append_inertia(sum, source + offset * inertia_width);
        }
    }
    for (unsigned int i = 0; i < inertia_width; ++i) {
        composite[lane * inertia_width + i] = sum[i];
    }
}

extern "C" __global__ void Agibot089SparseMass(
    const int* dof_body, const int* dof_parent, const float* armature,
    const int* row_length, const int* row_start, const float* motion,
    const float* composite, float* mass, unsigned int worlds
) {
    const unsigned int lane = blockIdx.x * blockDim.x + threadIdx.x;
    if (lane >= worlds * dofs) {
        return;
    }
    const unsigned int world = lane / dofs;
    const unsigned int dof = lane % dofs;
    const float* world_motion = motion + world * dofs * motion_width;
    const float* axis = world_motion + dof * motion_width;
    const unsigned int body = world * bodies + dof_body[dof];
    float momentum[motion_width];
    spatial_momentum(composite + body * inertia_width, axis, momentum);

    float* row = mass + world * entries;
    const int first = row_start[dof];
    int entry = first + row_length[dof] - 1;
    row[entry] = diagonal_entry(project_momentum(axis, momentum), armature + dof);
    int parent = dof_parent[dof];
    for (--entry; parent >= 0 && entry >= first; --entry) {
        row[entry] = project_momentum(world_motion + parent * motion_width, momentum);
        parent = dof_parent[parent];
    }
}
