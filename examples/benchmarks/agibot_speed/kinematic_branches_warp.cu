// SPDX-License-Identifier: Apache-2.0
// Branch scheduling and buffer indexing adapted from MuJoCo Warp 4.1.0, smooth.py.
// Copyright 2025 The Newton Developers.

namespace {
constexpr int branches = 11;
constexpr int bodies = 47;
constexpr int joints = 44;
constexpr int positions = 68;
constexpr int free_joint = 0;
constexpr int ball_joint = 1;
constexpr int fixed_body = -1;
__device__ __constant__ float empty_vector[3] = {};
__device__ __constant__ float identity[4] = {1.0f, 0.0f, 0.0f, 0.0f};

__device__ void write_vector(float* target, const float* source, int extent) {
    for (int i = 0; i < extent; ++i) {
        target[i] = source[i];
    }
}
}

extern "C" __global__ void Agibot089ResidentKinematics(
    const float* q_reference, const int* parent, const int* joint_count, const int* first_joint,
    const float* local_position, const float* local_orientation, const int* joint_kind, const int* joint_position,
    const float* local_anchor, const float* local_axis, const int* branch_bodies, const int* branch_start,
    const float* qpos, float* xpos, float* xquat, float* xanchor, float* xaxis, unsigned worlds)
{
    const unsigned lane = blockIdx.x * blockDim.x + threadIdx.x;
    if (lane >= worlds * branches) {
        return;
    }
    const int world = lane / branches;
    const int branch = lane % branches;
    const float* world_q = qpos + world * positions;
    float* world_position = xpos + world * bodies * 3;
    float* world_orientation = xquat + world * bodies * 4;
    float* world_anchor = xanchor + world * joints * 3;
    float* world_axis = xaxis + world * joints * 3;
    for (int row = branch_start[branch]; row < branch_start[branch + 1]; ++row) {
        const int body = branch_bodies[row];
        const int ancestor = parent[body];
        const int joint = first_joint[body];
        const bool has_joint = joint_count[body] != 0;
        const int64_t kind = has_joint ? joint_kind[joint] : fixed_body;
        const float* anchor = has_joint ? local_anchor + 3 * joint : empty_vector;
        const float* axis = has_joint ? local_axis + 3 * joint : empty_vector;
        float coordinates[7] = {};
        float reference = 0.0f;
        if (has_joint) {
            const int start = joint_position[joint];
            const int width = kind == free_joint ? 7 : kind == ball_joint ? 4 : 1;
            write_vector(coordinates, world_q + start, width);
            reference = q_reference[start];
        }
        // Every path is parent-first. Warp publishes the shared prefix from each visiting branch.
        const float* parent_position = kind == free_joint ? empty_vector : world_position + 3 * ancestor;
        const float* parent_orientation = kind == free_joint ? identity : world_orientation + 4 * ancestor;
        const void* inputs[] = {parent_position, parent_orientation, local_position + 3 * body,
                               local_orientation + 4 * body, anchor, axis, coordinates, &reference, &kind};
        float frame[13];
        bool predicates[RMC_BRANCH_BODY_PREDICATES + 1];
        void* outputs[RMC_BRANCH_BODY_PREDICATES + 1] = {frame};
        for (int i = 0; i < RMC_BRANCH_BODY_PREDICATES; ++i) {
            outputs[i + 1] = predicates + i;
        }
        if (RMC_BRANCH_BODY(inputs, outputs, nullptr RMC_TYPED_SAME) != 0) {
            asm volatile("trap;");
        }
        for (int i = 0; i < RMC_BRANCH_BODY_PREDICATES; ++i) {
            if (!predicates[i]) {
                asm volatile("trap;");
            }
        }
        write_vector(world_position + 3 * body, frame, 3);
        write_vector(world_orientation + 4 * body, frame + 3, 4);
        if (has_joint) {
            write_vector(world_anchor + 3 * joint, frame + 7, 3);
            write_vector(world_axis + 3 * joint, frame + 10, 3);
        }
    }
}
