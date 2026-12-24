// SPDX-License-Identifier: Apache-2.0
// Work partition and accumulation order adapted from MuJoCo Warp 4.1.0, smooth.py.
// Copyright 2025 The Newton Developers.

namespace {

constexpr unsigned int bodies = 47;
constexpr unsigned int joints = 44;
constexpr unsigned int dofs = 61;

#define RMC_COM_EVAL(owner, result, size, ...) \
    do { \
        const void* inputs[] = {__VA_ARGS__}; \
        void* outputs[] = {result}; \
        if (owner(inputs, outputs, nullptr RMC_TYPED_SAME)) { \
            for (unsigned int position = 0; position < size; ++position) { \
                (result)[position] = NAN; \
            } \
        } \
    } while (false)

__device__ void weighted_center(
    float* result, const float* moment, const float* mass, const float* fallback
) {
    RMC_COM_EVAL(RMC_COM_CENTER, result, 3, moment, mass, fallback);
}

__device__ void add_moment(float* moment, const float* position, const float* mass) {
    RMC_COM_EVAL(RMC_COM_MOMENT, moment, 3, mass, position, moment);
}

}  // namespace

extern "C" __global__ void Agibot089SubtreeCenters(
    const float* mass, const float* subtree_mass, const int* subtree_size,
    const float* inertial_position, float* centers, size_t position_world_stride,
    size_t position_body_stride, unsigned int worlds
) {
    const unsigned int lane = blockIdx.x * blockDim.x + threadIdx.x;
    const unsigned int body = lane % bodies;
    if (lane >= worlds * bodies || body == 0) {
        return;
    }
    const float* position = inertial_position
        + (lane / bodies) * position_world_stride + body * position_body_stride;
    float moment[3] = {};
    for (int member = 0; member < subtree_size[body]; ++member) {
        add_moment(moment, position + member * position_body_stride, mass + body + member);
    }
    weighted_center(centers + lane * 3, moment, subtree_mass + body, position);
}

extern "C" __global__ void Agibot089WorldCenter(
    const float* mass, const float* subtree_mass, const int* subtree_size,
    const float* inertial_position, const float* subtree_centers, float* centers,
    size_t position_world_stride, unsigned int worlds
) {
    const unsigned int world = blockIdx.x * blockDim.x + threadIdx.x;
    if (world >= worlds) {
        return;
    }
    const float* position = inertial_position + world * position_world_stride;
    const float* world_centers = subtree_centers + world * bodies * 3;
    float moment[3];
    RMC_COM_EVAL(RMC_COM_SEED, moment, 3, position, mass);
    for (unsigned int root = 1; root < bodies; root += subtree_size[root]) {
        add_moment(moment, world_centers + root * 3, subtree_mass + root);
    }
    weighted_center(centers + world * bodies * 3, moment, subtree_mass, position);
}

extern "C" __global__ void Agibot089BodyInertias(
    const int* body_root, const float* mass, const float* principal, const float* inertial_position,
    const float* inertial_orientation, const float* centers, float* inertia,
    size_t position_world_stride, size_t position_body_stride,
    size_t orientation_world_stride, size_t orientation_body_stride, unsigned int worlds
) {
    const unsigned int lane = blockIdx.x * blockDim.x + threadIdx.x;
    if (lane >= worlds * bodies) {
        return;
    }
    const unsigned int body = lane % bodies;
    const unsigned int world = lane / bodies;
    const float* position = inertial_position + world * position_world_stride + body * position_body_stride;
    const float* orientation =
        inertial_orientation + world * orientation_world_stride + body * orientation_body_stride;
    const float* center = centers + (world * bodies + body_root[body]) * 3;
    float* result = inertia + lane * 10;
    RMC_COM_EVAL(RMC_COM_INERTIA, result, 10, position, orientation, mass + body, principal + body * 3, center);
}

extern "C" __global__ void Agibot089MotionAxes(
    const int* body_root, const int* joint_type, const int* first_axis, const int* joint_body,
    const float* orientation, const float* anchor, const float* direction, const float* centers,
    float* axes, unsigned int worlds
) {
    const unsigned int lane = blockIdx.x * blockDim.x + threadIdx.x;
    if (lane >= worlds * joints) {
        return;
    }
    const unsigned int j = lane % joints;
    const unsigned int world = lane / joints;
    const unsigned int world_body = world * bodies;
    const int body = joint_body[j];
    const int kind = joint_type[j];
    const float* center = centers + (world_body + body_root[body]) * 3;
    const float* joint_anchor = anchor + lane * 3;
    const float* joint_direction = direction + lane * 3;
    float* result = axes + (world * dofs + first_axis[j]) * 6;
    if (kind == 0) {
        for (unsigned int i = 0; i < 18; ++i) {
            result[i] = (i == 3 || i == 10 || i == 17) ? 1.0f : 0.0f;
        }
        result += 18;
    }
    if (kind == 0 || kind == 1) {
        const float* quaternion = orientation + (world_body + body) * 4;
        RMC_COM_EVAL(RMC_COM_ROTATE, result, 18, quaternion, center, joint_anchor);
    } else if (kind == 2) {
        for (unsigned int i = 0; i < 3; ++i) {
            result[i] = 0.0f;
            result[3 + i] = joint_direction[i];
        }
    } else if (kind == 3) {
        RMC_COM_EVAL(RMC_COM_HINGE, result, 6, joint_direction, center, joint_anchor);
    }
}
