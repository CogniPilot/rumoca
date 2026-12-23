// SPDX-License-Identifier: Apache-2.0
// Grid traversal and candidate publication adapted from MuJoCo Warp 4.1.0, collision_driver.py.
// Copyright 2025 The Newton Developers.

namespace {

constexpr unsigned int geometries = 66;
constexpr unsigned int pairs = 1799;

#define RMC_BROAD_TEST(owner, ...) \
    bool accepted; \
    const void* inputs[] = {__VA_ARGS__}; \
    void* outputs[] = {&accepted}; \
    if (owner(inputs, outputs, nullptr RMC_TYPED_SAME) != 0) { \
        asm volatile ("trap;"); \
    } \
    return accepted

struct Bounds {
    const float* box;
    const float* radius;
    const float* margin;
    const float* gap;
    const float* position;
    const float* orientation;
};

__device__ Bounds geometry_bounds(
    const float* boxes, const float* radii, const float* margins, const float* gaps,
    const float* positions, const float* orientations, unsigned int world, int geometry
) {
    const unsigned int element = world * geometries + geometry;
    return {boxes + geometry * 6, radii + geometry, margins + geometry, gaps + geometry,
            positions + element * 3, orientations + element * 4};
}

__device__ bool plane_filter(const Bounds& plane, const Bounds& other) {
    RMC_BROAD_TEST(RMC_BROAD_PLANE, other.radius, plane.margin, plane.gap, other.margin, other.gap,
                   plane.position, other.position, plane.orientation);
}

__device__ bool sphere_filter(const Bounds& left, const Bounds& right) {
    RMC_BROAD_TEST(RMC_BROAD_SPHERE, left.radius, right.radius, left.margin, left.gap, right.margin, right.gap,
                   left.position, right.position);
}

__device__ bool box_filter(const Bounds& left, const Bounds& right) {
    RMC_BROAD_TEST(RMC_BROAD_BOX, left.box, left.box + 3, left.position, left.orientation,
                   right.box, right.box + 3, right.position, right.orientation,
                   left.margin, left.gap, right.margin, right.gap);
}

__device__ bool filter(const Bounds& left, const Bounds& right) {
    if (*left.radius == 0.0f) {
        return plane_filter(left, right);
    }
    if (*right.radius == 0.0f) {
        return plane_filter(right, left);
    }
    return sphere_filter(left, right) && box_filter(left, right);
}

}  // namespace

extern "C" __global__ __launch_bounds__(128) void Agibot089Broadphase(
    const int* type, const float* boxes, const float* radii, const float* margins, const float* gaps,
    const int2* source_pairs, const int2* source_pair_ids, const float* positions, const float* orientations,
    int* count, int2* collision_pairs, int2* collision_pair_ids, int* collision_worlds,
    int capacity, unsigned int worlds
) {
    const unsigned int lane = blockIdx.x * blockDim.x + threadIdx.x;
    const unsigned int stride = blockDim.x * gridDim.x;
    for (unsigned int element = lane; element < worlds * pairs; element += stride) {
        const unsigned int world = element / pairs;
        const unsigned int pair = element % pairs;
        const int2 geometry = source_pairs[pair];
        const Bounds left = geometry_bounds(boxes, radii, margins, gaps, positions, orientations, world, geometry.x);
        const Bounds right = geometry_bounds(boxes, radii, margins, gaps, positions, orientations, world, geometry.y);
        if (!filter(left, right)) {
            continue;
        }
        const int slot = atomicAdd(count, 1);
        if (slot >= capacity) {
            continue;
        }
        collision_pairs[slot] = type[geometry.x] > type[geometry.y]
            ? make_int2(geometry.y, geometry.x) : geometry;
        collision_pair_ids[slot] = source_pair_ids[pair];
        collision_worlds[slot] = world;
    }
}
