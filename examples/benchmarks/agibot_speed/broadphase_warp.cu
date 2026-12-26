// SPDX-License-Identifier: Apache-2.0
// Grid traversal and candidate publication adapted from MuJoCo Warp 4.1.0, collision_driver.py.
// Copyright 2025 The Newton Developers.
// Array indexing and quaternion loads follow NVIDIA Warp 1.20.1, native/array.h.
// SPDX-FileCopyrightText: Copyright (c) 2024 NVIDIA CORPORATION & AFFILIATES.

namespace {

#define RMC_BROAD_TEST(owner, ...) \
    bool accepted; \
    const void* inputs[] = {__VA_ARGS__}; \
    void* outputs[] = {&accepted}; \
    if (owner(inputs, outputs, nullptr RMC_TYPED_SAME) != 0) { \
        asm volatile ("trap;"); \
    } \
    return accepted

#ifndef SONIC_PINNED_BROADPHASE_ABI
constexpr unsigned int geometries = 66;
constexpr unsigned int pairs = 1799;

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
#endif

}  // namespace

#ifndef SONIC_PINNED_BROADPHASE_ABI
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

#else
namespace {

using sonic_warp::Launch;
using sonic_warp::Tensor;

struct Vec3 {
    float values[3];
};

struct Quat {
    float values[4];
};

struct IntPair {
    int x, y;
};

template <typename T>
__device__ T* address(const Tensor<T>& source, size_t byte_offset) {
    return reinterpret_cast<T*>(reinterpret_cast<char*>(source.data) + byte_offset);
}

// Warp allows negative coordinates and multiplies by byte strides after normalizing them.
template <typename T>
__device__ size_t offset(const Tensor<T>& source, int index, int dimension) {
    if (index < 0) {
        index += source.shape[dimension];
    }
    return index * static_cast<size_t>(source.strides[dimension]);
}

template <typename T>
__device__ T* at(const Tensor<T>& source, int index) {
    return address(source, offset(source, index, 0));
}

template <typename T>
__device__ T* at(const Tensor<T>& source, int row, int column) {
    return address(source, offset(source, row, 0) + offset(source, column, 1));
}

__device__ const float* box_at(const Tensor<Vec3>& source, int geometry, int component) {
    return address(source, offset(source, geometry, 1) + offset(source, component, 2))->values;
}

// Warp 1.20.1 widens a quaternion load only when the address and both strides are aligned.
__device__ Quat orientation_at(const Tensor<Quat>& source, int world, int geometry) {
    const Quat* location = at(source, world, geometry);
    const auto bits = static_cast<unsigned int>(reinterpret_cast<size_t>(location))
        | static_cast<unsigned int>(source.strides[0]) | static_cast<unsigned int>(source.strides[1]);
    if (bits % sizeof(Quat) == 0) {
        const uint4 word = *reinterpret_cast<const uint4*>(location);
        return { {__uint_as_float(word.x), __uint_as_float(word.y),
                  __uint_as_float(word.z), __uint_as_float(word.w)} };
    }
    return *location;
}

__device__ float effective_margin(const float* margin, const float* gap) {
    float combined;
    const void* inputs[] = {margin, gap};
    void* outputs[] = {&combined};
    if (RMC_BROAD_MARGIN(inputs, outputs, nullptr RMC_TYPED_SAME) != 0) {
        asm volatile ("trap;");
    }
    return combined;
}

__device__ bool plane_with_margins(
    const float* radius, float margin1, float margin2,
    const float* plane, const float* other, const float* orientation
) {
    RMC_BROAD_TEST(RMC_BROAD_PLANE, radius, &margin1, &margin2, plane, other, orientation);
}

__device__ bool sphere_with_margins(
    const float* radius1, const float* radius2, float margin1, float margin2,
    const float* position1, const float* position2
) {
    RMC_BROAD_TEST(RMC_BROAD_SPHERE, radius1, radius2, &margin1, &margin2, position1, position2);
}

__device__ bool filter_with_margins(
    const Tensor<Vec3>& boxes, const Tensor<float>& radii, const Tensor<Vec3>& positions,
    const Tensor<Quat>& orientations, IntPair geometry, int world, float margin1, float margin2
) {
    const float* radius1 = at(radii, 0, geometry.x);
    const float* radius2 = at(radii, 0, geometry.y);
    const float* position1 = at(positions, world, geometry.x)->values;
    const float* position2 = at(positions, world, geometry.y)->values;
    if (*radius1 == 0.0f) {
        const Quat orientation = orientation_at(orientations, world, geometry.x);
        return plane_with_margins(radius2, margin1, margin2, position1, position2, orientation.values);
    }
    if (*radius2 == 0.0f) {
        const Quat orientation = orientation_at(orientations, world, geometry.y);
        return plane_with_margins(radius1, margin1, margin2, position2, position1, orientation.values);
    }
    if (!sphere_with_margins(radius1, radius2, margin1, margin2, position1, position2)) {
        return false;
    }
    const Quat orientation1 = orientation_at(orientations, world, geometry.x);
    const Quat orientation2 = orientation_at(orientations, world, geometry.y);
    RMC_BROAD_TEST(RMC_BROAD_BOX,
                   box_at(boxes, geometry.x, 0), box_at(boxes, geometry.x, 1), position1, orientation1.values,
                   box_at(boxes, geometry.y, 0), box_at(boxes, geometry.y, 1), position2, orientation2.values,
                   &margin1, &margin2);
}

}  // namespace

// Keep the captured Warp parameter layout even for buffers that this awake
// SONIC 089 graph does not read.
extern "C" __global__ void SonicResidentBroadphase(
    Launch dim, Tensor<int> types, Tensor<int>, Tensor<int>, Tensor<Vec3> boxes,
    Tensor<float> radii, Tensor<float> margins, Tensor<float> gaps,
    Tensor<float> pair_margins, Tensor<float> pair_gaps,
    Tensor<IntPair> source_pairs, Tensor<IntPair> pair_ids, Tensor<Vec3> positions, Tensor<Quat> orientations,
    Tensor<int>, int capacity, Tensor<int>, Tensor<int>,
    Tensor<int> count, Tensor<IntPair> collision_pairs, Tensor<IntPair> collision_pair_ids, Tensor<int> collision_worlds
) {
    for (size_t lane = static_cast<size_t>(blockDim.x) * blockIdx.x + threadIdx.x;
         lane < dim.size; lane += static_cast<size_t>(blockDim.x) * gridDim.x) {
        const size_t linear = dim.lanes_per_coordinate > 1 ? lane / dim.lanes_per_coordinate : lane;
        const int pair = linear % dim.shape[1];
        const int world = linear / dim.shape[1];
        const IntPair geometry = *at(source_pairs, pair);
        const int type1 = *at(types, geometry.x);
        const int type2 = *at(types, geometry.y);
        const IntPair ids = *at(pair_ids, pair);
        float margin1, margin2;
        if (ids.x >= 0) {
            margin1 = effective_margin(at(pair_margins, 0, ids.x), at(pair_gaps, 0, ids.x));
            margin2 = 0.0f;
        } else {
            margin1 = effective_margin(at(margins, 0, geometry.x), at(gaps, 0, geometry.x));
            margin2 = effective_margin(at(margins, 0, geometry.y), at(gaps, 0, geometry.y));
        }
        if (filter_with_margins(boxes, radii, positions, orientations, geometry, world, margin1, margin2)
            || ids.y >= 0) {
            const int slot = atomicAdd(count.data, 1);
            if (slot < capacity) {
                *at(collision_pairs, slot) = type1 > type2 ? IntPair{geometry.y, geometry.x} : geometry;
                *at(collision_pair_ids, slot) = ids;
                *at(collision_worlds, slot) = world;
            }
        }
    }
}
#endif
