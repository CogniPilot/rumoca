// SPDX-License-Identifier: Apache-2.0
// Tile launch adapted from MuJoCo Warp 4.1.0, smooth.py.
// Copyright 2025 The Newton Developers.

extern "C" {
__device__ void potrf_61_61_1_86_32_1_1_5_x_x_0(float*, int*);
__device__ void potrs_61_61_1_86_32_1_1_5_x_x_0(float*, float*);
}

namespace {
constexpr int width = 61;
constexpr int entries = width * width;
constexpr int packed_entries = 654;
constexpr int lanes = 32;
constexpr unsigned full_warp = 0xffffffffu;

struct alignas(16) MassTile {
    alignas(16) int index[entries];
    alignas(16) float dense[entries];
    alignas(16) float solution[width];
    int info;
};
static_assert(sizeof(MassTile) <= 30304, "Tile exceeds the pinned deployment's dynamic shared memory");
}

extern "C" __global__ __launch_bounds__(32)
void Agibot089InertiaSolve(
    const int* index, const float* mass, const float* rhs, float* output, int* status, unsigned worlds)
{
    const unsigned world = blockIdx.x;
    const unsigned lane = threadIdx.x;
    if (blockDim.x != lanes || world >= worlds)
        return;

    extern __shared__ __align__(16) unsigned char shared[];
    MassTile& tile = *reinterpret_cast<MassTile*>(shared);
    mass += (size_t)world * packed_entries;
    rhs += (size_t)world * width;
    output += (size_t)world * width;
    alignas(8) unsigned char work[8];

    for (int cell = lane; cell < entries; cell += lanes)
        tile.index[cell] = index[cell];
    __syncwarp();
    bool accepted = true;
    for (int cell = lane; cell < entries; cell += lanes) {
        const int64_t slot = tile.index[cell];
        const void* inputs[] = {mass, &slot};
        void* outputs[] = {tile.dense + cell};
        const int failure = RMC_INERTIA_LOAD(inputs, outputs, nullptr, work);
        accepted = accepted && failure == 0;
    }
    if (!__all_sync(full_warp, accepted)) {
        if (lane == 0)
            status[world] = -1;
        return;
    }
    if (lane == 0)
        tile.info = 0;
    __syncwarp();

    potrf_61_61_1_86_32_1_1_5_x_x_0(tile.dense, &tile.info);
    __syncwarp();
    // Warp passes the MathDx factor to POTRS even on a failed pivot.
    // Its nonfinite result must replace the previous step's acceleration.
    for (int cell = lane; cell < entries; cell += lanes) {
        if (cell / width > cell % width)
            tile.dense[cell] = 0.0f;
    }
    for (int row = lane; row < width; row += lanes)
        tile.solution[row] = rhs[row];
    __syncwarp();

    potrs_61_61_1_86_32_1_1_5_x_x_0(tile.dense, tile.solution);
    __syncwarp();
    for (int row = lane; row < width; row += lanes)
        output[row] = tile.solution[row];
    if (lane == 0)
        status[world] = 0;
}
