// SPDX-License-Identifier: Apache-2.0
// Scheduling adapted from MuJoCo Warp 4.1.0, block_cholesky.py and solver.py.
// Copyright 2025 The Newton Developers.
// The generated Modelica tile implementations and ABI bindings are included before this file.

extern "C" {
__device__ void potrf_16_16_1_86_32_1_1_5_x_x_0(float*, int*);
__device__ void trsm_16_16_1_86_32_0_1_5_0_1_1(float*, float*);
__device__ void trsm_16_1_1_86_32_0_1_5_0_1_1(float*, float*);
__device__ void trsm_16_1_1_86_32_1_1_5_0_1_0(float*, float*);
}

namespace {
constexpr int width = 16;
constexpr int padded = 64;
constexpr int coordinates = 61;
constexpr int lanes = 32;
constexpr unsigned full_warp = 0xffffffffu;

struct alignas(16) Tiles {
    float diagonal[width * width];
    float panel[width * width];
    float left[width * width];
    float right[width * width];
    float solution[padded];
    int info;
};

__device__ void load_tile(float* tile, const float* input, int row, int column, bool transpose)
{
    for (int cell = threadIdx.x; cell < width * width; cell += lanes) {
        int i = cell / width;
        int j = cell % width;
        tile[cell] = input[(row + (transpose ? j : i)) * padded + column + (transpose ? i : j)];
    }
}

__device__ void store_tile(float* output, const float* tile, int row, int column)
{
    for (int cell = threadIdx.x; cell < width * width; cell += lanes) {
        const int i = cell / width;
        const int j = cell % width;
        output[(row + i) * padded + column + j] = tile[cell];
    }
    __syncwarp();
}

// Four rows and two columns per lane, as in Warp's 16x16 FP32 matmul.
__device__ bool subtract_matrix_product(const float* left, const float* right, float* destination)
{
    const int row = 4 * (threadIdx.x / 8);
    const int column = 2 * (threadIdx.x % 8);
    float base[8], updated[8];
    #pragma unroll
    for (int r = 0; r < 4; ++r) {
        #pragma unroll
        for (int c = 0; c < 2; ++c)
            base[r * 2 + c] = destination[(row + r) * width + column + c];
    }
    const void* inputs[] = {left + row * width, right + column * width, base};
    void* outputs[] = {updated};
    const int failure = RMC_NEWTON_SUBTILE(inputs, outputs, nullptr);
    if (!__all_sync(full_warp, failure == 0))
        return false;
    #pragma unroll
    for (int r = 0; r < 4; ++r) {
        #pragma unroll
        for (int c = 0; c < 2; ++c)
            destination[(row + r) * width + column + c] = updated[r * 2 + c];
    }
    __syncwarp();
    return true;
}

__device__ bool subtract_vector_product(
    Tiles& tiles, int previous, int current)
{
    int failure = 0;
    float updated = 0;
    const int row = threadIdx.x;
    if (row < width) {
        const void* inputs[] = {tiles.left + row * width, tiles.solution + previous, tiles.solution + current + row};
        void* outputs[] = {&updated};
        failure = RMC_NEWTON_VECTOR_POINT(inputs, outputs, nullptr);
    }
    if (!__all_sync(full_warp, failure == 0))
        return false;
    if (row < width)
        tiles.solution[current + row] = updated;
    __syncwarp();
    return true;
}

__device__ bool factor_augmented(
    Tiles& tiles, const float* hessian, const float* gradient, float* factor)
{
    for (int k = 0; k < padded; k += width) {
        const int end = k + width;
        load_tile(tiles.diagonal, hessian, k, k, false);
        __syncwarp();
        if (end == padded && threadIdx.x < width) {
            const int i = threadIdx.x;
            tiles.diagonal[i * width + width - 1] = i == width - 1 ? 1.0e30f : gradient[k + i];
        }
        __syncwarp();
        for (int j = 0; j < k; j += width) {
            load_tile(tiles.left, factor, j, k, true);
            __syncwarp();
            if (!subtract_matrix_product(tiles.left, tiles.left, tiles.diagonal))
                return false;
        }

        if (threadIdx.x == 0)
            tiles.info = 0;
        __syncwarp();
        potrf_16_16_1_86_32_1_1_5_x_x_0(tiles.diagonal, &tiles.info);
        __syncwarp();
        // Warp publishes the MathDx tile even when the augmented pivot fails.
        // Its NaNs flow through the backward solve and reach Euler's BADQACC check.
        for (int cell = threadIdx.x; cell < width * width; cell += lanes) {
            if (cell / width > cell % width)
                tiles.diagonal[cell] = 0.0f;
        }
        if (end == padded && threadIdx.x < width - 1)
            tiles.solution[k + threadIdx.x] = tiles.diagonal[threadIdx.x * width + width - 1];
        store_tile(factor, tiles.diagonal, k, k);

        for (int i = end; i < padded; i += width) {
            load_tile(tiles.panel, hessian, k, i, false);
            __syncwarp();
            if (i + width == padded && threadIdx.x < width)
                tiles.panel[threadIdx.x * width + width - 1] = gradient[k + threadIdx.x];
            __syncwarp();
            for (int j = 0; j < k; j += width) {
                load_tile(tiles.left, factor, j, k, true);
                load_tile(tiles.right, factor, j, i, true);
                __syncwarp();
                if (!subtract_matrix_product(tiles.left, tiles.right, tiles.panel))
                    return false;
            }
            trsm_16_16_1_86_32_0_1_5_0_1_1(tiles.diagonal, tiles.panel);
            __syncwarp();
            if (i + width == padded && threadIdx.x < width)
                tiles.solution[k + threadIdx.x] = tiles.panel[threadIdx.x * width + width - 1];
            store_tile(factor, tiles.panel, k, i);
        }
    }
    return true;
}

__device__ bool forward_solve(Tiles& tiles, const float* factor)
{
    for (int i = 0; i < padded; i += width) {
        for (int j = 0; j < i; j += width) {
            load_tile(tiles.left, factor, j, i, true);
            __syncwarp();
            if (!subtract_vector_product(tiles, j, i))
                return false;
        }
        load_tile(tiles.diagonal, factor, i, i, false);
        __syncwarp();
        trsm_16_1_1_86_32_0_1_5_0_1_1(tiles.diagonal, tiles.solution + i);
        __syncwarp();
    }
    return true;
}

__device__ bool backward_solve(Tiles& tiles, const float* factor)
{
    for (int i = padded - width; i >= 0; i -= width) {
        for (int j = i + width; j < padded; j += width) {
            load_tile(tiles.left, factor, i, j, false);
            __syncwarp();
            if (!subtract_vector_product(tiles, j, i))
                return false;
        }
        load_tile(tiles.diagonal, factor, i, i, false);
        __syncwarp();
        trsm_16_1_1_86_32_1_1_5_0_1_0(tiles.diagonal, tiles.solution + i);
        __syncwarp();
    }
    return true;
}

__device__ bool publish_search(
    const Tiles& tiles, const float* gradient, float* search, float* squared, float* decrement)
{
    const int lane = threadIdx.x;
    const int64_t point = lane + 1;
    float terms[2];
    const void* inputs[] = {gradient, tiles.solution, &point};
    void* outputs[] = {terms};
    const int failure = RMC_NEWTON_SEARCH_POINT(inputs, outputs, nullptr);
    if (!__all_sync(full_warp, failure == 0))
        return false;
    search[lane] = -tiles.solution[lane];
    if (lane + lanes < coordinates)
        search[lane + lanes] = -tiles.solution[lane + lanes];
    for (int offset = lanes / 2; offset > 0; offset /= 2) {
        terms[0] += __shfl_down_sync(full_warp, terms[0], offset);
        terms[1] += __shfl_down_sync(full_warp, terms[1], offset);
    }
    if (lane == 0) {
        *squared = terms[0];
        *decrement = terms[1];
    }
    return true;
}

template<bool Iterative, bool SkipNoFlip>
__device__ void blocked_newton(
    const float* hessian, const float* gradient, const bool* done,
    const int* quadratic_changed, const int* state_changed, float* factor,
    float* search, float* squared, float* decrement, int* status, unsigned worlds)
{
    const unsigned world = blockIdx.x;
    if (blockDim.x != lanes || world >= worlds)
        return;
    if (done[world] || (SkipNoFlip && state_changed[world] == 0))
        return;

    extern __shared__ __align__(16) unsigned char shared[];
    Tiles& tiles = *reinterpret_cast<Tiles*>(shared);
    const size_t matrix_offset = (size_t)world * padded * padded;
    hessian += matrix_offset;
    factor += matrix_offset;
    gradient += (size_t)world * padded;
    search += (size_t)world * coordinates;

    const bool reuse = Iterative && quadratic_changed[world] == 0;
    for (int i = threadIdx.x; i < padded; i += lanes)
        tiles.solution[i] = reuse ? gradient[i] : 0.0f;
    __syncwarp();
    const bool forward_ok = reuse ? forward_solve(tiles, factor)
                                  : factor_augmented(tiles, hessian, gradient, factor);
    const bool ok = forward_ok && backward_solve(tiles, factor)
        && publish_search(tiles, gradient, search, squared + world, decrement + world);
    if (threadIdx.x == 0)
        status[world] = ok ? 0 : -1;
}
}

#define RMC_NEWTON_ENTRY(name, iterative, skip) \
extern "C" __global__ __launch_bounds__(32) void name( \
    const float* hessian, const float* gradient, const bool* done, \
    const int* quadratic_changed, const int* state_changed, float* factor, \
    float* search, float* squared, float* decrement, int* status, \
    unsigned char* /* legacy workspace */, unsigned worlds) \
{ \
    blocked_newton<iterative, skip>(hessian, gradient, done, quadratic_changed, state_changed, \
        factor, search, squared, decrement, status, worlds); \
}

RMC_NEWTON_ENTRY(Agibot089NewtonInitial, false, false)
RMC_NEWTON_ENTRY(Agibot089NewtonIteration, true, true)
