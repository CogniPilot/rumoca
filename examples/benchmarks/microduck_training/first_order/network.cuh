// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

// Shared deterministic schedule for generated policy, value and optimizer
// primitives. Adapted from NablaPO (Apache-2.0), trainer, windows, critic,
// targets and optim/adam in src/nablapo/core:
// https://github.com/sailab-ai/NablaPO/tree/7519cca7154688844a46f1864e962f509298730f/src/nablapo/core
#pragma once
#include <stdint.h>

namespace learner {
using namespace compiled;
constexpr int h = 64, horizon = 8, epochs = 8;
constexpr int middle = (observations + 1) * h, end = middle + (h + 1) * h;
template <int out> constexpr int size = end + (h + 1) * out;
constexpr int weights = size<nu> + size<1>;
constexpr int modelWords = weights + 2 * observations + 1;
constexpr int traceWords = 2 * observations + 3 * nu + 6;
constexpr int reportWords = 7;

template <int out> struct Net {
    float values[size<out>], first[size<out>], second[size<out>], gradient[size<out>];
};

struct Model {
    Net<nu> actor;
    Net<1> critic;
    float mean[observations], variance[observations], count;
    float gain, objective, policyLoss, valueLoss, totalWeight, gradientScale, corrections[2];
    float meanReward, terminations;
    int status;
};

struct World {
    State state;
    Seed load;
    float window[3], following;
    int age;
};

struct Record {
    Tape accepted;
    State before, after;
    float raw[nu], obs[observations], post[observations], policy[nu];
    float target[nu], gradient[nu], norm, shrink, weight;
    float reward, nextValue, rewardSeed, valueSeed, td;
    bool fall, done;
};

struct alignas(128) Work {
    // Inputs of each affine map and output cotangents of those maps.
    float f[observations];
    alignas(128) float u[h], v[h], du[h], dv[h], dy[nu];
};

// Each 128-bit load feeds four consecutive samples to the original
// gradient recurrence. Keep the scalar layout for incompatible shapes.
constexpr int chunk = horizon % 4 == 0 ? 4 : 1;
struct alignas(4 * chunk) Feature {
    float x[chunk];
};
struct Group {
    static constexpr int f = 0, u = f + observations + 1, v = u + h + 1;
    static constexpr int du = v + h + 1, dv = du + h, dy = dv + h;
    static constexpr int width = dy + nu;
};
struct Stripe {
    Feature* data;
    __device__ float& operator[](int i) const { return data[i / chunk].x[i % chunk]; }
};
struct Stripes {
    Stripe loss, sample, weight, swap;
};
constexpr int workBytes = (Group::width + 4) * sizeof(float);
static_assert(workBytes * chunk == (Group::width + 4) * sizeof(Feature));
struct Context {
    Model* model;
    World* pool;
    Record* tape;
    Feature* rows;
    Input* x;
    Result* y;
    float* io;

    // All feature vectors precede the four dense scalar columns used
    // independently of the affine maps' interleaved feature tiles.
    __device__ Feature* group(int k) const { return rows + size_t(k) * Group::width; }
    __device__ Stripes stripes(int count) const {
        const int n = count / chunk;
        auto* base = group(n);
        return {{base}, {base + n}, {base + 2 * n}, {base + 3 * n}};
    }
};

struct Step {
    int op, index, lanes;
};

struct Frame {
    int worlds, update;
    uint32_t seed;
    int replay;
    Step step;
    __device__ int rows() const { return worlds * horizon; }
};

__device__ inline void reject(Model& m, int status) {
#ifdef __CUDACC__
    atomicCAS(&m.status, 0, status);
#else
    if (!m.status)
        m.status = status;
#endif
}

__device__ inline void check(Model& m, int status) {
    if (status)
        reject(m, status);
}

__device__ inline float bfloat(float x) {
#ifdef __CUDACC__
    uint32_t b = __float_as_uint(x);
    return __uint_as_float((b + 0x7fff + ((b >> 16) & 1)) & 0xffff0000);
#else
    uint32_t b;
    std::memcpy(&b, &x, 4);
    b = (b + 0x7fff + ((b >> 16) & 1)) & 0xffff0000;
    std::memcpy(&x, &b, 4);
    return x;
#endif
}

// A counter per draw isolates scheduling and lane order. The conformance
// replay instead uses upstream JAX draws from the fixture.
__device__ inline uint32_t bits(Frame frame, uint32_t lane, uint32_t stream) {
    uint64_t x = (uint64_t(frame.seed) << 32) + lane;
    x += 0x9e3779b97f4a7c15ULL * (uint64_t(frame.update) * 128 + stream + 1);
    x = (x ^ (x >> 30)) * 0xbf58476d1ce4e5b9ULL;
    x = (x ^ (x >> 27)) * 0x94d049bb133111ebULL;
    return uint32_t((x ^ (x >> 31)) >> 32);
}

__device__ inline float uniform(Frame frame, int row, int stream) {
    return (float(bits(frame, row, stream) >> 9) + 0.5f) / 8388608.0f;
}

__device__ inline int pick(Frame frame, int lane, int stream, int count) {
    return int((uint64_t(bits(frame, lane, stream)) * uint32_t(count)) >> 32);
}

// Each independent dense output is evaluated by one lane, with its original
// serial dot product. Keep the active row local to the warp through its VJP.
__device__ inline int laneIndex() { return rank() % workers; }
__device__ inline bool leader() { return laneIndex() == 0; }

template <int in, int out>
__device__ inline void dense(const float* weights, const float* x, float* y) {
    for (int k = laneIndex(); k < out; k += workers) {
        float value = 0;
        for (int j = 0; j < in; ++j)
            value = fmaf(x[j], weights[j * out + k], value);
        y[k] = value + weights[in * out + k];
    }
}
template <int in, int out>
__device__ inline void transpose(const float* weights, const float* d, float* slope) {
    for (int j = laneIndex(); j < in; j += workers) {
        float dx = 0;
        for (int k = 0; k < out; ++k)
            dx = fmaf(weights[j * out + k], d[k], dx);
        slope[j] *= dx;
    }
    join();
}

template <bool fused = false> struct Network : Operations {
    struct Tile {
        Work row;
        float slope[observations], output[nu];
    };
#ifdef __CUDACC__
    __device__ Network() {
        if constexpr (fused) {
            static_assert(sizeof(Tile) <= sizeof(Controller<true>) && alignof(Tile) <= 128);
            if (owner())
                ::new (scratch<true>()) Tile;
            join();
        }
    }
    __device__ Tile& tile() {
        if constexpr (fused) {
            return *reinterpret_cast<Tile*>(scratch<true>());
        } else {
            __shared__ Tile tiles[2];
            return tiles[threadIdx.x / warpWorkers];
        }
    }
#else
    Tile local;
    Tile& tile() { return local; }
#endif
    __device__ void activate(float* z, float* d) {
        for (int j = laneIndex(); j < h; j += workers) {
            float pair[3];
            SILU(pair, z + j);
            z[j] = pair[0];
            d[j] = pair[2];
        }
        join();
    }
    template <int out>
    __device__ void apply(const Model& m, const Net<out>& net, const float* x, bool history, Work& row,
                          float* y) {
        for (int j = laneIndex(); j < observations; j += workers) {
            float obs[] = {history ? bfloat(x[j]) : x[j], m.mean[j], m.variance[j]}, pair[2];
            FEATURE(pair, obs);
            row.f[j] = pair[0];
            tile().slope[j] = pair[1];
        }
        join();
        dense<observations, h>(net.values, row.f, row.u);
        activate(row.u, row.du);
        dense<h, h>(net.values + middle, row.u, row.v);
        activate(row.v, row.dv);
        if (y)
            dense<h, out>(net.values + end, row.v, y);
        join();
    }
    template <int out> __device__ void pull(const Net<out>& net, Work& row, const float* d) {
        transpose<h, out>(net.values + end, d, row.dv);
        transpose<h, h>(net.values + middle, row.dv, row.du);
    }
    template <int out>
    __device__ void observation(const Model& m, const Net<out>& net, const float* obs, const State& x,
                                const float* d, Seed& seed) {
        auto& row = tile().row;
        auto* slope = tile().slope;
        apply(m, net, obs, false, row, nullptr);
        pull(net, row, d);
        transpose<observations, h>(net.values, row.du, slope);
        if (!leader())
            return;
        float bar[nq + n + 3 + nu], command[] = {0.25f, 0, 0};
        OBSERVE_bar(slope, bar, x.q, x.v, command, x.previous);
        add(seed.q, bar, nq);
        add(seed.v, bar + nq, n);
        add(seed.previous, bar + nq + n + 3, nu);
    }
};

} // namespace learner
