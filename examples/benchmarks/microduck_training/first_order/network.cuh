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

struct Work {
    // Inputs of each affine map and output cotangents of those maps.
    float f[observations], u[h], v[h], du[h], dv[h], dy[nu], loss;
    int sample;
};

struct Context {
    Model* model;
    World* pool;
    Record* tape;
    Work* rows;
    Input* x;
    Result* y;
    float* io;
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

template <int in, int out>
__device__ inline void dense(const float* weights, const float* x, float* y) {
    for (int k = 0; k < out; ++k) {
        float value = 0;
        for (int j = 0; j < in; ++j)
            value = fmaf(x[j], weights[j * out + k], value);
        y[k] = value + weights[in * out + k];
    }
}
template <int in, int out>
__device__ inline void transpose(const float* weights, const float* d, float* slope) {
    for (int j = 0; j < in; ++j) {
        float dx = 0;
        for (int k = 0; k < out; ++k)
            dx = fmaf(weights[j * out + k], d[k], dx);
        slope[j] *= dx;
    }
}

struct Network : Operations {
    float slope[observations];
    __device__ void activate(float* z, float* d) {
        for (int j = 0; j < h; ++j) {
            float pair[3];
            SILU(pair, z + j);
            z[j] = pair[0];
            d[j] = pair[2];
        }
    }
    template <int out>
    __device__ void apply(const Model& m, const Net<out>& net, const float* x, bool history, Work& row,
                          float* y) {
        for (int j = 0; j < observations; ++j) {
            float obs[] = {history ? bfloat(x[j]) : x[j], m.mean[j], m.variance[j]}, pair[2];
            FEATURE(pair, obs);
            row.f[j] = pair[0];
            slope[j] = pair[1];
        }
        dense<observations, h>(net.values, row.f, row.u);
        activate(row.u, row.du);
        dense<h, h>(net.values + middle, row.u, row.v);
        activate(row.v, row.dv);
        dense<h, out>(net.values + end, row.v, y);
    }
    template <int out> __device__ void pull(const Net<out>& net, Work& row, const float* d) {
        transpose<h, out>(net.values + end, d, row.dv);
        transpose<h, h>(net.values + middle, row.dv, row.du);
    }
    template <int out>
    __device__ void observation(const Model& m, const Net<out>& net, const float* obs, const State& x,
                                const float* d, Seed& seed) {
        Work row;
        float y[out];
        apply(m, net, obs, false, row, y);
        pull(net, row, d);
        transpose<observations, h>(net.values, row.du, slope);
        float bar[nq + n + 3 + nu], command[] = {0.25f, 0, 0};
        OBSERVE_bar(slope, bar, x.q, x.v, command, x.previous);
        add(seed.q, bar, nq);
        add(seed.v, bar + nq, n);
        add(seed.previous, bar + nq + n + 3, nu);
    }
};

} // namespace learner
