// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

// Device adapter for a flat collection of state, action and observation ports.
// Policy, likelihoods, terminal masks, gradients and Adam come from Modelica.
#include "generated/robot.cuh"
namespace {
constexpr int H = 8, D = 51, A = 14, P = 1087, threads = 128;
struct Transition {
    float observation[D], sample[A + 2], reward, terminal, returns[2];
};
struct Batch {
    float *model, *reset, *input, *output, *age, *poses, *gradient, *report;
    Transition *rows;
};
struct Launch {
    int worlds, step, seed, input, output, state, position, timeout;
};
static_assert(sizeof(Batch) == 9 * sizeof(float*));
static_assert(sizeof(Launch) == 8 * sizeof(int));
static_assert(sizeof(Transition) == (D + A + 6) * sizeof(float));
static_assert(RMC_UPDATE_PREDICATES == 1 && RMC_INITIALIZE_PREDICATES == 1);

__device__ void fail(Batch b, int code) {
    atomicCAS(reinterpret_cast<int*>(b.report), 0, __float_as_int(float(code)));
}

// Jump to this transition in the world-major Park–Miller stream used by
// PPO.train. Initialization consumes one draw per weight. The separate reset
// stream never advances the action generator.
__device__ int64_t start(int seed, unsigned long long offset) {
    constexpr unsigned long long p = 2147483647ULL;
    unsigned long long x = seed, m = 16807;
    while (offset) {
        if (offset & 1) x = (x * m) % p;
        m = (m * m) % p;
        offset >>= 1;
    }
    return int64_t(x);
}

__device__ double sum(double value) {
    __shared__ double lanes[threads];
    const unsigned i = threadIdx.x;
    lanes[i] = value;
    __syncthreads();
    for (int width = threads / 2; width; width >>= 1) {
        if (i < width) lanes[i] += lanes[i + width];
        __syncthreads();
    }
    value = lanes[0];
    __syncthreads();
    return value;
}
} // namespace

extern "C" {
__device__ __constant__ int ppo_layout[] = {H, D, A, P, threads, sizeof(Transition), sizeof(Batch), sizeof(Launch)};

__global__ void ppo_init(Batch b, Launch l) {
    const int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i == 0) {
        const int64_t seed = l.seed;
        bool ok = false;
        const void* x[] = {&seed};
        void* y[] = {b.model, &ok};
        if (RMC_INITIALIZE(x, y, nullptr) || !ok) fail(b, 1);
    }
    if (i < 2 * P) b.model[P + i] = 0;
    if (i >= l.worlds) return;
    float* row = b.input + i * l.input;
    for (int j = 0; j < l.state; ++j) row[j] = b.reset[j];
    row[l.state + A] = 0.25f;
    row[l.state + A + 1] = row[l.state + A + 2] = 0;
}

__global__ void ppo_act(Batch b, Launch l) {
    const int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i >= l.worlds) return;
    const int t = l.step % (H + 1);
    const float* out = b.output + i * l.output;
    if (out[l.output - 1] != 0) fail(b, 2);
    auto& row = b.rows[t * l.worlds + i];
    for (int j = 0; j < D; ++j) row.observation[j] = out[l.state + j];
    const auto index = (uint64_t(l.step / (H + 1)) * l.worlds + i) * H + t;
    const int64_t seed = start(l.seed, P + index * 2 * A);
    const void* x[] = {b.model, row.observation, &seed};
    void* y[] = {row.sample};
    if (RMC_ACT(x, y, nullptr)) fail(b, 3);
    for (int j = 0; j < A; ++j)
        b.input[i * l.input + l.state + j] = row.sample[j];
}

__global__ void ppo_accept(Batch b, Launch l) {
    const int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i >= l.worlds) return;
    const int k = l.step * l.worlds + i;
    const float* out = b.output + i * l.output;
    auto& row = b.rows[k];
    row.reward = out[l.state + D];
    if (out[l.output - 1] != 0 || !isfinite(row.reward)) fail(b, 4);
    int age = int(b.age[i]) + 1;
    const bool done = age >= l.timeout || out[l.state + D + 1] != 0;
    row.terminal = float(done);
    b.age[i] = float(done ? 0 : age);
    const float* next = done ? b.reset : out;
    for (int j = 0; j < l.state; ++j) b.input[i * l.input + j] = next[j];
    if (b.poses) {
        float* q = b.poses + k * (l.position + 1);
        for (int j = 0; j < l.position; ++j) q[j] = next[j];
        q[l.position] = __int_as_float(done ? 0 : age);
    }
}

__global__ void ppo_returns(Batch b, Launch l) {
    const int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i >= l.worlds) return;
    float reward[H], value[H + 1], terminal[H], result[2 * H];
    for (int j = 0; j < H; ++j) {
        const auto& r = b.rows[j * l.worlds + i];
        reward[j] = r.reward;
        value[j] = r.sample[A];
        terminal[j] = r.terminal;
    }
    value[H] = b.rows[H * l.worlds + i].sample[A];
    const void* x[] = {reward, value, terminal};
    void* y[] = {result};
    if (RMC_ESTIMATE(x, y, nullptr)) fail(b, 5);
    for (int j = 0; j < H; ++j) {
        auto& r = b.rows[j * l.worlds + i];
        r.returns[0] = result[j];
        r.returns[1] = result[j + H];
    }
}

__global__ void ppo_moments(Batch b, Launch l) {
    const int n = l.worlds * H;
    double total = 0, stops = 0, adv = 0;
    for (int i = threadIdx.x; i < n; i += threads) {
        total += b.rows[i].reward;
        stops += b.rows[i].terminal;
        adv += b.rows[i].returns[0];
    }
    const double mean = sum(adv) / n;
    double variance = 0;
    for (int i = threadIdx.x; i < n; i += threads) {
        const double d = b.rows[i].returns[0] - mean;
        variance += d * d;
    }
    total = sum(total);
    stops = sum(stops);
    variance = sum(variance);
    if (threadIdx.x == 0) {
        b.report[1] = total / n;
        b.report[2] = stops;
        b.report[3] = mean;
        b.report[4] = variance / n;
    }
}

__global__ void ppo_partial(Batch b, Launch l) {
    const int i = blockIdx.x * blockDim.x + threadIdx.x;
    const int n = l.worlds * H;
    if (i >= n) return;
    const auto& r = b.rows[i];
    const void* x[] = {b.model, r.observation, r.sample, r.returns, b.report + 3};
    float direction[P + 1];
    void* y[] = {direction};
    if (RMC_GRADIENT(x, y, nullptr)) fail(b, 6);
    for (int j = 0; j <= P; ++j) b.gradient[j * n + i] = direction[j];
}

__global__ void ppo_reduce(Batch b, Launch l) {
    const int n = l.worlds * H;
    double g = 0;
    for (int i = threadIdx.x; i < n; i += threads) g += b.gradient[blockIdx.x * n + i];
    g = sum(g) / n;
    if (threadIdx.x == 0) {
        if (!isfinite(g)) fail(b, 7);
        if (blockIdx.x == P) b.report[5] = g;
        else b.model[3 * P + blockIdx.x] = g;
    }
}

__global__ void ppo_update(Batch b, Launch l) {
    double norm = 0;
    for (int i = threadIdx.x; i < P; i += threads) {
        const double g = b.model[3 * P + i];
        norm += g * g;
    }
    norm = sum(norm);
    if (threadIdx.x == 0) b.report[6] = norm;
    for (int i = threadIdx.x; i < P; i += threads) {
        const float state[] = {b.model[i], b.model[P + i], b.model[2 * P + i]};
        const float g[] = {b.model[3 * P + i], float(norm)};
        const int64_t step = l.step;
        const void* x[] = {state, g, &step};
        float next[3];
        bool ok = false;
        void* y[] = {next, &ok};
        if (RMC_UPDATE(x, y, nullptr) || !ok) fail(b, 8);
        for (int j = 0; j < 3; ++j) {
            if (!isfinite(next[j])) fail(b, 9);
            b.model[j * P + i] = next[j];
        }
    }
}
}
