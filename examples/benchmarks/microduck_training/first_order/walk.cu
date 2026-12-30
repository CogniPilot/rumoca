// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

#include <cstring>
#include <new>
#ifndef __CUDACC__
#define __noinline__ __attribute__((noinline))
#define __device__
#define __constant__ const
#define __host__
#define __forceinline__ inline
#endif
#include "generated/robot.cuh"
#include "solve.cuh"
#include "assembly.cuh"
#include "adjoint.cuh"
#include "control.cuh"

// The diagnostic schedule pairs a world with exactly one warp. Its
// checked wire format omits warm starts only from the cotangent space.
namespace compiled {
struct Input {
    State x;
    float raw[nu], command[3];
    Request seed;
};
struct Result {
    Output next;
    Response bar;
    float status;
};
constexpr int inWords = sizeof(Input) / sizeof(float), outWords = sizeof(Result) / sizeof(float);
static_assert(sizeof(Input) ==
              (2 * (nq + 3 * n + nu + 2) + n + nu + 3 + observations + 1) * sizeof(float));
static_assert(sizeof(Result) ==
              (2 * (nq + 3 * n + nu + 2) + n + observations + 2 + 3 * nu + 1) * sizeof(float));

#ifdef __CUDACC__
// The network and solver are never live at the same time in one world.
template <bool taped> __device__ __forceinline__ unsigned char* scratch() {
    __shared__ __align__(128) unsigned char bytes[sizeof(Controller<taped>)];
    return bytes;
}
#endif
template <bool taped = false>
__device__ __noinline__ void evaluate(int mode, const Input& data, Result& result,
                                      Tape* tape = nullptr) {
    using Control = Controller<taped>;
    if (owner())
        result = {};
#ifdef __CUDACC__
    // One warp per block keeps the dense working set out of each thread's
    // local stack. Each evaluation begins a fresh object lifetime.
    auto* storage = scratch<taped>();
    static_assert(alignof(Control) <= 128);
    if (owner())
        ::new (storage) Control;
    join();
    auto& op = *reinterpret_cast<Control*>(storage);
#else
    Control op;
#endif
    if (mode == 0) {
        if (!owner())
            return;
        for (int i = 0; i < nq; ++i)
            result.next.next.q[i] = reset[i];
        for (int i = 0; i < 2; ++i)
            result.next.next.battery[i] = reset[nq + i];
    } else if (mode == 1) {
        if (!owner())
            return;
        op.OBSERVE(result.next.obs, data.x.q, data.x.v, data.command, data.x.previous);
    } else if (mode == 2 || mode == 3) {
        op.run(data.x, data.raw, data.command, result.next, mode == 3 ? &data.seed : nullptr,
               mode == 3 ? &result.bar : nullptr, tape);
    } else if (owner())
        op.status = 300;
    if (owner())
        result.status = float(op.status);
}
} // namespace compiled

using namespace compiled;
#ifdef __CUDACC__
extern "C" __global__ void walk_warp(int mode, const Input* data, Result* output, int rows,
                                     int inputWords, int outputWords) {
    const unsigned i = blockIdx.x;
    if (i >= rows)
        return;
    if (blockDim.x != workers || inputWords != inWords || outputWords != outWords) {
        if (owner() && outputWords > 0)
            reinterpret_cast<float*>(output)[outputWords * i + outputWords - 1] = 301;
        return;
    }
    evaluate(mode, data[i], output[i]);
}
#else
extern "C" int walk(int mode, const float* data, float* output, int rows, int inputWords,
                    int outputWords) {
    if (inputWords != inWords || outputWords != outWords)
        return 301;
    for (int i = 0; i < rows; ++i) {
        Input row;
        std::memcpy(&row, data, sizeof(row));
        Result result;
        evaluate(mode, row, result);
        std::memcpy(output, &result, sizeof(result));
        data += inWords;
        output += outWords;
    }
    return 0;
}
#endif
#include "train.cuh"
