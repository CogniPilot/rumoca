// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

#pragma once
#include "network.cuh"
#include "window.cuh"
#include "regression.cuh"

namespace learner {
enum Phase {
    Init,
    Prepare,
    Forward,
    Pullback,
    Close,
    Load,
    Fold,
    Scale,
    Targets,
    Select,
    Regression,
    Gradient,
    Corrections,
    Adam,
    Stats,
    Finish,
    Trace
};

// The host describes actual launch widths. A cooperative stage assigns
// one warp per sample while the host visits each sample exactly once.
__host__ __device__ inline int width(int phase) {
    return phase == Prepare || phase == Close || phase == Load || phase == Fold || phase == Regression
        ? warpWorkers : 1;
}

__device__ void initialize(Context c, int i) {
    auto& m = *c.model;
    if (i < size<nu>) {
        m.actor.values[i] = c.io[i];
        m.actor.first[i] = m.actor.second[i] = 0;
    }
    if (i < size<1>) {
        m.critic.values[i] = c.io[size<nu> + i];
        m.critic.first[i] = m.critic.second[i] = 0;
    }
    if (i < observations) {
        m.mean[i] = c.io[weights + i];
        m.variance[i] = c.io[weights + observations + i];
    }
    if (!i) {
        m.count = c.io[modelWords - 1];
        m.terminations = 0;
        m.status = 0;
    }
}

__device__ void finish(Context c, Frame f, int i) {
    auto& m = *c.model;
    float* out = c.io + reportWords;
    if (i < size<nu>)
        out[i] = m.actor.values[i];
    if (i < size<1>)
        out[size<nu> + i] = m.critic.values[i];
    if (i < observations) {
        out[weights + i] = m.mean[i];
        out[weights + observations + i] = m.variance[i];
    }
    if (!i) {
        m.count += f.rows();
        out[modelWords - 1] = m.count;
        c.io[0] = float(m.status);
        c.io[1] = m.meanReward;
        c.io[2] = m.terminations;
        c.io[3] = m.objective;
        c.io[4] = m.policyLoss;
        c.io[5] = m.valueLoss;
        c.io[6] = float(f.update + 1);
    }
}

__device__ void trace(Context c, Frame f, int i) {
    float* ages = c.io + reportWords + modelWords;
    if (i < f.worlds)
        ages[i] = float(c.pool[i].age);
    auto& r = c.tape[i];
    float* out = ages + f.worlds + i * traceWords;
    for (float a : r.obs)
        *out++ = a;
    for (float a : r.post)
        *out++ = a;
    for (float a : r.policy)
        *out++ = a;
    *out++ = r.reward;
    *out++ = r.nextValue;
    *out++ = float(r.fall);
    *out++ = float(r.done);
    for (float a : r.gradient)
        *out++ = a;
    for (float a : r.target)
        *out++ = a;
    *out++ = r.weight;
    *out = r.td;
}

__device__ void dispatch(Context c, Frame f, int i) {
    auto& m = *c.model;
    const bool critic = f.step.index == epochs;
    switch (f.step.op) {
    case Init:
        initialize(c, i);
        break;
    case Prepare:
        prepare(c, f, i);
        break;
    case Close:
        closeStep(c, f, i);
        break;
    case Load:
        loadStep(c, f, i);
        break;
    case Fold:
        pullStep(c, f, i);
        break;
    case Scale:
        if (i < workers)
            scales(c, f);
        break;
    case Targets:
        targets(c, f, i);
        break;
    case Select:
        if (i < workers)
            selectBatch(c, f);
        break;
    case Regression:
        if (critic)
            fit(c, f, m.critic, i);
        else
            fit(c, f, m.actor, i);
        break;
    case Gradient:
        if (critic)
            gradients(c, m.critic, f.rows(), i);
        else
            gradients(c, m.actor, f.rows(), i);
        break;
    case Corrections:
        corrections(c, f);
        break;
    case Adam:
        if (critic)
            advance(m, m.critic, i);
        else
            advance(m, m.actor, i);
        break;
    case Stats:
        statistics(c, f, i);
        break;
    case Finish:
        finish(c, f, i);
        break;
    case Trace:
        trace(c, f, i);
        break;
    default:
        reject(m, 310);
    }
}

constexpr int fields = 18, capacitySteps = 6 * horizon + 5 * (epochs + 1) + 6;
#define TRAIN_LAYOUT                                                                                   \
    {3,                                                                                                \
     sizeof(Context),                                                                                  \
     sizeof(Frame),                                                                                    \
     sizeof(Model),                                                                                    \
     sizeof(World),                                                                                    \
     sizeof(Record),                                                                                   \
     workBytes,                                                                                        \
     sizeof(Input),                                                                                    \
     sizeof(Result),                                                                                   \
     modelWords,                                                                                       \
     reportWords,                                                                                      \
     traceWords,                                                                                       \
     horizon,                                                                                          \
     epochs,                                                                                           \
     size<nu>,                                                                                         \
     size<1>,                                                                                          \
     capacitySteps,                                                                                    \
     warpWorkers}
#ifdef __CUDACC__
extern "C" {
__device__ __constant__ int training_layout[fields] = TRAIN_LAYOUT;
__global__ void train_step(Context c, Frame f) {
    const unsigned i = blockIdx.x;
    if (i >= f.worlds)
        return;
    if (blockDim.x != workers || f.step.index < 0 || f.step.index >= horizon) {
        if (owner())
            reject(*c.model, 311);
        return;
    }
    evaluate<true>(f.step.op, c.x[i], c.y[i], &c.tape[f.step.index * f.worlds + i].accepted);
}
// No cross-world reads occur before Scale. Each warp consumes its own
// accepted trajectory, including every reset, then emits the full adjoint.
__global__ void train_window(Context c, Frame f) {
    const int i = blockIdx.x;
    if (i >= f.worlds)
        return;
    if (blockDim.x != workers || f.step.index != 0 || f.step.lanes != f.worlds) {
        if (owner())
            reject(*c.model, 311);
        return;
    }
    for (int t = 0; t < horizon; ++t) {
        f.step.index = t;
        prepare<true>(c, f, i);
        join();
        evaluate<true>(Forward, c.x[i], c.y[i], &c.tape[t * f.worlds + i].accepted);
        join();
        closeStep<true>(c, f, i);
        join();
    }
    for (int t = horizon - 1; t >= 0; --t) {
        f.step.index = t;
        loadStep<true>(c, f, i);
        join();
        evaluate<true>(Pullback, c.x[i], c.y[i], &c.tape[t * f.worlds + i].accepted);
        join();
        pullStep<true>(c, f, i);
        join();
    }
}
__global__ void train_stage(Context c, Frame f) {
    const unsigned i = blockDim.x * blockIdx.x + threadIdx.x;
    if ((f.step.op == Scale || f.step.op == Select) &&
        (f.step.lanes != workers || blockDim.x < workers || gridDim.x != 1)) {
        if (i == 0)
            reject(*c.model, 313);
        return;
    }
    const int group = width(f.step.op);
    if (group > 1 && (blockDim.x != 2 * group ||
                      f.step.lanes != group * (f.step.op == Regression ? f.rows() : f.worlds))) {
        if (i == 0)
            reject(*c.model, 313);
        return;
    }
    if (i < f.step.lanes)
        dispatch(c, f, i / group);
}
}
#else
// This is the unfused plan. The headless GPU driver can collapse only the
// validated world-local sweeps. CPU and preview retain each stage.
extern "C" int training_plan(int worlds, int* info, int len, Step* out, int capacity) {
    const int values[fields] = TRAIN_LAYOUT;
    if (len != fields || capacity < capacitySteps || worlds < 1 ||
        worlds > (INT32_MAX - reportWords - modelWords) / (1 + traceWords * horizon))
        return -1;
    std::memcpy(info, values, sizeof(values));
    const int rows = worlds * horizon;
    int n = 0;
    out[n++] = {Init, 0, size<nu>};
    for (int t = 0; t < horizon; ++t) {
        out[n++] = {Prepare, t, worlds};
        out[n++] = {Forward, t, worlds};
        out[n++] = {Close, t, worlds};
    }
    for (int t = horizon - 1; t >= 0; --t) {
        out[n++] = {Load, t, worlds};
        out[n++] = {Pullback, t, worlds};
        out[n++] = {Fold, t, worlds};
    }
    out[n++] = {Scale, 0, warpWorkers};
    out[n++] = {Targets, 0, rows};
    for (int k = 0; k <= epochs; ++k) {
        const int coordinates = k == epochs ? size<1> : size<nu>;
        out[n++] = {Select, k, warpWorkers};
        out[n++] = {Regression, k, rows};
        out[n++] = {Gradient, k, coordinates};
        out[n++] = {Corrections, k, 1};
        out[n++] = {Adam, k, coordinates};
    }
    out[n++] = {Stats, 0, observations};
    out[n++] = {Finish, 0, size<nu>};
    out[n++] = {Trace, 0, rows};
    static_assert(warpWorkers < traceWords);
    for (int i = 0; i < n; ++i)
        out[i].lanes *= width(out[i].op);
    return n;
}
#endif
#undef TRAIN_LAYOUT
} // namespace learner
#ifndef __CUDACC__
#include <vector>
extern "C" int host_train(int worlds, int updates, uint32_t seed, int replay, float* io, int words) {
    using namespace learner;
    int info[fields];
    Step program[capacitySteps];
    const int len = training_plan(worlds, info, fields, program, capacitySteps);
    if (len < 0 || (replay && updates != 1) ||
        words < reportWords + modelWords + worlds + (replay ? worlds * horizon * traceWords : 0))
        return -1;
    try {
        Model model{};
        std::vector<World> pool(worlds);
        std::vector<Record> tape(worlds * horizon);
        std::vector<Feature> rows(size_t(worlds) * horizon / chunk * (Group::width + 4));
        std::vector<Input> x(worlds);
        std::vector<Result> y(worlds);
        Context c{&model, pool.data(), tape.data(), rows.data(), x.data(), y.data(), io};
        for (int k = 0; k < updates; ++k)
            for (int p = 0; p < len; ++p) {
                Step s = program[p];
                if ((s.op == Init && k) || (s.op == Trace && !replay))
                    continue;
                Frame frame{worlds, k, seed, replay, s};
                for (int i = 0; i < s.lanes / width(s.op); ++i) {
                    if (s.op == Forward || s.op == Pullback)
                        evaluate<true>(s.op, x[i], y[i], &tape[s.index * worlds + i].accepted);
                    else
                        dispatch(c, frame, i);
                    if (model.status)
                        return model.status;
                }
            }
        return 0;
    } catch (...) {
        return -2;
    }
}
#endif
