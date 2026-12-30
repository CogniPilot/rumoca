// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

#pragma once
namespace learner {
// Only integer counts are reduced across lanes. The trace buffer extent
// bounds the number of samples strictly below binary32's exact integer limit.
static_assert(INT32_MAX / traceWords < (1 << 24));
__device__ inline int sumCount(int count) {
#ifdef __CUDACC__
    for (int offset = workers / 2; offset > 0; offset /= 2)
        count += __shfl_xor_sync(0xffffffff, count, offset);
#endif
    return count;
}
// For positive, finite binary32 values, integer bit order is numerical
// order. Binary selection keeps the exact two central values without a sort.
__device__ float ordered(const Record* rows, int count, int ordinal) {
    uint32_t prefix = 0;
    for (uint32_t mask = 1u << 30; mask; mask >>= 1) {
        uint32_t bits = prefix | mask;
#ifdef __CUDACC__
        const float pivot = __uint_as_float(bits);
#else
        float pivot;
        std::memcpy(&pivot, &bits, 4);
#endif
        int below = 0;
        for (int k = rank(); k < count; k += workers)
            below += (rows[k].norm > 0 && rows[k].norm < pivot);
        if (sumCount(below) <= ordinal)
            prefix = bits;
    }
#ifdef __CUDACC__
    return __uint_as_float(prefix);
#else
    float value;
    std::memcpy(&value, &prefix, 4);
    return value;
#endif
}

__device__ void scales(Context c, Frame f) {
    auto& m = *c.model;
    int live = 0;
    if (owner()) {
        m.objective = m.meanReward = m.policyLoss = m.valueLoss = 0;
        for (int i = 0; i < f.worlds; ++i)
            m.objective -= c.pool[i].window[2] / f.worlds;
        for (int i = 0; i < f.rows(); ++i) {
            live += c.tape[i].norm > 0;
            m.terminations += float(c.tape[i].fall);
            m.meanReward += c.tape[i].reward;
        }
        m.meanReward /= f.rows();
    }
    live = sumCount(live);
    float threshold = 0;
    if (live) {
        const float lo = ordered(c.tape, f.rows(), (live - 1) / 2);
        const float hi = live % 2 ? lo : ordered(c.tape, f.rows(), live / 2);
        threshold = 1.5f * (lo + hi);
    }
    for (int i = rank(); i < f.rows(); i += workers) {
        auto& r = c.tape[i];
        r.shrink = fminf(1.f, threshold / (r.norm + 1e-30f));
        float ss = 0;
        for (int k = 0; k < nu; ++k) {
            float g = r.gradient[k] * r.shrink;
            ss += g * g;
        }
        c.rows[i].loss = ss;
    }
    join();
    if (!owner())
        return;
    float sum = 0;
    for (int i = 0; i < f.rows(); ++i)
        sum += c.rows[i].loss;
    m.gain = 0.1f / sqrtf(sum / ((live ? live : 1) * nu) + 1e-30f);
    if (!isfinite(sum))
        reject(m, 305);
}

__device__ void targets(Context c, int i) {
    auto& r = c.tape[i];
    bool live = r.norm > 0;
    Operations op;
    for (int j = 0; j < nu; ++j) {
        float x[] = {r.policy[j], r.gradient[j], r.shrink, c.model->gain}, pair[2];
        op.PROJECT(pair, x);
        r.target[j] = pair[1];
        live = live || fabsf(r.policy[j]) > 1;
    }
    r.weight = float(live);
    check(*c.model, op.status);
}

__device__ void selectBatch(Context c, Frame f) {
    auto& m = *c.model;
    const int k = f.step.index;
    const bool critic = k == epochs;
    const int offset = modelWords + f.worlds + f.rows() * (nu + k);
    int count = 0;
    for (int i = rank(); i < f.rows(); i += workers) {
        int sample = critic ? i : pick(f, i, 2 * nu + k, f.rows());
        if (f.replay)
            sample = int(c.io[offset + i]);
        if (sample < 0 || sample >= f.rows()) {
            reject(m, 306);
            sample = 0;
        }
        c.rows[i].sample = sample;
        count += critic ? 1 : int(c.tape[sample].weight);
    }
    count = sumCount(count);
    join();
    if (!owner())
        return;
    m.totalWeight = fmaxf(1.f, float(count));
    if (critic && !f.replay) {
        for (int i = f.rows() - 1; i > 0; --i) {
            int j = pick(f, i, 2 * nu + epochs, i + 1);
            int x = c.rows[i].sample;
            c.rows[i].sample = c.rows[j].sample;
            c.rows[j].sample = x;
        }
    }
}

template <int out> __device__ void fit(Context c, Net<out>& net, int i) {
    auto& m = *c.model;
    auto& row = c.rows[i];
    const auto& r = c.tape[row.sample];
    Network op;
    float pred[out];
    constexpr bool critic = out == 1;
    op.apply(m, net, r.obs, !critic, row, pred);
    const float weight = (critic ? 1.f : r.weight) / (m.totalWeight * out);
    row.loss = 0;
    for (int j = 0; j < out; ++j) {
        const float x[] = {pred[j], critic ? r.td : r.target[j], weight};
        float y[3];
        op.MSE(y, x);
        row.loss += y[0];
        row.dy[j] = y[1];
    }
    op.pull(net, row, row.dy);
    check(m, op.status);
}

template <int out> __device__ void gradients(Context c, Net<out>& net, int count, int index) {
    // One owner for each coordinate, accumulating the sampled rows in order.
    const int width = index < end ? h : out;
    const int offset = index < middle ? 0 : (index < end ? middle : end);
    const int j = (index - offset) / width, k = (index - offset) % width;
    float sum = 0;
    for (int i = 0; i < count; ++i) {
        const auto& r = c.rows[i];
        const float* x = index < middle ? r.f : (index < end ? r.u : r.v);
        const float* d = index < middle ? r.du : (index < end ? r.dv : r.dy);
        const float input = j == (index < middle ? observations : h) ? 1.f : x[j];
        sum = fmaf(d[k], input, sum);
    }
    net.gradient[index] = sum;
}

__device__ void corrections(Context c, Frame f) {
    auto& m = *c.model;
    const bool critic = f.step.index == epochs;
    float scale = 1.f, loss = 0;
    for (int i = 0; i < f.rows(); ++i)
        loss += c.rows[i].loss;
    if (critic) {
        float sum = 0;
        for (float g : m.critic.gradient)
            sum = fmaf(g, g, sum);
        scale = fmaxf(1.f, sqrtf(sum));
        m.valueLoss = loss;
    } else
        m.policyLoss += loss / epochs;
    m.gradientScale = scale;
    float k = float((critic ? f.update : f.update * epochs + f.step.index) + 1);
    const float beta[] = {0.9f, critic ? 0.999f : 0.95f};
    Operations op;
    op.CORRECTION(m.corrections, &k, beta);
    if (!isfinite(loss) || !isfinite(scale))
        op.status = 307;
    check(m, op.status);
}

template <int out> __device__ void advance(Model& m, Net<out>& net, int i) {
    constexpr bool critic = out == 1;
    float p[] = {net.values[i],
                 net.gradient[i] / m.gradientScale,
                 net.first[i],
                 net.second[i],
                 critic ? 2e-4f : 6e-4f,
                 0.9f,
                 critic ? 0.999f : 0.95f,
                 1e-8f,
                 m.corrections[0],
                 m.corrections[1]};
    float y[3];
    Operations op;
    op.ADAM(y, p);
    net.values[i] = y[0];
    net.first[i] = y[1];
    net.second[i] = y[2];
    if (!isfinite(y[0]) || !isfinite(y[1]) || !isfinite(y[2]))
        op.status = 308;
    check(m, op.status);
}

__device__ void statistics(Context c, Frame f, int j) {
    auto& m = *c.model;
    float mean = 0, var = 0;
    for (int i = 0; i < f.rows(); ++i)
        mean += c.tape[i].obs[j];
    mean /= f.rows();
    for (int i = 0; i < f.rows(); ++i) {
        const float deviation = c.tape[i].obs[j] - mean;
        var += deviation * deviation;
    }
    float obs[] = {m.mean[j], m.variance[j], mean, var / f.rows()},
          count[] = {m.count, float(f.rows())}, out[3];
    Operations op;
    op.COMBINE(out, obs, count);
    m.mean[j] = out[0];
    m.variance[j] = out[1];
    if (!isfinite(out[0]) || !(out[1] >= 0))
        op.status = 309;
    check(m, op.status);
}

} // namespace learner
