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
__device__ float ordered(Stripe rows, int count, int ordinal) {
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
#ifdef __CUDACC__
#pragma unroll 8
#endif
        for (int k = rank(); k < count; k += workers) {
            float value = rows[k];
            below += value > 0 && value < pivot;
        }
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

// Given the upper median, count and maximize the strictly smaller
// positive entries. If too few are smaller, the median pair is tied.
__device__ float lowerMedian(Stripe rows, int n, int ordinal, float hi) {
    int below = 0;
    float lower = 0;
#ifdef __CUDACC__
#pragma unroll 8
#endif
    for (int i = rank(); i < n; i += workers) {
        const float v = rows[i];
        if (v > 0 && v < hi) {
            ++below;
            lower = fmaxf(lower, v);
        }
    }
#ifdef __CUDACC__
    for (int shift = workers / 2; shift; shift >>= 1)
        lower = fmaxf(lower, __shfl_xor_sync(0xffffffff, lower, shift));
#endif
    return sumCount(below) == ordinal ? lower : hi;
}

__device__ void scales(Context c, Frame f) {
    auto& m = *c.model;
    // The same four columns are idle during scale selection.
    auto [norm, fall, rewardColumn, window] = c.stripes(f.rows());
    int live = 0;
    for (int i = rank(); i < f.rows(); i += workers) {
        norm[i] = c.tape[i].norm;
        fall[i] = float(c.tape[i].fall);
        rewardColumn[i] = c.tape[i].reward;
        live += c.tape[i].norm > 0;
    }
    for (int i = rank(); i < f.worlds; i += workers)
        window[i] = c.pool[i].window[2];
    join();
    if (owner()) {
        float objective = 0, reward = 0, falls = m.terminations;
#ifdef __CUDACC__
#pragma unroll 16
#endif
        for (int i = 0; i < f.worlds; ++i)
            objective -= window[i] / f.worlds;
#ifdef __CUDACC__
#pragma unroll 16
#endif
        for (int i = 0; i < f.rows(); ++i) {
            falls += fall[i];
            reward += rewardColumn[i];
        }
        m.policyLoss = m.valueLoss = 0;
        m.objective = objective;
        m.meanReward = reward / f.rows();
        m.terminations = falls;
    }
    live = sumCount(live);
    float threshold = 0;
    if (live) {
        const float hi = ordered(norm, f.rows(), live / 2);
        const float lo = live % 2 ? hi : lowerMedian(norm, f.rows(), live / 2, hi);
        threshold = 1.5f * (lo + hi);
    }
    join();
    for (int i = rank(); i < f.rows(); i += workers) {
        auto& r = c.tape[i];
        r.shrink = fminf(1.f, threshold / (r.norm + 1e-30f));
        float ss = 0;
        for (int k = 0; k < nu; ++k) {
            float g = r.gradient[k] * r.shrink;
            ss += g * g;
        }
        norm[i] = ss;
    }
    join();
    if (!owner())
        return;
    float sum = 0;
#ifdef __CUDACC__
#pragma unroll 16
#endif
    for (int i = 0; i < f.rows(); ++i)
        sum += norm[i];
    m.gain = 0.1f / sqrtf(sum / ((live ? live : 1) * nu) + 1e-30f);
    if (!isfinite(sum))
        reject(m, 305);
}

__device__ void targets(Context c, Frame f, int i) {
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
    c.stripes(f.rows()).weight[i] = r.weight;
    check(*c.model, op.status);
}

__device__ void selectBatch(Context c, Frame f) {
    auto& m = *c.model;
    const int k = f.step.index;
    const bool critic = k == epochs;
    const int offset = modelWords + f.worlds + f.rows() * (nu + k);
    int count = 0;
    // training_plan bounds the number of rows by INT32_MAX / traceWords.
    static_assert(INT32_MAX / traceWords <= (1 << 24));
    const auto data = c.stripes(f.rows());
    for (int i = rank(); i < f.rows(); i += workers) {
        int sample = critic ? i : pick(f, i, 2 * nu + k, f.rows());
        if (f.replay)
            sample = int(c.io[offset + i]);
        if (sample < 0 || sample >= f.rows()) {
            reject(m, 306);
            sample = 0;
        }
        data.sample[i] = float(sample);
        if (critic && !f.replay)
            data.swap[i] = float(pick(f, i, 2 * nu + epochs, i + 1));
        count += critic ? 1 : int(data.weight[sample]);
    }
    count = sumCount(count);
    join();
    if (!owner())
        return;
    m.totalWeight = fmaxf(1.f, float(count));
    // The counter draws are independent. Apply the Fisher-Yates swaps
    // in the same order as the scalar path.
    if (critic && !f.replay)
        for (int i = f.rows() - 1; i > 0; --i) {
            const int j = int(data.swap[i]);
            float x = data.sample[i];
            data.sample[i] = data.sample[j];
            data.sample[j] = x;
        }
}

template <int out> __device__ void fit(Context c, Frame f, Net<out>& net, int i) {
    auto& m = *c.model;
    const auto data = c.stripes(f.rows());
    auto* dst = c.group(i / chunk);
    const int slot = i % chunk;
    const auto& r = c.tape[int(data.sample[i])];
    Network<> op;
    auto& row = op.tile().row;
    auto* pred = op.tile().output;
    constexpr bool critic = out == 1;
    op.apply(m, net, r.obs, !critic, row, pred);
    const float weight = (critic ? 1.f : r.weight) / (m.totalWeight * out);
    if (leader()) {
        float loss = 0;
        for (int j = 0; j < out; ++j) {
            const float x[] = {pred[j], critic ? r.td : r.target[j], weight};
            float y[3];
            op.MSE(y, x);
            loss += y[0];
            row.dy[j] = y[1];
        }
        data.loss[i] = loss;
        dst[Group::f + observations].x[slot] = 1;
        dst[Group::u + h].x[slot] = 1;
        dst[Group::v + h].x[slot] = 1;
    }
    join();
    op.pull(net, row, row.dy);
    for (int j = laneIndex(); j < h; j += workers) {
        dst[Group::u + j].x[slot] = row.u[j];
        dst[Group::v + j].x[slot] = row.v[j];
        dst[Group::du + j].x[slot] = row.du[j];
        dst[Group::dv + j].x[slot] = row.dv[j];
    }
    for (int j = laneIndex(); j < observations; j += workers)
        dst[Group::f + j].x[slot] = row.f[j];
    for (int j = laneIndex(); j < out; j += workers)
        dst[Group::dy + j].x[slot] = row.dy[j];
    check(m, op.status);
}

template <int out> __device__ void gradients(Context c, Net<out>& net, int count, int index) {
    // One owner for each coordinate, accumulating the sampled rows in order.
    const int width = index < end ? h : out;
    const int offset = index < middle ? 0 : (index < end ? middle : end);
    // Place eight contiguous output loads and four adjacent inputs in a
    // warp. Each owner still traverses all sampled rows in order.
    const int coordinates = index < middle ? observations + 1 : h + 1;
    const int tile = width % 8 ? width : 8;
    const int local = index - offset;
    const int j = (local / tile) % coordinates;
    const int k = (local / (tile * coordinates)) * tile + local % tile;
    const int x = j + (index < middle ? Group::f : index < end ? Group::u : Group::v);
    const int d = k + (index < middle ? Group::du : index < end ? Group::dv : Group::dy);
    float sum = 0;
#ifdef __CUDACC__
#pragma unroll 8
#endif
    for (int i = 0; i < count / chunk; ++i) {
        const auto* r = c.group(i);
        const Feature feature = r[x];
        const Feature sensitivity = r[d];
        for (int p = 0; p < chunk; ++p)
            sum = fmaf(sensitivity.x[p], feature.x[p], sum);
    }
    net.gradient[offset + j * width + k] = sum;
}

__device__ void corrections(Context c, Frame f) {
    auto& m = *c.model;
    const bool critic = f.step.index == epochs;
    float scale = 1.f, loss = 0;
    const Stripe losses = c.stripes(f.rows()).loss;
#ifdef __CUDACC__
#pragma unroll 8
#endif
    for (int i = 0; i < f.rows() / chunk; ++i) {
        const Feature packed = losses.data[i];
        for (float value : packed.x)
            loss += value;
    }
    if (critic) {
        float sum = 0;
#ifdef __CUDACC__
#pragma unroll 8
#endif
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
