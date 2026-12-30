// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

#pragma once
namespace learner {
__device__ void restart(World& lane) {
    lane.state = {};
    for (int i = 0; i < nq; ++i)
        lane.state.q[i] = reset[i];
    for (int i = 0; i < 2; ++i)
        lane.state.battery[i] = reset[nq + i];
    lane.age = 0;
}

template <bool fused = false> __device__ void prepare(Context c, Frame f, int i) {
    const int t = f.step.index, idx = t * f.worlds + i;
    auto& m = *c.model;
    auto& r = c.tape[idx];
    auto& lane = c.pool[i];
    if (!t && leader()) {
        lane.window[0] = lane.window[2] = 0;
        lane.window[1] = 1;
        if (!f.update) {
            restart(lane);
            lane.age = int(c.io[modelWords + i]);
        }
    }
    Input& x = c.x[i];
    Network<fused> op;
    if (leader()) {
        x = {};
        x.command[0] = 0.25f;
        x.x = r.before = lane.state;
        op.OBSERVE(r.obs, x.x.q, x.x.v, x.command, x.x.previous);
    }
    join();
    op.apply(m, m.actor, r.obs, false, op.tile().row, r.policy);
    for (int j = laneIndex(); j < nu; j += workers) {
        float noise;
        if (f.replay)
            noise = c.io[modelWords + f.worlds + idx * nu + j];
        else {
            float radius = 0.2f * sqrtf(-2 * logf(uniform(f, idx, 2 * j)));
            noise = radius * cosf(6.28318530718f * uniform(f, idx, 2 * j + 1));
        }
        x.raw[j] = r.raw[j] = r.policy[j] + noise;
    }
    check(m, op.status);
}

template <bool fused = false> __device__ void closeStep(Context c, Frame f, int i) {
    auto& m = *c.model;
    const auto& out = c.y[i];
    if (out.status != 0)
        reject(m, int(out.status));
    auto& lane = c.pool[i];
    const int t = f.step.index;
    auto& r = c.tape[t * f.worlds + i];
    Network<fused> op;
    if (leader()) {
        lane.state = r.after = out.next.next;
        r.reward = out.next.score[0];
        r.fall = out.next.score[1] != 0;
        op.OBSERVE(r.post, lane.state.q, lane.state.v, c.x[i].command, lane.state.previous);
    }
    join();
    op.apply(m, m.critic, r.post, false, op.tile().row, &r.nextValue);
    check(m, op.status);
    if (!leader())
        return;
    const bool timeout = ++lane.age >= 250;
    r.done = r.fall || timeout;
    const float controls[] = {lane.window[0], lane.window[1], lane.window[2], r.reward,
                              r.nextValue,    float(r.fall),  float(timeout), float(t + 1 == horizon)};
    float y[5];
    op.WINDOW(y, controls);
    for (int j = 0; j < 3; ++j)
        lane.window[j] = y[j];
    r.rewardSeed = -y[3] / f.worlds;
    r.valueSeed = -y[4] / f.worlds;
    if (r.done)
        restart(lane);
    if (!isfinite(r.reward) || !isfinite(r.nextValue))
        op.status = 303;
    check(m, op.status);
}

template <bool fused = false> __device__ void loadStep(Context c, Frame f, int i) {
    auto& m = *c.model;
    const int t = f.step.index;
    auto& r = c.tape[t * f.worlds + i];
    auto& lane = c.pool[i];
    // The pre-reset state is needed only by the critic at a timeout or
    // live horizon end. It is captured before the reset.
    if (leader() && (r.done || t + 1 == horizon))
        lane.load = {};
    join();
    Network<fused> op;
    if (r.valueSeed != 0)
        op.observation(m, m.critic, r.post, r.after, &r.valueSeed, lane.load);
    check(m, op.status);
    if (!leader())
        return;
    Input& x = c.x[i];
    x.x = r.before;
    for (int j = 0; j < nu; ++j)
        x.raw[j] = r.raw[j];
    x.seed.next = lane.load;
    x.seed.reward = r.rewardSeed;
    float params[] = {r.reward, r.nextValue, t + 1 == horizon ? r.nextValue : lane.following,
                      float(r.fall), float(r.done)};
    op.TD(&r.td, params);
    lane.following = r.td;
    check(m, op.status);
}

template <bool fused = false> __device__ void pullStep(Context c, Frame f, int i) {
    auto& m = *c.model;
    const auto& out = c.y[i];
    if (out.status != 0)
        reject(m, int(out.status));
    auto& lane = c.pool[i];
    auto& r = c.tape[f.step.index * f.worlds + i];
    if (leader()) {
        lane.load = out.bar.state;
        r.norm = 0;
        for (int j = 0; j < nu; ++j) {
            const float g = out.bar.raw[j];
            r.gradient[j] = g;
            r.norm += g * g;
        }
        r.norm = sqrtf(r.norm);
    }
    join();
    Network<fused> op;
    op.observation(m, m.actor, r.obs, r.before, r.gradient, lane.load);
    if (!isfinite(r.norm))
        op.status = 304;
    check(m, op.status);
}
} // namespace learner
