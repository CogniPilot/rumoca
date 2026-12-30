// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
#pragma once

namespace compiled {
constexpr int observations = 9 + 3 * nu, ticks = 4;
struct Output {
    State next;
    float obs[observations], score[2], action[2 * nu];
};
struct Request {
    Seed next;
    float obs[observations], reward;
};
struct Response {
    Seed state;
    float raw[nu];
};
// Store accepted tick states and integrator accelerations only. Accepted
// constraint accelerations travel in the next tick's warm start. Rebuilding
// the row residuals in the original order fixes the implicit active set.
struct Tape {
    State after[ticks];
    Vector advanced[ticks];
    bool valid;
};
struct Control : Adjoint {
    __device__ void replay(const State& s, const float* ctrl, const Tape& t, int tick) {
        if (owner()) {
            dynamics(s);
            actuate(s, ctrl);
            floor(s);
            for (int i = 0; i < n; ++i) {
                acc[i] = t.after[tick].warm[i];
                advanced[i] = t.advanced[tick][i];
            }
        }
        join();
        Operations local;
        for (int r = rank(); r < count; r += workers)
            row[r].update(local, acc);
        capture(local);
        join();
    }
    State states[ticks + 1];
    Seed seed;
    float actionBar[2 * nu], rewardBar[nq + n + 3 + 2 * nu];
    __device__ void run(const State& initial, const float* raw, const float* command, Output& out,
                        const Request* request = nullptr, Response* result = nullptr,
                        Tape* tape = nullptr) {
        if (owner()) {
            states[0] = initial;
            TARGETS(out.action, raw);
            OBSERVE(out.obs, initial.q, initial.v, command, initial.previous);
        }
        join();
        if (tape && request) {
            if (!tape->valid) {
                if (owner())
                    status = 312;
                join();
                return;
            }
            if (owner())
                for (int t = 0; t < ticks; ++t)
                    states[t + 1] = tape->after[t];
            join();
        } else {
            if (tape && owner())
                tape->valid = false;
            for (int tick = 0; tick < ticks; ++tick) {
                step(states[tick], out.action + nu, states[tick + 1]);
                if (failed())
                    return;
                if (tape && owner()) {
                    tape->after[tick] = states[tick + 1];
                    for (int i = 0; i < n; ++i)
                        tape->advanced[tick][i] = advanced[i];
                }
            }
            if (tape && owner())
                tape->valid = true;
        }
        if (owner()) {
            out.next = states[ticks];
            for (int j = 0; j < nu; ++j)
                out.next.previous[j] = out.action[j];
            REWARD(out.score, out.next.q, out.next.v, command, out.action, initial.previous);
        }
        join();
        if (!request || failed())
            return;
        if (owner()) {
            float rewardSeed[] = {request->reward, 0};
            REWARD_bar(rewardSeed, rewardBar, out.next.q, out.next.v, command, out.action,
                       initial.previous);
            seed = request->next;
            add(seed.q, rewardBar, nq);
            add(seed.v, rewardBar + nq, n);
            for (auto& x : actionBar)
                x = 0;
            add(actionBar, seed.previous, nu);
            add(actionBar, rewardBar + nq + n + 3, nu);
        }
        join();
        for (int tick = ticks - 1; tick >= 0; --tick) {
            if (tape)
                replay(states[tick], out.action + nu, *tape, tick);
            else if (tick < ticks - 1)
                step(states[tick], out.action + nu, states[tick + 1]);
            if (failed())
                return;
            reverse(states[tick], seed, actionBar + nu);
            if (failed())
                return;
            if (owner())
                seed = load;
            join();
        }
        if (owner()) {
            TARGETS_bar(actionBar, result->raw, raw);
            result->state = seed;
            add(result->state.previous, rewardBar + nq + n + 3 + nu, nu);
            transpose(initial, command, *request, *result);
        }
        join();
    }

    __device__ void transpose(const State& initial, const float* command, const Request& request,
                              Response& result) {
        float obsBar[nq + n + 3 + nu];
        OBSERVE_bar(request.obs, obsBar, initial.q, initial.v, command, initial.previous);
        add(result.state.q, obsBar, nq);
        add(result.state.v, obsBar + nq, n);
        add(result.state.previous, obsBar + nq + n + 3, nu);
    }
};
} // namespace compiled
