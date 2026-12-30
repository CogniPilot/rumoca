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
// Each accepted tick provides its final constraint acceleration through
// the successor's warm start. Rebuild the row residuals in their original
// order, reusing the Hessian factor only when the final weights match.
struct Tape {
    State after[ticks];
    Vector advanced[ticks];
    Factors factors[ticks];
    bool valid;
};
template <bool taped> struct Controller : Adjoint {
    __device__ void replay(const State& s, const float* ctrl, const Tape& t, int tick) {
        assemble(s, ctrl);
        for (int i = rank(); i < n; i += workers) {
            acc[i] = t.after[tick].warm[i];
            advanced[i] = t.advanced[tick][i];
        }
        join();
        Operations local;
        for (int r = rank(); r < count; r += workers)
            row[r].update(local, product(r, acc));
        capture(local);
        join();
    }
    // Training already retains accepted states on the rollout tape.
    // Forward integration consumes a state before writing its successor.
    State slots[taped ? 1 : ticks + 1];
    __device__ State& state(int tick) { return slots[taped ? 0 : tick]; }
    Seed seed;
    float actionBar[2 * nu], rewardBar[nq + n + 3 + 2 * nu];
    __device__ void run(const State& initial, const float* raw, const float* command, Output& out,
                        const Request* request = nullptr, Response* result = nullptr,
                        Tape* tape = nullptr) {
        if (owner()) {
            state(0) = initial;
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
                state(ticks) = tape->after[ticks - 1];
            join();
        } else {
            if (tape && owner())
                tape->valid = false;
            for (int tick = 0; tick < ticks; ++tick) {
                step(state(tick), out.action + nu, state(tick + 1),
                     tape ? tape->factors + tick : nullptr);
                if (failed())
                    return;
                if (tape && owner()) {
                    tape->after[tick] = state(tick + 1);
                    for (int i = 0; i < n; ++i)
                        tape->advanced[tick][i] = advanced[i];
                }
            }
            if (tape && owner())
                tape->valid = true;
        }
        if (owner()) {
            out.next = state(ticks);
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
            if (tape) {
                if (owner())
                    state(tick) = tick == 0 ? initial : tape->after[tick - 1];
                join();
                replay(state(tick), out.action + nu, *tape, tick);
            } else if (tick < ticks - 1)
                step(state(tick), out.action + nu, state(tick + 1));
            if (failed())
                return;
            reverse(state(tick), seed, actionBar + nu, tape ? tape->factors + tick : nullptr);
            if (failed())
                return;
            if (owner())
                seed = pull.load;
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
