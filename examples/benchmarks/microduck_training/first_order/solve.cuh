// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Warp-cooperative dense schedule for the bounded and unilateral Modelica operators.
// Solve and line search adapted from NablaEngine g1_engine/step.py,
// Copyright 2026 The NablaEngine Authors, Apache-2.0.
// https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/step.py
#pragma once

namespace compiled {
constexpr int capacity = 2 * nu + 4 * spheres;
using Vector = float[n];
using Matrix = float[n][n];

__device__ inline float inner(const float* x, const float* y, int count) {
    float s = 0;
    for (int i = 0; i < count; ++i)
        s = fmaf(x[i], y[i], s);
    return s;
}

constexpr int warpWorkers = 32;
#ifdef __CUDACC__
__device__ inline int rank() { return threadIdx.x; }
__device__ inline void join() { __syncwarp(); }
constexpr int workers = warpWorkers;
#else
inline int rank() { return 0; }
inline void join() {}
constexpr int workers = 1;
#endif
__device__ inline bool owner() { return rank() == 0; }

struct Row {
    Vector jac;
    float terms[2], bound;
    // Weight, residual, bound. The residual fixes the active branch on replay.
    float input[3], response[4];
    __device__ void update(Operations& op, const Vector& a) {
        input[0] = terms[1];
        input[1] = inner(jac, a, n) - terms[0];
        input[2] = bound;
        op.ROW(response, input);
    }
};

struct System : Operations {
    Matrix mass;
    Vector rhs, acc, advanced;
    Row row[capacity];
    int count;
    // An early exit must always be uniform across a warp. Only the owner
    // observes the error word between synchronization points.
    __device__ bool failed() const {
#ifdef __CUDACC__
        return __shfl_sync(0xffffffff, owner() ? status : 0, 0) != 0;
#else
        return status != 0;
#endif
    }
    // All three factorizations use the same lower triangle and checked pivot.
    enum class Form { Mass, Hessian, Damped };

    // Each row keeps the same ordered dot product and pivot sequence on a
    // single CPU worker or a full CUDA warp. Only independent rows overlap.
    float lower[n][n + 1];
    Vector freeAcc, direction;
    __device__ void solve(Form kind, Vector& x) {
        join();
        for (int i = rank(); i < n; i += workers) {
            for (int j = 0; j <= i; ++j) {
                float entry = mass[i][j];
                if (kind == Form::Damped && i == j && i >= 6)
                    entry = fmaf(settings[0], joints[i - 6][3], entry);
                if (kind == Form::Hessian)
                    for (int r = 0; r < count; ++r)
                        entry = fmaf(row[r].response[2] * row[r].jac[i], row[r].jac[j], entry);
                lower[i][j] = entry;
            }
        }
        join();
        for (int j = 0; j < n; ++j) {
            if (owner()) {
                const float entry = lower[j][j];
                if (!(entry > 0) || !isfinite(entry))
                    status = 201;
                else {
                    float pivot[2];
                    PIVOT(pivot, &entry);
                    lower[j][j] = pivot[1];
                    x[j] *= pivot[1];
                }
            }
            join();
            if (failed())
                return;
            for (int i = j + 1 + rank(); i < n; i += workers) {
                lower[i][j] *= lower[j][j];
                x[i] = fmaf(-lower[i][j], x[j], x[i]);
            }
            join();
            for (int i = j + 1 + rank(); i < n; i += workers) {
                for (int k = j + 1; k <= i; ++k)
                    lower[i][k] = fmaf(-lower[i][j], lower[k][j], lower[i][k]);
            }
            join();
        }
        for (int j = n - 1; j >= 0; --j) {
            if (owner())
                x[j] *= lower[j][j];
            join();
            for (int i = rank(); i < j; i += workers)
                x[i] = fmaf(-lower[j][i], x[j], x[i]);
            join();
        }
    }

    // Each row operator is independent. Keep the ordered reduction over the
    // original rows, even for inactive constraints and signed-zero inputs.
    float slope[capacity], last[capacity], zone[capacity][4];
    Vector bias, metric;
    float input[10], score, warmCost;
    bool newton, stop;
    __device__ void capture(const Operations& local) {
        if (local.status) {
#ifdef __CUDACC__
            atomicCAS(&status, 0, local.status);
#else
            status = local.status;
#endif
        }
    }
    __device__ void cost() {
        join();
        Operations local;
        for (int i = rank(); i < n; i += workers)
            direction[i] = rhs[i] - inner(mass[i], acc, n);
        for (int r = rank(); r < count; r += workers)
            row[r].update(local, acc);
        capture(local);
        join();
        if (owner()) {
            float result = 0;
            for (int i = 0; i < n; ++i)
                result = fmaf(0.5f * direction[i], freeAcc[i] - acc[i], result);
            for (int r = 0; r < count; ++r)
                result += row[r].response[0];
            score = result;
        }
        join();
        for (int i = rank(); i < n; i += workers) {
            float result = direction[i];
            for (int r = 0; r < count; ++r)
                result = fmaf(row[r].jac[i], row[r].response[1], result);
            direction[i] = result;
        }
        join();
    }

    __device__ void stepLength() {
        for (int i = rank(); i < n; i += workers) {
            bias[i] = inner(mass[i], acc, n) - rhs[i];
            metric[i] = inner(mass[i], direction, n);
        }
        for (int r = rank(); r < count; r += workers)
            slope[r] = inner(row[r].jac, direction, n);
        join();
        if (owner()) {
            for (auto& x : input)
                x = 0;
            input[2] = 1e30f;
            for (int i = 0; i < n; ++i) {
                input[4] = fmaf(bias[i], direction[i], input[4]);
                input[5] = fmaf(metric[i], direction[i], input[5]);
            }
            newton = false;
        }
        join();
        for (int it = 0; it < 40; ++it) {
            Operations local;
            for (int r = rank(); r < count; r += workers) {
                const auto& e = row[r];
                const float trial[] = {e.input[0], fmaf(input[0], slope[r], e.input[1]), e.bound};
                local.ROW(zone[r], trial);
            }
            capture(local);
            join();
            if (owner()) {
                bool same = newton;
                input[6] = input[7] = 0;
                for (int r = 0; r < count; ++r) {
                    same = same && last[r] == zone[r][3];
                    last[r] = zone[r][3];
                    input[6] = fmaf(-zone[r][1], slope[r], input[6]);
                    input[7] = fmaf(zone[r][2] * slope[r], slope[r], input[7]);
                }
                input[8] = it == 0;
                input[9] = same;
                float bracket[6];
                BRACKET(bracket, input);
                for (int j = 0; j < 4; ++j)
                    input[j] = bracket[j];
                newton = bracket[4] != 0;
                stop = bracket[5] != 0;
            }
            join();
            if (stop)
                break;
        }
    }

    float value;
    bool done;
    __device__ void minimize(const Vector& warm) {
        join();
        for (int i = rank(); i < n; i += workers) {
            acc[i] = warm[i];
            freeAcc[i] = rhs[i];
        }
        solve(Form::Mass, freeAcc);
        if (failed())
            return;
        cost();
        if (owner())
            warmCost = score;
        for (int i = rank(); i < n; i += workers)
            acc[i] = freeAcc[i];
        cost();
        if (warmCost < score) {
            for (int i = rank(); i < n; i += workers)
                acc[i] = warm[i];
            cost();
        }
        if (owner())
            value = score;
        for (int it = 0; it < int(settings[3]); ++it) {
            solve(Form::Hessian, direction);
            if (failed())
                return;
            stepLength();
            for (int i = rank(); i < n; i += workers)
                acc[i] = fmaf(input[0], direction[i], acc[i]);
            cost();
            if (owner()) {
                const float criterion[] = {value, score, inner(direction, direction, n),
                                           1.f / (settings[1] * n), settings[2]};
                float decision[2];
                CONVERGED(decision, criterion);
                value = decision[0];
                done = decision[1] != 0;
            }
            join();
            if (done)
                break;
        }
        for (int i = rank(); i < n; i += workers)
            advanced[i] = inner(mass[i], acc, n);
        solve(Form::Damped, advanced);
    }
};
} // namespace compiled
