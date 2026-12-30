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
using Matrix = float[n][n + 1];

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
    float terms[2], bound;
    // The residual fixes the active branch on replay. Only the first three
    // response entries outlive a row evaluation outside of the line search.
    float residual, response[3];
    __device__ void update(Operations& op, float value) {
        residual = value - terms[0];
        const float input[] = {terms[1], residual, bound};
        float trial[4];
        op.ROW(trial, input);
        for (int k = 0; k < 3; ++k)
            response[k] = trial[k];
    }
    __device__ void pull(Operations& op, const float* seed, float* bar) const {
        const float input[] = {terms[1], residual, bound};
        op.ROW_bar(seed, bar, input);
    }
};

constexpr int nq = n + 1;
struct Seed {
    float q[nq], v[n], tau[n], ext[n], battery[2], previous[nu];
};

// A tick fixes M, J and the damping term. The Newton Hessian depends
// on the current row response only through its diagonal active weights.
// Store the explicit and transposed factors in separate triangles.
struct Factor {
    float column[n][n];
};
struct Factors {
    Factor damped, hessian;
    bool accepted; // The last factor also matches the final active weights.
};
struct System : Operations {
    Matrix mass;
    Vector rhs, acc, advanced;
    Row row[capacity];
    // Friction and active joint limits have a single possible nonzero.
    // Keep positive zeros explicit in all reductions and Hessian products.
    struct Single {
        int index;
        float value;
        __device__ float at(int j) const { return j == index ? value : 0.f; }
    } limitAxis[nu];
    __device__ Single axis(int r) const {
        return r < nu ? Single{r + 6, 1.f} : limitAxis[r - nu];
    }
    int count, floorBase;
    __device__ float jac(int r, int j) const {
        return r < floorBase ? axis(r).at(j) : plane.faces[r - floorBase][j];
    }
    __device__ float product(int r, const float* x) const {
        if (r >= floorBase)
            return inner(plane.faces[r - floorBase], x, n);
        float value = 0;
        const auto a = axis(r);
        for (int i = 0; i < n; ++i)
            value = fmaf(a.at(i), x[i], value);
        return value;
    }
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
    Vector freeAcc, direction;
#ifdef __CUDACC__
    // Replay the same pivot and FMA order. Entries below the diagonal
    // are the scaled columns, and the diagonal stores reciprocal pivots.
    __device__ __noinline__ void restoreFactor(const Factor& f, Vector& x) {
        const int i = rank();
        float rhs = i < n ? x[i] : 0;
        float entries[n];
#pragma unroll
        for (int j = 0; j < n; ++j)
            entries[j] = i < n ? f.column[j][i] : 0.f;
#pragma unroll
        for (int j = 0; j < n; ++j) {
            if (i == j)
                rhs *= entries[j];
            const float value = __shfl_sync(0xffffffff, rhs, j);
            if (i > j)
                rhs = fmaf(-entries[j], value, rhs);
        }
#pragma unroll
        for (int j = n - 1; j >= 0; --j) {
            if (i == j)
                rhs *= entries[j];
            const float value = __shfl_sync(0xffffffff, rhs, j);
            if (i < j)
                rhs = fmaf(-entries[j], value, rhs);
        }
        if (i < n)
            x[i] = rhs;
        join();
    }

    // Each lane owns one row, updated in pivot order. Once row j is
    // eliminated, its upper slots hold the factors for back substitution.
    __device__ __noinline__ void warpSolve(Form kind, Vector& x, Factor* retain) {
        constexpr unsigned full = 0xffffffff;
        const int i = rank();
        float a[n] = {};
        float rhs = 0;
        if (i < n) {
            rhs = x[i];
#pragma unroll
            for (int j = 0; j < n; ++j) {
                a[j] = mass[i][j];
                if (kind == Form::Damped && i == j && i >= 6)
                    a[j] = fmaf(settings[0], joints[i - 6][3], a[j]);
            }
            if (kind == Form::Hessian) {
                for (int r = 0; r < floorBase; ++r) {
                    const auto single = axis(r);
                    const float scale = row[r].response[2] * single.at(i);
#pragma unroll
                    for (int j = 0; j < n; ++j)
                        a[j] = fmaf(scale, single.at(j), a[j]);
                }
                for (int r = floorBase; r < count; ++r) {
                    const auto& face = plane.faces[r - floorBase];
                    const float scale = row[r].response[2] * face[i];
#pragma unroll
                    for (int j = 0; j < n; ++j)
                        a[j] = fmaf(scale, face[j], a[j]);
                }
            }
        }
#pragma unroll
        for (int j = 0; j < n; ++j) {
            const float entry = __shfl_sync(full, a[j], j);
            float pivot[2] = {};
            if (owner()) {
                if (!(entry > 0) || !isfinite(entry))
                    status = 201;
                else
                    PIVOT(pivot, &entry);
            }
            if (failed())
                return;
            const float inverse = __shfl_sync(full, pivot[1], 0);
            const float value = __shfl_sync(full, rhs, j) * inverse;
            const float column = a[j] * inverse;
            if (i == j) {
                rhs = value;
                a[j] = inverse;
            } else if (i > j) {
                rhs = fmaf(-column, value, rhs);
                a[j] = column;
            }
#pragma unroll
            for (int k = j + 1; k < n; ++k) {
                const float factor = __shfl_sync(full, column, k);
                if (i == j)
                    a[k] = factor;
                else if (i >= k)
                    a[k] = fmaf(-column, factor, a[k]);
            }
        }
        if (retain && i < n) {
#pragma unroll
            for (int j = 0; j < n; ++j)
                retain->column[j][i] = a[j];
        }
#pragma unroll
        for (int j = n - 1; j >= 0; --j) {
            if (i == j)
                rhs *= a[j];
            const float value = __shfl_sync(full, rhs, j);
            if (i < j)
                rhs = fmaf(-a[j], value, rhs);
        }
        if (i < n)
            x[i] = rhs;
        join();
    }
#endif
    __device__ void solve(Form kind, Vector& x, Factor* ledger = nullptr, bool reuse = false) {
        join();
#ifdef __CUDACC__
        if constexpr (n <= workers) {
            if (reuse && ledger)
                restoreFactor(*ledger, x);
            else
                warpSolve(kind, x, ledger);
        } else
#endif
            sharedSolve(kind, x);
    }

    __device__ void sharedSolve(Form kind, Vector& x) {
#ifdef __CUDACC__
        __shared__ float lower[n][n + 1];
#else
        float lower[n][n + 1];
#endif
        for (int i = rank(); i < n; i += workers) {
            for (int j = 0; j <= i; ++j) {
                float entry = mass[i][j];
                if (kind == Form::Damped && i == j && i >= 6)
                    entry = fmaf(settings[0], joints[i - 6][3], entry);
                if (kind == Form::Hessian)
                    for (int r = 0; r < count; ++r)
                        entry = fmaf(row[r].response[2] * jac(r, i), jac(r, j), entry);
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
    struct Link {
        float frame[25], part[16];
    };
    struct Search {
        float slope[capacity], zone[capacity][4];
        Vector bias, metric;
    };
    struct LinkLoads {
        Link bars[bodies];
    };
    struct Plane {
        Vector faces[4 * spheres];
    };
    struct Reverse {
        Seed load;
        Vector lambda, y;
        float columns[n][6], basePart[6][10];
    };
    // Multipliers never use line-search scratch. The constrained rows
    // finish using the plane Jacobian before propagating any link loads.
    union {
        Search search;
        Reverse pull;
    };
    union {
        Plane plane;
        LinkLoads loads;
    };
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

    // A change in any weight invalidates the entire factor, including
    // signed zero. Reuse is a single warp-wide decision.
    template <bool compare = false> __device__ bool cost() {
        join();
        Operations local;
        for (int i = rank(); i < n; i += workers) {
            search.bias[i] = inner(mass[i], acc, n);
            direction[i] = rhs[i] - search.bias[i];
        }
        bool stable = true;
        for (int r = rank(); r < count; r += workers) {
            float prior = compare ? row[r].response[2] : 0.f;
            row[r].update(local, product(r, acc));
            if constexpr (compare) {
                float weight = row[r].response[2];
                stable = stable && prior == weight && signbit(prior) == signbit(weight);
            }
        }
#ifdef __CUDACC__
        if constexpr (compare)
            stable = __all_sync(0xffffffff, stable);
#endif
        capture(local);
        join();
        if (owner()) {
            float result = 0;
            for (int i = 0; i < n; ++i)
                result = fmaf(0.5f * direction[i], freeAcc[i] - acc[i], result);
#ifdef __CUDACC__
#pragma unroll 8
#endif
            for (int r = 0; r < count; ++r)
                result += row[r].response[0];
            score = result;
        }
        join();
        return stable;
    }

    __device__ void gradient() {
        for (int i = rank(); i < n; i += workers) {
            float result = direction[i];
            for (int r = 0; r < count; ++r)
                result = fmaf(jac(r, i), row[r].response[1], result);
            direction[i] = result;
        }
        join();
    }

    __device__ void stepLength() {
        auto& [slope, zone, bias, metric] = search;
        for (int i = rank(); i < n; i += workers)
            metric[i] = inner(mass[i], direction, n);
        // Keep each row's last zone in the lane that evaluates it. Only
        // the independent terms move across lanes, never the ordered sum.
        constexpr int segments = (capacity + workers - 1) / workers;
        float previous[segments] = {};
        for (int r = rank(); r < count; r += workers)
            slope[r] = product(r, direction);
        join();
        if (owner()) {
            for (auto& x : input)
                x = 0;
            input[2] = 1e30f;
            float linear = 0, quadratic = 0;
            for (int i = 0; i < n; ++i) {
                linear = fmaf(bias[i] - rhs[i], direction[i], linear);
                quadratic = fmaf(metric[i], direction[i], quadratic);
            }
            input[4] = linear;
            input[5] = quadratic;
            newton = false;
        }
        join();
        for (int it = 0; it < 40; ++it) {
            Operations local;
            bool same = newton;
            for (int part = 0; part < segments; ++part) {
                const int r = part * workers + rank();
                if (r >= count)
                    continue;
                const auto& e = row[r];
                const float trial[] = {e.terms[1], fmaf(input[0], slope[r], e.residual), e.bound};
                float point[4];
                local.ROW(point, trial);
                same = same && previous[part] == point[3];
                previous[part] = point[3];
                zone[r][1] = -point[1];
                zone[r][2] = point[2] * slope[r];
            }
            capture(local);
#ifdef __CUDACC__
            same = __all_sync(0xffffffff, same);
#endif
            join();
            if (owner()) {
                float linear = 0, quadratic = 0;
#ifdef __CUDACC__
#pragma unroll 8
#endif
                for (int r = 0; r < count; ++r) {
                    linear = fmaf(zone[r][1], slope[r], linear);
                    quadratic = fmaf(zone[r][2], slope[r], quadratic);
                }
                input[6] = linear;
                input[7] = quadratic;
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
    __device__ void minimize(const Vector& warm, Factors* ledger) {
        if (owner())
            ::new (&search) Search;
        join();
        for (int i = rank(); i < n; i += workers) {
            acc[i] = warm[i];
            freeAcc[i] = rhs[i];
        }
        solve(Form::Mass, freeAcc);
        if (failed())
            return;
        // Warm and free costs use the same constraints. Retain only the
        // varying residual, response and M*a until the winning point is known.
        // The line search does not begin until after this selection.
        cost();
        if (owner())
            warmCost = score;
        for (int i = rank(); i < n; i += workers) {
            search.metric[i] = search.bias[i];
            acc[i] = freeAcc[i];
        }
        for (int r = rank(); r < count; r += workers) {
            search.zone[r][3] = row[r].residual;
            for (int j = 0; j < 3; ++j)
                search.zone[r][j] = row[r].response[j];
        }
        cost();
        const bool takeWarm = warmCost < score;
        join();
        if (takeWarm) {
            if (owner())
                score = warmCost;
            for (int i = rank(); i < n; i += workers) {
                acc[i] = warm[i];
                search.bias[i] = search.metric[i];
                direction[i] = rhs[i] - search.bias[i];
            }
            for (int r = rank(); r < count; r += workers) {
                row[r].residual = search.zone[r][3];
                for (int j = 0; j < 3; ++j)
                    row[r].response[j] = search.zone[r][j];
            }
            join();
        }
        gradient();
        if (owner())
            value = score;
        bool same = false;
        for (int it = 0; it < int(settings[3]); ++it) {
            solve(Form::Hessian, direction, ledger ? &ledger->hessian : nullptr, same);
            if (failed())
                return;
            stepLength();
            for (int i = rank(); i < n; i += workers)
                acc[i] = fmaf(input[0], direction[i], acc[i]);
            same = cost<true>();
            gradient();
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
            advanced[i] = search.bias[i];
        if (ledger && owner())
            ledger->accepted = same;
        solve(Form::Damped, advanced, ledger ? &ledger->damped : nullptr);
    }
};
} // namespace compiled
